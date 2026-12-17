;;; overleaf-sim-tests.el --- Multi-client simulation against a model server -*- lexical-binding: t; -*-

;; Several real overleaf.el client buffers (change hooks, flush, websocket
;; frame parsing) talk to a model of Overleaf's document-updater.  The model
;; is written independently of overleaf.el's OT code, after ShareJS's text
;; type and Overleaf's update pipeline:
;;
;; - positions and lengths are UTF-16 code units;
;; - inserted surrogates are replaced by U+FFFD (UpdateManager._sanitizeUpdate);
;; - incoming ops are transformed against all later ops with side `left';
;; - the sender's hash is checked only for untransformed updates;
;; - the sender gets a bare acknowledgment, the others the transformed op.

(require 'overleaf)
(require 'ert)
(require 'websocket)
(require 'overleaf-tests (expand-file-name "overleaf-tests" (file-name-directory (or load-file-name buffer-file-name))))

;;;; UTF-16 representation

(defun oe-sim-u16 (text)
  "Return TEXT with every non-BMP character split into surrogate characters."
  (mapconcat (lambda (c)
               (if (< c #x10000)
                   (string c)
                 (let ((v (- c #x10000)))
                   (string (+ #xD800 (ash v -10)) (+ #xDC00 (logand v #x3FF))))))
             text ""))

(defun oe-sim-from-u16 (text)
  "Inverse of `oe-sim-u16'.  Lone surrogates are kept as they are."
  (let ((out nil) (i 0) (n (length text)))
    (while (< i n)
      (let ((c (aref text i)))
        (if (and (<= #xD800 c #xDBFF) (< (1+ i) n)
                 (<= #xDC00 (aref text (1+ i)) #xDFFF))
            (progn
              (push (+ #x10000 (ash (- c #xD800) 10) (- (aref text (1+ i)) #xDC00)) out)
              (setq i (+ i 2)))
          (push c out)
          (setq i (1+ i)))))
    (concat (nreverse out))))

(defun oe-sim-hash (u16)
  "Overleaf's document hash of the UTF-16 representation U16."
  (secure-hash 'sha1 (encode-coding-string
                      (format "blob %d\0%s" (length u16) (oe-sim-from-u16 u16))
                      'utf-8)))

;;;; ShareJS text type (ops are plists with UTF-16 :p, :i, :d)

(defun oe-sim-apply (doc op)
  (dolist (c op doc)
    (let ((p (plist-get c :p)) (i (plist-get c :i)) (d (plist-get c :d)))
      (unless (<= 0 p (length doc))
        (error "Position %d outside document of length %d" p (length doc)))
      (if i
          (setq doc (concat (substring doc 0 p) i (substring doc p)))
        (unless (equal d (substring doc p (min (length doc) (+ p (length d)))))
          (error "Delete component does not match"))
        (setq doc (concat (substring doc 0 p) (substring doc (+ p (length d)))))))))

(defun oe-sim-transform-position (pos c &optional insert-after)
  (let ((p (plist-get c :p)))
    (if-let* ((i (plist-get c :i)))
        (if (or (< p pos) (and (= p pos) insert-after)) (+ pos (length i)) pos)
      (let ((d (plist-get c :d)))
        (cond ((<= pos p) pos)
              ((<= pos (+ p (length d))) p)
              (t (- pos (length d))))))))

(defun oe-sim-transform-component (c other side)
  "Return the list of components C becomes after concurrent OTHER."
  (let ((p (plist-get c :p)) (i (plist-get c :i)) (d (plist-get c :d))
        (op (plist-get other :p)) (oi (plist-get other :i)) (od (plist-get other :d)))
    (cond
     (i (list (list :p (oe-sim-transform-position p other (eq side 'right)) :i i)))
     (oi
      (let ((s d) (out nil))
        (when (< p op)
          (push (list :p p :d (substring d 0 (min (length d) (- op p)))) out)
          (setq s (substring d (min (length d) (- op p)))))
        (unless (string-empty-p s)
          (push (list :p (+ p (length oi)) :d s) out))
        (nreverse out)))
     ((>= p (+ op (length od))) (list (list :p (- p (length od)) :d d)))
     ((<= (+ p (length d)) op) (list (copy-sequence c)))
     (t
      (let ((new "")
            (start (max p op))
            (end (min (+ p (length d)) (+ op (length od)))))
        (when (< p op) (setq new (substring d 0 (- op p))))
        (when (> (+ p (length d)) (+ op (length od)))
          (setq new (concat new (substring d (- (+ op (length od)) p)))))
        (unless (equal (substring d (- start p) (- end p))
                       (substring od (- start op) (- end op)))
          (error "Delete ops delete different text in the same region"))
        (unless (string-empty-p new)
          (list (list :p (oe-sim-transform-position p other) :d new))))))))

(defun oe-sim-transform-x (left right)
  "ShareJS bootstrapTransform's transformX: return (LEFT' RIGHT')."
  (let ((new-right nil))
    (dolist (rc right)
      (let ((new-left nil) (k 0) (n (length left)))
        (catch 'done
          (while (< k n)
            (let ((lc (nth k left)))
              (setq new-left (append new-left (oe-sim-transform-component lc rc 'left)))
              (let ((next (oe-sim-transform-component rc lc 'right)))
                (setq k (1+ k))
                (cond
                 ((= (length next) 1) (setq rc (car next)))
                 ((null next)
                  (setq new-left (append new-left (nthcdr k left)) rc nil)
                  (throw 'done nil))
                 (t
                  (pcase-let ((`(,l ,r) (oe-sim-transform-x (nthcdr k left) next)))
                    (setq new-left (append new-left l)
                          new-right (append new-right r)
                          rc nil))
                  (throw 'done nil)))))))
        (when rc (setq new-right (append new-right (list rc))))
        (setq left new-left)))
    (list left new-right)))

(defun oe-sim-transform (op other)
  "Transform OP against the concurrent OTHER with side `left', as the server does."
  (car (oe-sim-transform-x op other)))

;;;; Server

(cl-defstruct oe-sim-client buffer ws inbox (connected t) public-id)

(cl-defstruct oe-sim-server
  doc (version 0) history sources inbox clients errors conflicts (connections 0))

(defun oe-sim-op-to-u16 (op)
  (mapcar (lambda (c)
            (let ((c (copy-sequence c)))
              (dolist (k '(:i :d) c)
                (when (plist-get c k) (plist-put c k (oe-sim-u16 (plist-get c k)))))))
          op))

(defun oe-sim-op-from-u16 (op)
  (vconcat
   (mapcar (lambda (c)
             (let ((c (copy-sequence c)))
               (dolist (k '(:i :d) c)
                 (when (plist-get c k) (plist-put c k (oe-sim-from-u16 (plist-get c k)))))))
           op)))

(defun oe-sim-send (client wire)
  "Queue WIRE for CLIENT, encoded as a websocket text frame would be.
Nothing reaches a disconnected client."
  (when (oe-sim-client-connected client)
   (setf (oe-sim-client-inbox client)
        (append (oe-sim-client-inbox client)
                (list (make-websocket-frame :opcode 'text :completep t
                                            :payload (encode-coding-string wire 'utf-8)))))))

(defun oe-sim-server-process (server sender wire)
  "Handle the Socket.IO message WIRE from SENDER like Overleaf would."
  (let* ((json (substring wire (string-match "{" wire)))
         (msg (json-parse-string json :object-type 'plist :array-type 'list))
         (update (cadr (plist-get msg :args)))
         (v (plist-get update :v))
         (tc (plist-get (plist-get update :meta) :tc))
         (op (oe-sim-op-to-u16 (plist-get update :op))))
    (condition-case err
        (cond
         ((member (plist-get msg :name) '("clientPong" "clientTracking.updatePosition")))
         ((equal (plist-get msg :name) "joinDoc")
          (oe-sim-send sender (oe-sim-join-doc-response
                               server (and (integerp (cadr (plist-get msg :args)))
                                           (cadr (plist-get msg :args))))))
         (t
          (unless (equal (plist-get msg :name) "applyOtUpdate")
            (error "Unexpected message %S" (plist-get msg :name)))
          (when (and tc (not (string-match-p "\\`[0-9a-f]*\\'" tc)))
            (error "Invalid meta.tc %S" tc))
          (unless (<= 0 v (oe-sim-server-version server))
            (error "Op at future version %d (server %d)" v (oe-sim-server-version server)))
          (dolist (c op)
            (when (plist-get c :i)
              (plist-put c :i (replace-regexp-in-string "[\uD800-\uDFFF]" "�"
                                                        (plist-get c :i)))))
          (dolist (old (nthcdr v (oe-sim-server-history server)))
            (setq op (oe-sim-transform op old)))
          (let ((doc (oe-sim-apply (oe-sim-server-doc server) op))
                (applied-at (oe-sim-server-version server)))
            (when (and (plist-get update :hash) (= v applied-at)
                       (not (equal (oe-sim-hash doc) (plist-get update :hash))))
              (error "Invalid hash"))
            (setf (oe-sim-server-doc server) doc
                  (oe-sim-server-history server) (append (oe-sim-server-history server) (list op))
                  (oe-sim-server-sources server)
                  (append (oe-sim-server-sources server) (list (oe-sim-client-public-id sender)))
                  (oe-sim-server-version server) (1+ applied-at))
            (dolist (client (oe-sim-server-clients server))
              (if (eq client sender)
                  (progn
                    (oe-sim-send client (format "6:::%s[]" (substring wire 2 (string-match "::" wire 2))))
                    (oe-sim-send client (concat "5:::" (json-encode
                                                        `(:name "otUpdateApplied"
                                                          :args [(:v ,applied-at :doc "doc")])))))
                (oe-sim-send client
                             (concat "5:::" (json-encode
                                             `(:name "otUpdateApplied"
                                               :args [(:doc "doc" :op ,(oe-sim-op-from-u16 op)
                                                       :v ,applied-at
                                                       :lastV ,(plist-get update :lastV)
                                                       :hash ,(plist-get update :hash))])))))))))
      (error (push (list 'server (error-message-string err) wire) (oe-sim-server-errors server))))))

;;;; Clients

(defvar oe-sim--server nil)
(defvar oe-sim--timers nil
  "Timers the client scheduled, as (FUNCTION . ARGS), fired by the driver.")
(defvar oe-sim--options nil
  "Extra event kinds: :undo, :narrow, :reconnect, :noise, :commands.")

(defun oe-sim-make-client (server n track-changes)
  (let* ((ws (intern (format "oe-sim-ws-%d" n)))
         (buffer (generate-new-buffer (format " *oe-sim-%d*" n)))
         (client (make-oe-sim-client :buffer buffer :ws ws)))
    (setf (oe-sim-server-clients server) (append (oe-sim-server-clients server) (list client)))
    (with-current-buffer buffer
      (setq-local overleaf--buffer buffer
                  overleaf-document-id "doc"
                  overleaf--user-positions (make-hash-table :test #'equal)
                  overleaf-project-id "proj"
                  overleaf-track-changes track-changes)
      (buffer-enable-undo)
      (add-hook 'before-change-functions #'overleaf--before-change-function nil t)
      (add-hook 'after-change-functions #'overleaf--after-change-function nil t))
    ;; Download the document like a first connection does; that must
    ;; never look like a conflict.
    (let ((conflicts (oe-sim-server-conflicts server)))
      (oe-sim-reconnect server client)
      (overleaf--on-message ws (pop (oe-sim-client-inbox client)))
      (let ((request (car (last (oe-sim-server-inbox server)))))
        (setf (oe-sim-server-inbox server) (butlast (oe-sim-server-inbox server)))
        (oe-sim-server-process server (car request) (cdr request)))
      (overleaf--on-message ws (car (last (oe-sim-client-inbox client))))
      (setf (oe-sim-client-inbox client) (butlast (oe-sim-client-inbox client)))
      (unless (eq conflicts (oe-sim-server-conflicts server))
        (push (list 'first-download-conflict (buffer-name buffer))
              (oe-sim-server-errors server))))
    client))

(defun oe-sim-client-by-ws (server ws)
  (seq-find (lambda (c) (eq (oe-sim-client-ws c) ws)) (oe-sim-server-clients server)))

(defmacro oe-sim-with-mocks (server &rest body)
  "Run BODY with the network stubbed out and failures recorded in SERVER."
  (declare (indent 1))
  `(let ((oe-sim--server ,server) (inhibit-message t) (message-log-max nil))
     (cl-letf (((symbol-function 'websocket-openp) (lambda (_) t))
               ((symbol-function 'overleaf--send-position-update) #'ignore)
               ((symbol-function 'overleaf--update-modeline) #'ignore)
               ((symbol-function 'run-with-timer) #'ignore)
               ((symbol-function 'run-with-idle-timer) #'ignore)
               ((symbol-function 'run-at-time)
                (lambda (_ _ fn &rest args) (push (cons fn args) oe-sim--timers)))
               ((symbol-function 'overleaf--save-local-backup)
                (lambda (_text)
                  (push (buffer-name) (oe-sim-server-conflicts oe-sim--server))
                  "backup"))
               ((symbol-function 'websocket-send-text)
                (lambda (ws text)
                  (setf (oe-sim-server-inbox oe-sim--server)
                        (append (oe-sim-server-inbox oe-sim--server)
                                (list (cons (oe-sim-client-by-ws oe-sim--server ws)
                                            (decode-coding-string
                                             (encode-coding-string text 'utf-8) 'utf-8)))))))
               ((symbol-function 'overleaf-connect)
                (lambda () (push (list 'reconnect (buffer-name)) (oe-sim-server-errors oe-sim--server))))
               ;; `overleaf--warn' is a macro around this.
               ((symbol-function 'display-warning)
                (lambda (_type message &rest _)
                  (push (list 'warn message) (oe-sim-server-errors oe-sim--server)))))
       ,@body)))

(defun oe-sim-cleanup (server)
  (dolist (c (oe-sim-server-clients server))
    (remhash (oe-sim-client-ws c) overleaf--ws->buffer-table)
    (kill-buffer (oe-sim-client-buffer c))))

;;;; Random local editing

(defconst oe-sim-alphabet
  '("a" "b" "Z" " " "\n" "中" "é" "\"" "\\" ":::" "𝒩" "𝜓" "😀" "{}" "\t"
    "],1" "[0,1],2" "null,")
  "Fragments for insertions: ASCII, JSON specials, CJK, and non-BMP text.")

(defun oe-sim-random-string (state)
  (apply #'concat (cl-loop repeat (1+ (cl-random 4 state))
                           collect (nth (cl-random (length oe-sim-alphabet) state)
                                        oe-sim-alphabet))))

(defun oe-sim-local-edit (state)
  "Perform one random user-level edit in the current buffer."
  (let ((pos (+ (point-min) (cl-random (1+ (- (point-max) (point-min))) state))))
    (goto-char pos)
    (pcase (if buffer-read-only -1 (cl-random 6 state))
      (0 (insert (oe-sim-random-string state)))
      (1 (dotimes (_ (1+ (cl-random 4 state)))
           (insert (nth (cl-random (length oe-sim-alphabet) state) oe-sim-alphabet))))
      (2 (delete-region pos (min (point-max) (+ pos (cl-random 6 state)))))
      (3 (dotimes (_ (1+ (cl-random 4 state)))
           (unless (bobp) (delete-char -1))))
      (4 (let ((end (min (point-max) (+ pos (cl-random 6 state)))))
           (upcase-region pos end)))
      (5 (let ((end (min (point-max) (+ pos (cl-random 6 state)))))
           (delete-region pos end)
           (goto-char pos)
           (insert (oe-sim-random-string state)))))))

;;;; Editing commands

(defconst oe-sim-command-text
  "Some  text,\twith 𝑠 \"q\" {x}\n\n  indented 中文\n\n\nfoo foo\nfoo foo\n"
  "Text added when the buffer runs low, so the commands have material.")

(defun oe-sim-command-region (state)
  (let ((a (+ (point-min) (cl-random (1+ (- (point-max) (point-min))) state)))
        (b (+ (point-min) (cl-random (1+ (- (point-max) (point-min))) state))))
    (cons (min a b) (max a b))))

(defun oe-sim-command-edit (state)
  "Run one random Emacs editing command, mostly deleting, in the current buffer.
These change the buffer in ways simple insertions and deletions do not:
several changes per command, `combine-change-calls', reverting."
  (unless buffer-read-only
    (when (< (- (point-max) (point-min)) 20)
      (save-excursion (goto-char (point-max)) (insert oe-sim-command-text)))
    (goto-char (+ (point-min) (cl-random (1+ (- (point-max) (point-min))) state)))
    (pcase-let ((`(,beg . ,end) (oe-sim-command-region state))
                (kill-ring nil)
                (last-command nil)
                (comment-start "% ") (comment-start-skip "%+ *") (comment-end "")
                (kind (cl-random 24 state)))
      (condition-case err
          (pcase kind
            (0 (dotimes (_ (1+ (cl-random 8 state))) (unless (bobp) (delete-char -1))))
            (1 (dotimes (_ (1+ (cl-random 8 state))) (unless (eobp) (delete-char 1))))
            (2 (kill-word (1+ (cl-random 3 state))))
            (3 (backward-kill-word (1+ (cl-random 3 state))))
            (4 (if (zerop (cl-random 2 state)) (kill-line) (kill-whole-line)))
            (5 (funcall (nth (cl-random 4 state) '(delete-horizontal-space just-one-space
                                                    cycle-spacing fixup-whitespace))))
            (6 (if (zerop (cl-random 2 state)) (delete-blank-lines) (delete-indentation)))
            (7 (delete-trailing-whitespace beg end))
            (8 (zap-to-char 1 (aref "o ex\n" (cl-random 5 state))))
            (9 (flush-lines "o" beg end))
            (10 (save-excursion
                  (goto-char beg)
                  (while (re-search-forward "[ \t]+\\|o" end t) (replace-match ""))))
            (11 (let ((fill-column (+ 5 (cl-random 20 state)))) (fill-region beg end)))
            (12 (if (zerop (cl-random 2 state)) (delete-rectangle beg end) (kill-rectangle beg end)))
            (13 (delete-duplicate-lines beg end))
            (14 (if (zerop (cl-random 2 state)) (untabify beg end) (tabify beg end)))
            (15 (backward-delete-char-untabify (1+ (cl-random 3 state))))
            (16 (funcall (nth (cl-random 3 state) '(transpose-chars transpose-words transpose-lines)) 1))
            (17 (let ((text (buffer-string)) (target (current-buffer)))
                  (with-temp-buffer
                    (insert text)
                    (delete-region (1+ (cl-random (1+ (buffer-size)) state)) (point-max))
                    (insert (oe-sim-random-string state))
                    (let ((source (current-buffer)))
                      (with-current-buffer target (replace-buffer-contents source))))))
            (18 (let ((file (make-temp-file "oe-sim")) (text (buffer-string)))
                  (unwind-protect
                      (progn
                        (with-temp-file file
                          (insert text)
                          (let ((a (1+ (cl-random (1+ (buffer-size)) state))))
                            (delete-region a (min (point-max) (+ a (cl-random 10 state))))))
                        (let ((coding-system-for-read 'utf-8-unix))
                          (insert-file-contents file nil nil nil t)))
                    (delete-file file))))
            (19 (kill-new (oe-sim-random-string state))
                (kill-new (oe-sim-random-string state))
                (yank)
                (let ((last-command 'yank)) (yank-pop)))
            (20 (let ((overwrite-mode 'overwrite-mode-textual))
                  (dotimes (_ (1+ (cl-random 5 state)))
                    (let ((last-command-event (aref "ab𝑠 x" (cl-random 5 state))))
                      (self-insert-command 1)))))
            ;; `uncomment-region' may change more than it reports.
            (21 (comment-region beg end)
                (when (zerop (cl-random 2 state))
                  (uncomment-region beg (min (point-max) (+ end 4)))))
            (22 (pcase (cl-random 3 state)
                  (0 (sort-lines nil beg end))
                  (1 (reverse-region beg end))
                  (2 (indent-rigidly beg end (- (cl-random 6 state) 3)))))
            (23 (if (zerop (cl-random 4 state)) (erase-buffer) (delete-region beg end))))
        ((beginning-of-buffer end-of-buffer user-error search-failed scan-error
          text-read-only buffer-read-only)
         nil)
        (error (unless (or (string-match-p "Nothing to comment\\|two things to transpose"
                                           (error-message-string err))
                           ;; Emacs's own `fill-region' fails so on some comments.
                           (and (= kind 11)
                                (string-match-p "wrong side of point" (error-message-string err))))
                 (push (list 'command kind (error-message-string err))
                       (oe-sim-server-errors oe-sim--server))))))))

;;;; Connection loss, noise

(defun oe-sim-join-doc-response (server &optional from-version)
  "The joinDoc acknowledgment: lines as UTF-8 bytes, the version, and the
updates since FROM-VERSION.  Updates from before the simulation are gone,
as old history is on a real server."
  (if (and from-version
           (< from-version (max 3 (- (oe-sim-server-version server)
                                     (or (plist-get oe-sim--options :history) 20)))))
      ;; Like Overleaf, only recent history is kept.
      "6:::1+[{\"message\":\"doc updater could not load requested ops\"}]"
    (format "6:::1+[null,%s,%d,%s,{}]"
            (json-encode
             (vconcat (mapcar (lambda (line)
                                (decode-coding-string (encode-coding-string line 'utf-8) 'latin-1))
                              (split-string (oe-sim-from-u16 (oe-sim-server-doc server)) "\n"))))
            (oe-sim-server-version server)
            (json-encode
             (vconcat
              (when from-version
                (cl-loop for v from from-version below (oe-sim-server-version server)
                         collect `(:op ,(oe-sim-op-from-u16 (nth v (oe-sim-server-history server)))
                                   :v ,v :meta (:source ,(nth v (oe-sim-server-sources server)))))))))))

(defun oe-sim-disconnect (server client state)
  "Drop CLIENT's connection.  Its unprocessed messages are lost or processed."
  (let ((mine (seq-filter (lambda (m) (eq (car m) client)) (oe-sim-server-inbox server))))
    (setf (oe-sim-server-inbox server)
          (seq-remove (lambda (m) (eq (car m) client)) (oe-sim-server-inbox server))
          (oe-sim-client-connected client) nil
          (oe-sim-client-inbox client) nil)
    (dolist (m mine)
      (when (zerop (cl-random 2 state))
        (oe-sim-server-process server (car m) (cdr m)))))
  (with-current-buffer (oe-sim-client-buffer client)
    (overleaf--on-close overleaf--websocket)))

(defun oe-sim-reconnect (server client)
  "Reconnect CLIENT like `overleaf--start-connection' does.
The server then announces the project with a new public id, upon which
the client itself requests the document."
  (let ((ws (oe-sim-client-ws client)) (buffer (oe-sim-client-buffer client))
        (id (format "client-%d" (cl-incf (oe-sim-server-connections server)))))
    (with-current-buffer buffer
      (overleaf--capture-reconnect-state)
      (setq buffer-read-only t
            overleaf--doc-version -2
            overleaf--early-updates nil
            overleaf--user-id ""
            overleaf--websocket ws
            overleaf--user-positions (make-hash-table :test #'equal)))
    (puthash ws buffer overleaf--ws->buffer-table)
    (setf (oe-sim-client-connected client) t
          (oe-sim-client-public-id client) id)
    (oe-sim-send client (concat "5:::" (json-encode
                                        `(:name "joinProjectResponse"
                                          :args [(:publicId ,id :project (:name "sim"))]))))))

(defun oe-sim-noise (client state)
  "Send CLIENT a message unrelated to its document's content."
  (oe-sim-send
   client
   (concat "5:::"
           (pcase (cl-random 3 state)
             (0 (json-encode '(:name "otUpdateApplied"
                               :args [(:doc "other" :op [(:p 0 :i "zz")] :v 1 :lastV 0 :hash "x")])))
             (1 (json-encode `(:name "clientTracking.clientUpdated"
                               :args [(:id "u1" :name "Ann" :email "ann@example.org"
                                       :row ,(cl-random 4 state) :column ,(cl-random 8 state)
                                       :doc_id "doc")])))
             (2 (json-encode '(:name "serverPing" :args [(:timestamp 1)])))))))

(defun oe-sim-fire-timers ()
  (let ((timers (reverse oe-sim--timers)))
    (setq oe-sim--timers nil)
    (dolist (timer timers) (apply (car timer) (cdr timer)))
    timers))

;;;; Driver

(defun oe-sim-step (server state)
  "Perform one random event."
  (let* ((clients (oe-sim-server-clients server))
         (client (nth (cl-random (length clients) state) clients))
         (buffer (oe-sim-client-buffer client))
         (kind (cl-random 10 state)))
    (pcase kind
      (0 (with-current-buffer buffer
           (if (plist-get oe-sim--options :commands)
               (oe-sim-command-edit state)
             (oe-sim-local-edit state))
           (undo-boundary)))
      (1 (overleaf--flush-edit-queue buffer))
      (2 (when-let* ((msg (pop (oe-sim-server-inbox server))))
           (oe-sim-server-process server (car msg) (cdr msg))))
      (3 (when-let* ((frame (pop (oe-sim-client-inbox client))))
           (overleaf--on-message (oe-sim-client-ws client) frame)))
      (4 (oe-sim-fire-timers))
      (5 (when (plist-get oe-sim--options :undo)
           (with-current-buffer buffer
             (unless buffer-read-only
               (let ((last-command 'oe-sim) (this-command 'undo))
                 (overleaf--rebase-undo-before-command)
                 (condition-case err (undo)
                   (user-error nil)
                   ;; Emacs refuses to undo outside the narrowed region,
                   ;; and an `uncomment-region' that changed more than it
                   ;; reported.
                   (error (unless (string-match-p "outside visible portion\\|different from the announced"
                                                  (error-message-string err))
                            (signal (car err) (cdr err))))))
               (undo-boundary)))))
      (6 (when (plist-get oe-sim--options :narrow)
           (with-current-buffer buffer
             (if (zerop (cl-random 2 state))
                 (widen)
               (let ((a (1+ (cl-random (1+ (buffer-size)) state)))
                     (b (1+ (cl-random (1+ (buffer-size)) state))))
                 (narrow-to-region (min a b) (max a b)))))))
      (7 (when (plist-get oe-sim--options :reconnect)
           (if (oe-sim-client-connected client)
               (oe-sim-disconnect server client state)
             (oe-sim-reconnect server client))))
      (8 (when (plist-get oe-sim--options :noise)
           (oe-sim-noise client state)))
      (_ (with-current-buffer buffer
           (oe-sim-local-edit state)
           (undo-boundary))))))

(defun oe-sim-settle (server)
  "Deliver everything and flush every client until nothing is pending."
  (let ((rounds 0) (busy t))
    (while busy
      (setq busy nil rounds (1+ rounds))
      (when (> rounds 200) (error "Simulation did not settle"))
      (dolist (c (oe-sim-server-clients server))
        (unless (oe-sim-client-connected c)
          (oe-sim-reconnect server c)
          (setq busy t)))
      (when (oe-sim-fire-timers) (setq busy t))
      (dolist (c (oe-sim-server-clients server))
        (with-current-buffer (oe-sim-client-buffer c)
          (overleaf-queue-pending-edit (current-buffer))
          (when overleaf--edit-queue
            (overleaf--flush-edit-queue (current-buffer))
            (unless overleaf--edit-queue (setq busy t)))))
      (while (oe-sim-server-inbox server)
        (let ((msg (pop (oe-sim-server-inbox server))))
          (oe-sim-server-process server (car msg) (cdr msg)))
        (setq busy t))
      (dolist (c (oe-sim-server-clients server))
        (while (oe-sim-client-inbox c)
          (overleaf--on-message (oe-sim-client-ws c) (pop (oe-sim-client-inbox c)))
          (setq busy t))))))

(defun oe-sim-run (seed &rest args)
  "Run one simulation with SEED and return a failure description or nil.
ARGS: :clients, :steps, :doc (initial text), :track-changes, and
the extra event kinds of `oe-sim--options'.  With :strict, a conflict
backup counts as a failure."
  (let* ((state (cl-make-random-state seed))
         (oe-sim--options args)
         (oe-sim--timers nil)
         (server (make-oe-sim-server
                  :doc (oe-sim-u16 (or (plist-get args :doc) "Hello 𝑠 world\n中文\n"))
                  :version 3)))
    (setf (oe-sim-server-history server) (make-list 3 nil)
          (oe-sim-server-sources server) (make-list 3 nil))
    (unwind-protect
        (oe-sim-with-mocks server
          (dotimes (n (or (plist-get args :clients) 2))
            (oe-sim-make-client server n (plist-get args :track-changes)))
          (dotimes (_ (or (plist-get args :steps) 40))
            (oe-sim-step server state))
          (oe-sim-settle server)
          (dolist (c (oe-sim-server-clients server))
            (with-current-buffer (oe-sim-client-buffer c)
              (when (or overleaf--edit-queue overleaf--edits-in-flight)
                (push (list 'unsent (buffer-name) overleaf--edit-queue
                            (length overleaf--edits-in-flight))
                      (oe-sim-server-errors server)))))
          (let ((expected (oe-sim-from-u16 (oe-sim-server-doc server))))
            (or (and (oe-sim-server-errors server)
                     (list :seed seed :errors (reverse (oe-sim-server-errors server))))
                (and (plist-get args :strict) (oe-sim-server-conflicts server)
                     (list :seed seed :conflicts (oe-sim-server-conflicts server)))
                (cl-loop for c in (oe-sim-server-clients server)
                         for text = (with-current-buffer (oe-sim-client-buffer c)
                                      (save-restriction (widen) (buffer-string)))
                         unless (equal text expected)
                         return (list :seed seed :diverged (buffer-name (oe-sim-client-buffer c))
                                      :client text :server expected)))))
      (oe-sim-cleanup server))))

;;;; Model self-checks

(ert-deftest oe-sim-model-utf16-roundtrip-and-hash ()
  (let ((text "x 𝑠> 0: 𝐽(𝜔) = 𝜋𝐷(𝜔) ⎧ 中\n"))
    (should (equal (oe-sim-from-u16 (oe-sim-u16 text)) text))
    (should (= (length (oe-sim-u16 text)) 31))
    ;; Value from Overleaf's _computeHash in Node.
    (should (equal (oe-sim-hash (oe-sim-u16 text)) "8eed407cabcd8891f5bcaa50830df08ba47f68a9"))))

(ert-deftest oe-sim-model-transform-converges ()
  ;; The model server's transform must itself satisfy TP1.
  (let ((state (cl-make-random-state 11)))
    (dotimes (_ 500)
      (let* ((base "abcdef中\nxyz")
             (a (oe-random-ops base state))
             (b (oe-random-ops base state))
             (x (oe-sim-transform-x a b)))
        (should (equal (oe-sim-apply (oe-sim-apply base a) (cadr x))
                       (oe-sim-apply (oe-sim-apply base b) (car x))))))))

;;;; Simulations

(defun oe-sim-check (seeds &rest args)
  (let ((failures (delq nil (mapcar (lambda (seed) (apply #'oe-sim-run seed args)) seeds))))
    (should-not (car failures))))

(ert-deftest oe-sim-two-clients-converge ()
  (oe-sim-check (number-sequence 1 150) :clients 2 :steps 40))

(ert-deftest oe-sim-three-clients-converge ()
  (oe-sim-check (number-sequence 1 60) :clients 3 :steps 60))

(ert-deftest oe-sim-track-changes-converge ()
  (oe-sim-check (number-sequence 1 40) :clients 2 :steps 40 :track-changes t))

(ert-deftest oe-sim-single-client-never-diverges ()
  ;; No concurrency at all: any failure here is a pure client bug.
  (oe-sim-check (number-sequence 1 80) :clients 1 :steps 60))

(ert-deftest oe-sim-undo-converges ()
  (oe-sim-check (number-sequence 1 60) :clients 2 :steps 50 :undo t))

(ert-deftest oe-sim-narrowed-buffers-converge ()
  (oe-sim-check (number-sequence 1 60) :clients 2 :steps 50 :narrow t))

(ert-deftest oe-sim-unrelated-messages-are-harmless ()
  (oe-sim-check (number-sequence 1 40) :clients 2 :steps 50 :noise t))

(ert-deftest oe-sim-reconnect-without-concurrency-never-conflicts ()
  ;; Alone, nothing can justify a conflict prompt after a reconnect.
  (oe-sim-check (number-sequence 1 80) :clients 1 :steps 60 :reconnect t :strict t))

(ert-deftest oe-sim-reconnects-merge-without-conflicts ()
  ;; Rejoining from the last known version merges whatever others did
  ;; meanwhile, so no reconnect may fall back to the conflict prompt.
  (oe-sim-check (number-sequence 1 80) :clients 2 :steps 50 :reconnect t :strict t))

(ert-deftest oe-sim-edge-documents-converge ()
  (oe-sim-check (number-sequence 1 30) :clients 2 :steps 40 :doc "")
  (oe-sim-check (number-sequence 1 30) :clients 2 :steps 40 :doc "x"))

(ert-deftest oe-sim-everything-at-once ()
  (oe-sim-check (number-sequence 1 60) :clients 3 :steps 80
                :undo t :narrow t :noise t :reconnect t :track-changes t :strict t))

(ert-deftest oe-sim-editing-commands-converge ()
  (oe-sim-check (number-sequence 1 100) :clients 1 :steps 60 :commands t)
  (oe-sim-check (number-sequence 1 60) :clients 3 :steps 80 :commands t
                :undo t :narrow t :noise t :reconnect t :strict t))

(ert-deftest oe-sim-reconnects-merge-after-history-is-gone ()
  ;; The server keeps little history, so rejoining mostly finds the missed
  ;; updates gone; pending edits must still merge without a conflict.
  (oe-sim-check (number-sequence 1 80) :clients 3 :steps 80 :reconnect t :strict t :history 1))

(provide 'overleaf-sim-tests)
;;; overleaf-sim-tests.el ends here
