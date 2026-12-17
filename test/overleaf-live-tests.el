;;; overleaf-live-tests.el --- Optional tests against a real Overleaf server -*- lexical-binding: t; -*-

;; These tests connect real clients to an Overleaf instance.  They are
;; skipped unless all of the following environment variables are set:
;;
;;   OVERLEAF_TEST_URL      e.g. https://overleaf.example.org
;;   OVERLEAF_TEST_COOKIES  the Cookie header of a logged-in session
;;   OVERLEAF_TEST_PROJECT  id of a scratch project
;;   OVERLEAF_TEST_DOC      id of a document in it that may be overwritten
;;
;; The document's text is restored at the end of every test.

(require 'overleaf)
(require 'ert)
(require 'overleaf-sim-tests
         (expand-file-name "overleaf-sim-tests"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defun oe-live-env (name)
  (let ((value (getenv name)))
    (and value (not (string-empty-p value)) value)))

(defun oe-live-configured-p ()
  (cl-every #'oe-live-env '("OVERLEAF_TEST_URL" "OVERLEAF_TEST_COOKIES"
                            "OVERLEAF_TEST_PROJECT" "OVERLEAF_TEST_DOC")))

(defvar oe-live--problems nil
  "Warnings, errors and conflict backups seen during a live test.")

(defun oe-live-wait (predicate timeout what)
  "Process network input until PREDICATE holds, failing after TIMEOUT seconds."
  (let ((deadline (+ (float-time) timeout)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (unless (funcall predicate)
      (ert-fail (list 'timeout what oe-live--problems)))))

(defun oe-live-text (buffer)
  (with-current-buffer buffer (overleaf--buffer-string)))

(defun oe-live-ready-p (buffer)
  (with-current-buffer buffer
    (and (overleaf--connected-p) (not buffer-read-only))))

(defun oe-live-connect (name)
  "Open a new buffer NAME connected to the test document."
  (let ((buffer (generate-new-buffer name)))
    (with-current-buffer buffer
      (setq-local overleaf-url (oe-live-env "OVERLEAF_TEST_URL")
                  overleaf-project-id (oe-live-env "OVERLEAF_TEST_PROJECT")
                  overleaf-document-id (oe-live-env "OVERLEAF_TEST_DOC")
                  overleaf-cookies "set by the live tests"
                  overleaf-auto-save nil)
      (overleaf-connect))
    (oe-live-wait (lambda () (oe-live-ready-p buffer)) 90 (list 'connect name))
    buffer))

(defun oe-live-idle-p (buffer)
  (with-current-buffer buffer
    (and (oe-live-ready-p buffer)
         (null overleaf--edit-queue)
         (null overleaf--edits-in-flight)
         (null overleaf--last-change-type))))

(defun oe-live-settle (buffers)
  "Flush BUFFERS until all are idle and show the same text."
  (oe-live-wait
   (lambda ()
     (dolist (b buffers)
       (when (oe-live-ready-p b) (overleaf--flush-edit-queue b)))
     (and (cl-every #'oe-live-idle-p buffers)
          (let ((text (oe-live-text (car buffers))))
            (cl-every (lambda (b) (equal (oe-live-text b) text)) buffers))))
   60 'settle))

(defun oe-live-server-text ()
  "The document text as a fresh client downloads it."
  (let ((buffer (oe-live-connect " *oe-live-check*")))
    (unwind-protect (oe-live-text buffer)
      (with-current-buffer buffer (overleaf-disconnect))
      (kill-buffer buffer))))

(defconst oe-live-snapshot-file
  (expand-file-name "../scratch/overleaf-test-original.txt"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "The test document's text before the first test touched it.
Kept until a session ends cleanly, so an interrupted run is undone by
the next one.")

(defun oe-live-restore (buffer text)
  "Make BUFFER's document TEXT again and wait until the server has it."
  (with-current-buffer buffer
    (let ((inhibit-read-only t))
      (with-temp-buffer
        (insert text)
        (overleaf--sync-surgically (current-buffer) buffer))))
  (oe-live-settle (list buffer)))

(defmacro oe-live-session (names &rest body)
  "Run BODY with a client buffer connected for each symbol in NAMES.
Fail on warnings, conflicts or prompts, and restore the document after."
  (declare (indent 1))
  `(progn
     (skip-unless (oe-live-configured-p))
     (let ((oe-live--problems nil) (inhibit-message t) ,@(mapcar #'list names))
       (cl-letf (((symbol-function 'overleaf--get-cookies)
                  (lambda () (oe-live-env "OVERLEAF_TEST_COOKIES")))
                 ;; `overleaf--warn' is a macro around this.
                 ((symbol-function 'display-warning)
                  (lambda (_type message &rest _) (push message oe-live--problems)))
                 ((symbol-function 'overleaf--save-local-backup)
                  (lambda (_) (push 'conflict oe-live--problems) "backup"))
                 ;; Batch Emacs would wait for an answer on stdin forever.
                 ((symbol-function 'y-or-n-p)
                  (lambda (prompt) (push (list 'prompt prompt) oe-live--problems) nil))
                 ((symbol-function 'yes-or-no-p)
                  (lambda (prompt) (push (list 'prompt prompt) oe-live--problems) nil)))
         (let (original)
           (unwind-protect
               (with-timeout (600 (ert-fail (list 'deadline oe-live--problems)))
                 ,@(cl-loop for n in names
                            collect `(setq ,n (oe-live-connect ,(format " *oe-live-%s*" n))))
                 (if (file-exists-p oe-live-snapshot-file)
                     (progn
                       (setq original (with-temp-buffer
                                        (insert-file-contents oe-live-snapshot-file)
                                        (buffer-string)))
                       (oe-live-restore ,(car names) original)
                       (oe-live-settle (list ,@names)))
                   (setq original (oe-live-text ,(car names)))
                   (make-directory (file-name-directory oe-live-snapshot-file) t)
                   (with-temp-file oe-live-snapshot-file (insert original)))
                 ,@body
                 (oe-live-settle (list ,@names))
                 (should (equal (oe-live-server-text) (oe-live-text ,(car names))))
                 (should-not oe-live--problems))
             (when (and original (buffer-live-p ,(car names))
                        (ignore-errors (oe-live-restore ,(car names) original) t)
                        (equal (oe-live-server-text) original))
               (delete-file oe-live-snapshot-file))
             (dolist (b (list ,@names))
               (when (buffer-live-p b)
                 (with-current-buffer b (overleaf-disconnect))
                 (kill-buffer b)))))))))

;;;; Tests

(ert-deftest oe-live-concurrent-scripted-edits ()
  (oe-live-session (a b)
    (with-current-buffer a
      (goto-char (point-min))
      (insert "% live test line\n$x\\in[0,1],2$\n"))
    (with-current-buffer b
      (goto-char (point-max))
      (insert "\nB was here: 中文 \"quoted\" ::: {}"))
    ;; Both send before seeing the other's edit.
    (overleaf--flush-edit-queue a)
    (overleaf--flush-edit-queue b)
    (with-current-buffer a
      (goto-char (point-max))
      (insert "\n𝒩=\n√\n|𝜓𝑔(0)|2 + |𝛼(0)|2."))
    (with-current-buffer b
      (goto-char (point-min))
      (insert "TOP ")
      (upcase-region (point-min) (min (point-max) 30)))
    (oe-live-settle (list a b))
    (should (string-match-p (regexp-quote "��=\n√") (oe-live-text a)))))

(ert-deftest oe-live-randomized-two-clients ()
  (oe-live-session (a b)
    (let ((state (cl-make-random-state 4242)))
      (dotimes (_ 60)
        (let ((buffer (if (zerop (cl-random 2 state)) a b)))
          (with-current-buffer buffer
            (unless buffer-read-only
              (oe-sim-local-edit state)
              (undo-boundary)))
          (when (zerop (cl-random 3 state))
            (overleaf--flush-edit-queue buffer))
          (accept-process-output nil 0.02))))))

(ert-deftest oe-live-editing-commands ()
  ;; Mostly deleting Emacs commands, some of which misreport their
  ;; changes to the change hooks.
  (oe-live-session (a b)
    (let ((state (cl-make-random-state 777))
          (oe-sim--server (make-oe-sim-server)))
      (dotimes (_ 80)
        (let ((buffer (if (zerop (cl-random 2 state)) a b)))
          (with-current-buffer buffer
            (unless buffer-read-only
              (oe-sim-command-edit state)
              (undo-boundary)))
          (when (zerop (cl-random 3 state))
            (overleaf--flush-edit-queue buffer))
          (accept-process-output nil 0.02)))
      (should-not (oe-sim-server-errors oe-sim--server)))))

(ert-deftest oe-live-reconnect-replays-pending-edits ()
  (oe-live-session (a)
    (with-current-buffer a
      (goto-char (point-max))
      (insert "\nbefore the drop")
      (overleaf--flush-edit-queue a)
      (insert " and queued while dropping")
      ;; Drop the connection under the client, as a network loss would.
      (websocket-close overleaf--websocket)
      (insert ", plus typed offline"))
    (oe-live-wait (lambda () (oe-live-ready-p a)) 60 'reconnect)
    (oe-live-settle (list a))
    (should (string-suffix-p "before the drop and queued while dropping, plus typed offline"
                             (oe-live-text a)))))

(ert-deftest oe-live-stress-simultaneous-edits ()
  ;; Four clients edit in bursts with barely any time for messages to
  ;; arrive in between; now and then one of them loses its connection.
  (oe-live-session (a b c d)
    (let ((state (cl-make-random-state 777))
          (clients (list a b c d))
          (steps (string-to-number (or (oe-live-env "OVERLEAF_TEST_STRESS_STEPS") "300"))))
      (dotimes (_ steps)
        (let ((buffer (nth (cl-random 4 state) clients)))
          (with-current-buffer buffer
            (unless buffer-read-only
              (dotimes (_ (1+ (cl-random 3 state)))
                (oe-sim-local-edit state)
                (undo-boundary))))
          ;; Overleaf rate-limits joining a project, so drops stay rare.
          (pcase (cl-random 80 state)
            (0 (with-current-buffer buffer
                 (when (overleaf--connected-p)
                   (websocket-close overleaf--websocket))))
            ((pred (> 48)) (when (oe-live-ready-p buffer)
                             (overleaf--flush-edit-queue buffer))))
          (accept-process-output nil (if (zerop (cl-random 4 state)) 0.02 0))))
      (oe-live-wait (lambda () (cl-every #'oe-live-ready-p clients)) 180 'reconnect-all))))

(ert-deftest oe-live-unusual-characters-round-trip ()
  ;; What a fresh client downloads must equal the live text.  Overleaf
  ;; stores lines split at \r, so carriage returns must not reach it.
  (oe-live-session (a)
    (dolist (text '("x\ry" "x\r\ny" "x\0y" "x\fy" "x\vy" "x\x7fy"
                    "x\u2028y" "x\ufeffy" "x👩\u200d💻y" "xe\u0301y"))
      (with-current-buffer a
        (goto-char (point-max))
        (insert "\n" text))
      (oe-live-settle (list a))
      (should (equal (oe-live-server-text) (oe-live-text a))))))

(ert-deftest oe-live-long-offline-period ()
  ;; While A is away, B makes many separately acknowledged edits; A then
  ;; rejoins from its old version and merges its offline edits.
  (oe-live-session (a b)
    (with-current-buffer a (overleaf-disconnect))
    (let ((n (string-to-number (or (oe-live-env "OVERLEAF_TEST_OFFLINE_UPDATES") "60"))))
      (dotimes (i n)
        (with-current-buffer b
          (goto-char (point-max))
          (insert (format " b%d" i)))
        (oe-live-settle (list b))))
    (with-current-buffer a
      (goto-char (point-min))
      (insert "offline edit at the top\n")
      (overleaf-connect))
    (oe-live-wait (lambda () (oe-live-ready-p a)) 60 'reconnect)
    (oe-live-settle (list a b))
    (should (string-prefix-p "offline edit at the top\n" (oe-live-text b)))))

(ert-deftest oe-live-open-while-someone-types ()
  (oe-live-session (b)
    (dotimes (round 5)
      (let ((a (generate-new-buffer " *oe-live-opener*")))
        (with-current-buffer a
          (setq-local overleaf-url (oe-live-env "OVERLEAF_TEST_URL")
                      overleaf-project-id (oe-live-env "OVERLEAF_TEST_PROJECT")
                      overleaf-document-id (oe-live-env "OVERLEAF_TEST_DOC")
                      overleaf-cookies "set by the live tests"
                      overleaf-auto-save nil)
          (overleaf-connect))
        (unwind-protect
            (progn
              ;; B keeps typing while A negotiates and downloads.
              (while (not (oe-live-ready-p a))
                (with-current-buffer b
                  (goto-char (point-max))
                  (insert (format "%d" round)))
                (overleaf--flush-edit-queue b)
                (accept-process-output nil 0.01))
              (oe-live-settle (list a b)))
          (with-current-buffer a (overleaf-disconnect))
          (kill-buffer a))))))

(defun oe-live-send-raw (buffer ops)
  "Send OPS from BUFFER's connection as another editor would, unchecked."
  (with-current-buffer buffer
    (websocket-send-text
     overleaf--websocket
     (format "5:%d+::%s" (cl-incf overleaf--sequence-id)
             (json-encode
              `(:name "applyOtUpdate"
                :args [,overleaf-document-id
                       (:doc ,overleaf-document-id :op ,ops
                        :v ,overleaf--server-version)]))))))

(ert-deftest oe-live-edits-only-other-editors-send ()
  ;; A comment op and a multi-component update without hash, sent over a
  ;; third connection, must be applied (or ignored) correctly by A and B.
  (oe-live-session (a b)
    (let ((x (oe-live-connect " *oe-live-raw*")))
      (unwind-protect
          (let* ((text (oe-live-text x))
                 (word (and (string-match "[a-z]+" text) (match-string 0 text)))
                 (p (match-beginning 0)))
            (oe-live-send-raw x `[(:c ,word :p ,p :t ,(overleaf--random-hex-string 24))])
            (accept-process-output nil 1)
            (with-current-buffer x
              (setq overleaf--server-version (1+ overleaf--server-version)))
            (oe-live-send-raw x `[(:p 0 :i "multi ") (:p ,(+ 6 p) :d ,word)
                                  (:p ,(+ 6 p) :i ,(upcase word))])
            (oe-live-wait (lambda () (string-prefix-p "multi " (oe-live-text a))) 30 'raw-update)
            (oe-live-settle (list a b)))
        (with-current-buffer x (overleaf-disconnect))
        (kill-buffer x)))))

(ert-deftest oe-live-large-paste-while-typing ()
  (oe-live-session (a b)
    (let ((big (mapconcat (lambda (i) (format "Line %d: \\alpha + 中文 = 𝑠 \\\\" i))
                          (number-sequence 1 3000) "\n"))
          (start (float-time)))
      (with-current-buffer a
        (goto-char (point-max))
        (insert "\n" big))
      (overleaf--flush-edit-queue a)
      (dotimes (i 50)
        (with-current-buffer b
          (goto-char (1+ (random (1+ (buffer-size)))))
          (insert "b"))
        (overleaf--flush-edit-queue b)
        (accept-process-output nil 0.01))
      (oe-live-settle (list a b))
      (should (< (- (float-time) start) 60)))))

(ert-deftest oe-live-workspace-clone-pull-open-upload ()
  (require 'overleaf-workspace)
  (oe-live-session (a)
    (let* ((root (file-name-as-directory (make-temp-file "oe-live-ws" t)))
           (default-directory root)
           (main (expand-file-name "main.tex" root))
           (pulled nil)
           (folder-id nil)
           (ws-buffer nil))
      (unwind-protect
          (progn
            ;; Clone.
            (overleaf-workspace--write root (list :url (oe-live-env "OVERLEAF_TEST_URL")
                                                  :project-id (oe-live-env "OVERLEAF_TEST_PROJECT")
                                                  :entities nil))
            (overleaf-workspace-pull root (lambda (r) (setq pulled r)))
            (oe-live-wait (lambda () pulled) 60 'clone)
            (should (equal (overleaf-workspace--read-file main nil) (oe-live-text a)))
            ;; Server and local file change in different places, then pull.
            (with-current-buffer a
              (goto-char (point-max))
              (insert "\n% remote edit"))
            (oe-live-settle (list a))
            (overleaf-workspace--write-file
             main (concat "% local edit\n" (overleaf-workspace--read-file main nil)) nil)
            (setq pulled nil)
            (overleaf-workspace-pull root (lambda (r) (setq pulled r)))
            (oe-live-wait (lambda () pulled) 60 'pull)
            (should (eq (car-safe (cdr (assoc "main.tex" pulled))) :merged))
            (let ((text (overleaf-workspace--read-file main nil)))
              (should (string-prefix-p "% local edit\n" text))
              (should (string-suffix-p "% remote edit" text)))
            ;; Opening the file connects it and sends the local edit.
            (setq ws-buffer (find-file-noselect main))
            (with-current-buffer ws-buffer
              (setq-local overleaf-cookies "set by the live tests")
              (overleaf-workspace--connect-buffer))
            (oe-live-wait (lambda () (oe-live-ready-p ws-buffer)) 90 'workspace-connect)
            (oe-live-settle (list a ws-buffer))
            (should (string-prefix-p "% local edit\n" (oe-live-text a)))
            (should-not (string-match-p "Local Variables" (oe-live-text ws-buffer)))
            ;; Upload a new document and a binary file into a new folder.
            (overleaf-workspace--write-file (expand-file-name "probe/new.tex" root) "new doc\n" nil)
            (overleaf-workspace--write-file (expand-file-name "probe/pic.png" root)
                                            (unibyte-string #x89 ?P ?N ?G 0 1 2) t)
            (overleaf-workspace-upload (expand-file-name "probe/new.tex" root))
            (overleaf-workspace-upload (expand-file-name "probe/pic.png" root))
            (let ((entities (plist-get (overleaf-workspace--read root) :entities)))
              (should (eq (plist-get (cdr (assoc "probe/new.tex" entities)) :type) 'doc))
              (should (eq (plist-get (cdr (assoc "probe/pic.png" entities)) :type) 'file)))
            (let ((tree (overleaf-workspace--entities
                         (overleaf-workspace--fetch-tree-sync (oe-live-env "OVERLEAF_TEST_URL")
                                                              (oe-live-env "OVERLEAF_TEST_PROJECT")))))
              (setq folder-id (plist-get (cdr (assoc "probe/" tree)) :id))
              (should (assoc "probe/new.tex" tree))
              (should (assoc "probe/pic.png" tree))))
        (when (buffer-live-p ws-buffer)
          (with-current-buffer ws-buffer
            (overleaf-disconnect)
            (set-buffer-modified-p nil))
          (kill-buffer ws-buffer))
        (when folder-id
          (let ((overleaf-url (oe-live-env "OVERLEAF_TEST_URL")))
            (plz 'delete (format "%s/project/%s/folder/%s" (overleaf--url)
                                 (oe-live-env "OVERLEAF_TEST_PROJECT") folder-id)
              :headers `(("Cookie" . ,(overleaf--get-cookies))
                         ("X-Csrf-Token" . ,(overleaf-workspace--csrf-token overleaf-url))
                         ("Origin" . ,(overleaf--url))))))
        (delete-directory root t)))))

(ert-deftest oe-live-workspace-push ()
  (require 'overleaf-workspace)
  (oe-live-session (a)
    (let* ((root (file-name-as-directory (make-temp-file "oe-live-ws" t)))
           (main (expand-file-name "main.tex" root))
           (done nil)
           (results nil)
           (pull-now (lambda ()
                   (setq done nil)
                   (overleaf-workspace-pull root (lambda (r) (setq done r)))
                   (oe-live-wait (lambda () done) 60 'pull)))
           (push-now (lambda ()
                   (setq done nil)
                   (overleaf-workspace-push root (lambda (r) (setq results r done t)))
                   (oe-live-wait (lambda () done) 60 'push)
                   results)))
      (unwind-protect
          (progn
            (overleaf-workspace--write root (list :url (oe-live-env "OVERLEAF_TEST_URL")
                                                  :project-id (oe-live-env "OVERLEAF_TEST_PROJECT")
                                                  :entities nil))
            (funcall pull-now)
            ;; An edit to the closed file reaches the live client.
            (overleaf-workspace--write-file
             main (concat (overleaf-workspace--read-file main nil) "\n% pushed 𝑠") nil)
            (should (equal (funcall push-now) '(("main.tex" . :pushed))))
            (oe-live-settle (list a))
            (should (string-suffix-p "\n% pushed ��" (oe-live-text a)))
            (should (equal (oe-live-text a) (overleaf-workspace--read-file main nil)))
            (should-not (funcall push-now))
            ;; Changed on both sides: refused until pulled.
            (with-current-buffer a
              (goto-char (point-min))
              (insert "% remote edit\n"))
            (oe-live-settle (list a))
            (overleaf-workspace--write-file
             main (concat (overleaf-workspace--read-file main nil) "\n% local edit") nil)
            (should (equal (funcall push-now) '(("main.tex" :failed "changed on Overleaf; pull first"))))
            (oe-live-settle (list a))
            (should-not (string-match-p "% local edit" (oe-live-text a)))
            (funcall pull-now)
            (should (equal (funcall push-now) '(("main.tex" . :pushed))))
            (oe-live-settle (list a))
            (should (string-prefix-p "% remote edit\n" (oe-live-text a)))
            (should (string-suffix-p "\n% local edit" (oe-live-text a)))
            (should (equal (oe-live-text a) (overleaf-workspace--read-file main nil))))
        (delete-directory root t)))))

(provide 'overleaf-live-tests)
;;; overleaf-live-tests.el ends here
