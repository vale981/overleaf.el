;;; overleaf-workspace-tests.el --- Tests for overleaf-workspace.el  -*- lexical-binding: t; -*-

(require 'ert)
(require 'overleaf-tests (expand-file-name "overleaf-tests"
                                           (file-name-directory (or load-file-name buffer-file-name))))
(require 'overleaf-workspace)

(defconst ow-tree
  '(:_id "root" :name "rootFolder" :fileRefs nil
    :docs ((:_id "d-main" :name "main.tex"))
    :folders ((:_id "f-figs" :name "figs" :folders nil :docs ((:_id "d-sec" :name "sec.tex"))
               :fileRefs ((:_id "x-plot" :name "plot.png" :hash "h1")))))
  "A project tree shaped like joinProjectResponse's root folder.")

(ert-deftest ow-entities-from-tree ()
  (should (equal (overleaf-workspace--entities ow-tree)
                 '(("" :type folder :id "root")
                   ("main.tex" :type doc :id "d-main")
                   ("figs/" :type folder :id "f-figs")
                   ("figs/sec.tex" :type doc :id "d-sec")
                   ("figs/plot.png" :type file :id "x-plot" :hash "h1")))))

(ert-deftest ow-git-blob-hash ()
  ;; The hash the live server reported for these bytes.
  (should (equal (overleaf-workspace--hash (unibyte-string #x89 ?P ?N ?G ?\r ?\n #x1a ?\n
                                                           ?b ?i ?n ?a ?r ?y 0 1))
                 "dbea35ce58f9abb406b4a535fd10813cb6cbc94b")))

(ert-deftest ow-decide-documents ()
  (should (eq (overleaf-workspace--decide nil "b" "r") :write))
  (should (eq (overleaf-workspace--decide "x" "b" "x") :synced))
  (should (eq (overleaf-workspace--decide "b" "b" "r") :write))
  (should (eq (overleaf-workspace--decide "l" "b" "b") :keep))
  (should (eq (overleaf-workspace--decide "l" nil "r") :conflict))
  ;; Like git, diff3 counts changes to adjacent lines as overlapping.
  (should (equal (overleaf-workspace--decide "A\nb\nc\n" "a\nb\nc\n" "a\nb\nC\n")
                 '(:merged "A\nb\nC\n")))
  (should (eq (overleaf-workspace--decide "a\nB\nc\n" "a\nb\nc\n" "a\nb\nC\n") :conflict))
  (should (eq (overleaf-workspace--decide "a\nL\nc\n" "a\nb\nc\n" "a\nR\nc\n") :conflict)))

(ert-deftest ow-decide-files ()
  (should (eq (overleaf-workspace--decide-file nil "b" "r") :write))
  (should (eq (overleaf-workspace--decide-file "r" "b" "r") :synced))
  (should (eq (overleaf-workspace--decide-file "b" "b" "r") :write))
  (should (eq (overleaf-workspace--decide-file "l" "b" "b") :keep))
  (should (eq (overleaf-workspace--decide-file "l" "b" "r") :conflict)))

;;;; Pulling against a fake project

(defvar ow-remote nil
  "Fake server contents: alist of entity id to content.")
(defvar ow-downloads nil
  "Entity ids downloaded during a test.")

(defmacro ow-with-workspace (tree remote &rest body)
  "Run BODY in a fresh workspace `root' of a project with TREE and REMOTE."
  (declare (indent 2))
  `(let* ((root (file-name-as-directory (make-temp-file "ow-ws" t)))
          (default-directory root)
          (ow-remote ,remote)
          (ow-downloads nil)
          (inhibit-message t))
     (unwind-protect
         (cl-letf (((symbol-function 'overleaf-workspace--fetch-tree)
                    (lambda (_url _project callback &optional _errback)
                      (funcall callback ,tree)))
                   ((symbol-function 'overleaf-workspace--download)
                    (lambda (_meta entity then _fail)
                      (push (plist-get (cdr entity) :id) ow-downloads)
                      (funcall then (cdr (assoc (plist-get (cdr entity) :id) ow-remote))))))
           (overleaf-workspace--write root '(:url "https://overleaf.invalid" :project-id "p"
                                             :entities nil))
           ,@body)
       (delete-directory root t))))

(defun ow-pull ()
  "Pull the current workspace and return the results."
  (let (results)
    (overleaf-workspace-pull (overleaf-workspace-root) (lambda (r) (setq results r)))
    results))

(defun ow-file (path)
  (overleaf-workspace--read-file (expand-file-name path) nil))

(defun ow-set-file (path text)
  (overleaf-workspace--write-file (expand-file-name path) text nil))

(ert-deftest ow-clone-downloads-everything ()
  (let ((png (unibyte-string #x89 ?P ?N ?G 0 1 2)))
    (ow-with-workspace
        (plist-put (copy-tree ow-tree) :folders
                   `((:_id "f-figs" :name "figs" :folders nil
                      :docs ((:_id "d-sec" :name "sec.tex"))
                      :fileRefs ((:_id "x-plot" :name "plot.png"
                                  :hash ,(overleaf-workspace--hash png))))))
        `(("d-main" . "main\n") ("d-sec" . "section 中文 𝑠\n") ("x-plot" . ,png))
      (ow-pull)
      (should (equal (ow-file "main.tex") "main\n"))
      (should (equal (ow-file "figs/sec.tex") "section 中文 𝑠\n"))
      (should (equal (overleaf-workspace--read-file (expand-file-name "figs/plot.png") t) png))
      ;; A second pull downloads the documents again but not the unchanged file.
      (setq ow-downloads nil)
      (ow-pull)
      (should-not (member "x-plot" ow-downloads)))))

(ert-deftest ow-pull-keeps-merges-and-defers-conflicts ()
  (ow-with-workspace ow-tree
      '(("d-main" . "a\nb\nc\n") ("d-sec" . "one\ntwo\n") ("x-plot" . "img"))
    (ow-pull)
    ;; Local edits: main.tex and sec.tex; the server changes both too.
    (ow-set-file "main.tex" "A\nb\nc\n")
    (ow-set-file "figs/sec.tex" "LOCAL\ntwo\n")
    (setq ow-remote '(("d-main" . "a\nb\nC\n") ("d-sec" . "REMOTE\ntwo\n") ("x-plot" . "img")))
    (let ((results (ow-pull)))
      (should (equal (ow-file "main.tex") "A\nb\nC\n"))
      (should (equal (cdr (assoc "figs/sec.tex" results)) :conflict))
      (should (equal (ow-file "figs/sec.tex") "LOCAL\ntwo\n"))
      (should (equal (overleaf-workspace--conflicts default-directory) '("figs/sec.tex"))))
    ;; Only the local side changed: kept, and not reported as a conflict.
    (ow-set-file "main.tex" "A\nb\nC\nmore\n")
    (should (eq (cdr (assoc "main.tex" (ow-pull))) :keep))
    (should (equal (ow-file "main.tex") "A\nb\nC\nmore\n"))))

(ert-deftest ow-pull-never-deletes ()
  (ow-with-workspace ow-tree '(("d-main" . "m\n") ("d-sec" . "s\n") ("x-plot" . "img"))
    (ow-pull)
    (ow-set-file "local-only.tex" "mine\n")
    (let ((results (cl-letf (((symbol-function 'overleaf-workspace--fetch-tree)
                              (lambda (_u _p callback &optional _e)
                                (funcall callback (plist-put (copy-tree ow-tree) :folders nil)))))
                     (ow-pull))))
      (should (eq (cdr (assoc "figs/sec.tex" results)) :gone))
      (should (file-exists-p "figs/sec.tex"))
      (should (file-exists-p "local-only.tex"))
      (should-not (assoc "local-only.tex" results)))))

(defvar ow-opened-externally nil
  "Files `ow-openwith-handler' was asked to read.")

(defun ow-openwith-handler (operation &rest args)
  "Like openwith's handler: reading a file opens it in another program."
  (if (eq operation 'insert-file-contents)
      (progn (push (car args) ow-opened-externally)
             (error "Opened %s in external program" (file-name-nondirectory (car args))))
    (let ((inhibit-file-name-handlers (cons 'ow-openwith-handler
                                            (and (eq inhibit-file-name-operation operation)
                                                 inhibit-file-name-handlers)))
          (inhibit-file-name-operation operation))
      (apply operation args))))

(ert-deftest ow-pull-reads-files-past-openwith ()
  ;; Cloning into a directory that already has the figures.
  (ow-with-workspace ow-tree '(("d-main" . "m\n") ("d-sec" . "s\n") ("x-plot" . "img"))
    (ow-set-file "figs/plot.png" "local img")
    (let* ((ow-opened-externally nil)
           (file-name-handler-alist (cons '("\\.png\\'" . ow-openwith-handler)
                                          file-name-handler-alist))
           (results (ow-pull)))
      (should-not ow-opened-externally)
      (should (eq (cdr (assoc "figs/plot.png" results)) :conflict))
      (should-not overleaf-workspace--pulling)
      (should (plist-get (overleaf-workspace--read root) :last-pull)))))

(ert-deftest ow-pull-goes-on-after-an-error ()
  (ow-with-workspace ow-tree '(("d-main" . "m\n") ("d-sec" . "s\n") ("x-plot" . "img"))
    (let* ((write (symbol-function 'overleaf-workspace--write-file))
           (results (cl-letf (((symbol-function 'overleaf-workspace--write-file)
                               (lambda (file content binary)
                                 (when (string-suffix-p "/main.tex" file)
                                   (error "Disk full"))
                                 (funcall write file content binary))))
                      (ow-pull))))
      (should (equal (cdr (assoc "main.tex" results)) '(:failed "Disk full")))
      (should (eq (cdr (assoc "figs/sec.tex" results)) :write))
      (should (equal (ow-file "figs/sec.tex") "s\n"))
      (should-not overleaf-workspace--pulling)
      ;; The next pull fetches what failed.
      (should (eq (cdr (assoc "main.tex" (ow-pull))) :write))
      (should (equal (ow-file "main.tex") "m\n")))))

;;;; Pushing to a fake server

(defvar ow-versions nil
  "Fake server versions by document id.")
(defvar ow-inbox nil
  "Messages the fake server has yet to deliver, oldest first.")
(defvar ow-reject nil
  "Non-nil makes the fake server refuse updates with this message.")

(defun ow-server-receive (text)
  "Answer the client's Socket.IO message TEXT as Overleaf would."
  (let ((reply
         (cond
          ((string-match "\\`5:1\\+::\\(.*\\)\\'" text)
           (let* ((id (car (plist-get (json-parse-string (match-string 1 text) :object-type 'plist
                                                         :array-type 'list)
                                      :args))))
             (format "6:::1+[null,%s,%d,[],{}]"
                     (json-encode (vconcat (split-string (cdr (assoc id ow-remote)) "\n")))
                     (alist-get id ow-versions 0 nil #'equal))))
          ((string-match "\\`5:2\\+::\\(.*\\)\\'" text)
           (pcase-let* ((`(,id ,update) (plist-get (json-parse-string
                                                     (match-string 1 text)
                                                     :object-type 'plist :array-type 'list)
                                                    :args))
                        (version (alist-get id ow-versions 0 nil #'equal))
                        (new (overleaf--apply-ops-to-text (cdr (assoc id ow-remote))
                                                          (plist-get update :op))))
             (cond
              (ow-reject (format "6:::2+[{\"message\":\"%s\"}]" ow-reject))
              ((not (eql (plist-get update :v) version)) "6:::2+[{\"message\":\"Version mismatch\"}]")
              ((not (equal (plist-get update :hash) (overleaf--hash new)))
               "6:::2+[{\"message\":\"Invalid hash\"}]")
              (t (setq ow-remote (cons (cons id new)
                                       (seq-remove (lambda (e) (equal (car e) id)) ow-remote)))
                 (setf (alist-get id ow-versions nil nil #'equal) (1+ version))
                 "6:::2")))))))
    (when reply (setq ow-inbox (append ow-inbox (list reply))))))

(defun ow-push ()
  "Push the current workspace to the fake server and return the results."
  (let ((results nil)
        (session (make-overleaf-workspace--session :socket 'ow-socket)))
    (cl-letf (((symbol-function 'overleaf-workspace--open)
               (lambda (_url _project on-joined _errback) (funcall on-joined session ow-tree)))
              ((symbol-function 'websocket-send-text) (lambda (_ text) (ow-server-receive text)))
              ((symbol-function 'websocket-openp) (lambda (socket) (eq socket 'ow-socket)))
              ((symbol-function 'websocket-close) #'ignore))
      (overleaf-workspace-push (overleaf-workspace-root) (lambda (r) (setq results r)))
      (while ow-inbox
        (let ((message (pop ow-inbox)))
          (when-let* ((handler (overleaf-workspace--session-handler session)))
            (funcall handler message)))))
    results))

(defmacro ow-with-server (remote &rest body)
  "Run BODY in a pulled workspace of `ow-tree' whose server holds REMOTE."
  (declare (indent 1))
  `(ow-with-workspace ow-tree ,remote
     (let ((ow-versions nil) (ow-inbox nil) (ow-reject nil))
       (ow-pull)
       ,@body)))

(defun ow-base (path)
  (overleaf-workspace--read-file (overleaf-workspace--base-file default-directory path) nil))

(ert-deftest ow-push-sends-local-changes ()
  (ow-with-server '(("d-main" . "a\nb\nc\n") ("d-sec" . "s\n") ("x-plot" . "img"))
    (ow-set-file "main.tex" "a\nB\nc\nd\n")
    (should (equal (ow-push) '(("main.tex" . :pushed))))
    (should (equal (cdr (assoc "d-main" ow-remote)) "a\nB\nc\nd\n"))
    (should (equal (ow-base "main.tex") "a\nB\nc\nd\n"))
    (should (eq (alist-get "main.tex" (overleaf-workspace--file-states default-directory)
                           nil nil #'equal)
                'synced))
    ;; Nothing is left to push, and a pull finds nothing new.
    (should-not (ow-push))
    (should (eq (cdr (assoc "main.tex" (ow-pull))) :synced))))

(ert-deftest ow-push-leaves-documents-changed-on-overleaf ()
  (ow-with-server '(("d-main" . "a\nb\nc\n") ("d-sec" . "s\n") ("x-plot" . "img"))
    (ow-set-file "main.tex" "A\nb\nc\n")
    (setq ow-remote (cons '("d-main" . "a\nb\nC\n") ow-remote))
    (should (equal (ow-push) '(("main.tex" :failed "changed on Overleaf; pull first"))))
    (should (equal (cdr (assoc "d-main" ow-remote)) "a\nb\nC\n"))
    ;; Pulling merges both sides; then the merge goes up.
    (ow-pull)
    (should (equal (ow-push) '(("main.tex" . :pushed))))
    (should (equal (cdr (assoc "d-main" ow-remote)) "A\nb\nC\n"))))

(ert-deftest ow-push-sends-resolved-conflicts ()
  (ow-with-server '(("d-main" . "m\n") ("d-sec" . "one\ntwo\n") ("x-plot" . "img"))
    (ow-set-file "figs/sec.tex" "LOCAL\ntwo\n")
    (setq ow-remote (cons '("d-sec" . "REMOTE\ntwo\n") ow-remote))
    (ow-pull)
    (should (equal (overleaf-workspace--conflicts default-directory) '("figs/sec.tex")))
    ;; A file waiting to be resolved is not pushed.
    (should-not (ow-push))
    (overleaf-workspace--finish-resolve default-directory "figs/sec.tex" "BOTH\ntwo\n")
    (should (equal (ow-push) '(("figs/sec.tex" . :pushed))))
    (should (equal (cdr (assoc "d-sec" ow-remote)) "BOTH\ntwo\n"))
    (should-not (overleaf-workspace--conflicts default-directory))))

(ert-deftest ow-push-stores-text-as-overleaf-does ()
  (ow-with-server '(("d-main" . "a\n") ("d-sec" . "s\n") ("x-plot" . "img"))
    (ow-set-file "main.tex" "a\r\nb 𝑠\n")
    (should (equal (ow-push) '(("main.tex" . :pushed))))
    (should (equal (cdr (assoc "d-main" ow-remote)) "a\nb ��\n"))
    ;; The local file and the base match the server, so nothing stays modified.
    (should (equal (ow-file "main.tex") "a\nb ��\n"))
    (should (equal (ow-base "main.tex") "a\nb ��\n"))))

(ert-deftest ow-push-keeps-refused-changes ()
  (ow-with-server '(("d-main" . "a\n") ("d-sec" . "s\n") ("x-plot" . "img"))
    (ow-set-file "main.tex" "b\n")
    (ow-set-file "figs/sec.tex" "t\n")
    (setq ow-reject "Delete component does not match")
    (should (equal (sort (ow-push) (lambda (a b) (string< (car a) (car b))))
                   '(("figs/sec.tex" :failed "Delete component does not match")
                     ("main.tex" :failed "Delete component does not match"))))
    (should (equal (ow-base "main.tex") "a\n"))
    (should (equal (ow-file "main.tex") "b\n"))))

(ert-deftest ow-pull-skips-unsaved-buffers ()
  (ow-with-workspace ow-tree '(("d-main" . "m\n") ("d-sec" . "s\n") ("x-plot" . "img"))
    (ow-pull)
    (let ((buffer (find-file-noselect (expand-file-name "main.tex"))))
      (unwind-protect
          (progn
            (with-current-buffer buffer (insert "unsaved "))
            (setq ow-remote '(("d-main" . "changed\n") ("d-sec" . "s\n") ("x-plot" . "img")))
            (should (eq (cdr (assoc "main.tex" (ow-pull))) :unsaved))
            (should (equal (ow-file "main.tex") "m\n")))
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer)))))

;;;; First open of a workspace document

(defun ow-first-open (local base server)
  "Open a visited file with LOCAL text and ancestor BASE against SERVER.
Return (BUFFER-TEXT QUEUED-EDITS CONFLICT)."
  (let* ((root (file-name-as-directory (make-temp-file "ow-open" t)))
         (file (expand-file-name "main.tex" root))
         (conflict nil))
    (unwind-protect
        (progn
          (overleaf-workspace--write-file file local nil)
          (when base
            (overleaf-workspace--write-file (overleaf-workspace--base-file root "main.tex") base nil))
          (with-current-buffer (find-file-noselect file)
            (unwind-protect
                (cl-letf (((symbol-function 'websocket-openp) (lambda (_) t))
                          ((symbol-function 'run-with-timer) #'ignore)
                          ((symbol-function 'run-with-idle-timer) #'ignore)
                          ((symbol-function 'overleaf--save-local-backup)
                           (lambda (_) (setq conflict t) "backup")))
                  (setq-local overleaf--buffer (current-buffer)
                              overleaf-workspace-root root
                              overleaf-document-id "doc")
                  (oe-hooks)
                  (overleaf--capture-reconnect-state)
                  (setq-local overleaf--doc-version -2)
                  ;; Through the message parser, as live: it marks the
                  ;; buffer as receiving while the download is handled.
                  (overleaf--parse-message
                   nil (format "6:::1+[null,%s,5,[],{}]" (oe-join-doc-lines server)))
                  (overleaf-queue-pending-edit (current-buffer))
                  (list (buffer-string) overleaf--edit-queue conflict))
              (set-buffer-modified-p nil)
              (kill-buffer))))
      (delete-directory root t))))

(ert-deftest ow-first-open-merges-with-the-last-synced-version ()
  ;; Unchanged locally: the server's version, silently.
  (should (equal (ow-first-open "a\nb\n" "a\nb\n" "a\nB\n") '("a\nB\n" nil nil)))
  ;; Both changed, apart: merged, and the local part is sent.
  (pcase-let ((`(,text ,queue ,conflict) (ow-first-open "L\nb\nc\n" "a\nb\nc\n" "a\nb\nR\n")))
    (should (equal text "L\nb\nR\n"))
    (should (equal (oe-strict-apply "a\nb\nR\n" queue) "L\nb\nR\n"))
    (should-not conflict))
  ;; Overlapping: the conflict path as before.
  (should (nth 2 (ow-first-open "L\n" "a\n" "R\n"))))

(ert-deftest ow-no-file-local-variables-in-workspaces ()
  (with-temp-buffer
    (setq-local overleaf-workspace-root "/tmp/" overleaf-document-id "doc" overleaf-project-id "p")
    (cl-letf (((symbol-function 'overleaf--connected-p) (lambda () t)))
      (overleaf--write-buffer-variables))
    (should (equal (buffer-string) ""))))

(ert-deftest ow-status-shows-every-state ()
  (ow-with-workspace ow-tree '(("d-main" . "a\nb\nc\n") ("d-sec" . "s\n") ("x-plot" . "img"))
    (ow-pull)
    (ow-set-file "main.tex" "changed\n")
    (delete-file "figs/plot.png")
    (ow-set-file "new.tex" "mine\n")
    (ow-set-file "main.aux" "build output\n")
    (ow-set-file "figs/sec.tex" "LOCAL\n")
    (setq ow-remote '(("d-main" . "a\nb\nc\n") ("d-sec" . "REMOTE\n") ("x-plot" . "img")))
    (ow-pull)
    (delete-file "figs/plot.png")
    (let ((states (overleaf-workspace--file-states default-directory)))
      (should (eq (alist-get "main.tex" states nil nil #'equal) 'modified))
      (should (eq (alist-get "figs/sec.tex" states nil nil #'equal) 'conflict))
      (should (eq (alist-get "figs/plot.png" states nil nil #'equal) 'missing))
      (should (eq (alist-get "new.tex" states nil nil #'equal) 'local))
      (should (eq (alist-get "main.aux" states nil nil #'equal) 'ignored)))
    (should (string-match-p "1 to resolve" (overleaf-workspace-status-line default-directory)))
    (with-temp-buffer
      (setq-local overleaf-workspace-root default-directory)
      (should (equal (substring-no-properties (overleaf-workspace--mode-line)) " !1")))
    (overleaf-workspace-status default-directory)
    (with-current-buffer (format "*overleaf: %s*"
                                 (file-name-nondirectory (directory-file-name default-directory)))
      (should (= (length tabulated-list-entries) 4))
      (kill-buffer))))

(ert-deftest ow-dispatch-menu-shows-workspace-status ()
  (ow-with-workspace ow-tree '(("d-main" . "m\n") ("d-sec" . "s\n") ("x-plot" . "img"))
    (ow-pull)
    (unwind-protect
        (progn
          (overleaf-dispatch)
          (let ((menu (with-current-buffer " *transient*"
                        (buffer-substring-no-properties (point-min) (point-max)))))
            (should (string-match-p "Workspace  pulled .* (3 updated)" menu))
            (should (string-match-p "F Pull" menu))))
      (transient-quit-all))))

(ert-deftest ow-resolve-finishes-only-with-the-merge-written ()
  (ow-with-workspace ow-tree '(("d-main" . "a\nb\nc\n") ("d-sec" . "s\n") ("x-plot" . "img"))
    (ow-pull)
    (ow-set-file "main.tex" "a\nLOCAL\nc\n")
    (setq ow-remote '(("d-main" . "a\nREMOTE\nc\n") ("d-sec" . "s\n") ("x-plot" . "img")))
    (ow-pull)
    ;; Files that are not part of the project, e.g. AUCTeX's auto/ cache
    ;; created next to an opened server copy, are no conflicts.
    (ow-set-file ".overleaf/remote/auto/main.el" "(junk)\n")
    (should (equal (overleaf-workspace--conflicts default-directory) '("main.tex")))
    (should (overleaf-workspace--unresolved-p
             (concat (car ediff-combination-pattern) "\nx\n")))
    ;; The file is open: the merge goes into its buffer, which is saved.
    (let ((buffer (find-file-noselect (expand-file-name "main.tex"))))
      (unwind-protect
          (progn
            (overleaf-workspace--finish-resolve default-directory "main.tex" "a\nMERGED\nc\n")
            (should (equal (with-current-buffer buffer (buffer-string)) "a\nMERGED\nc\n"))
            (should-not (buffer-modified-p buffer))
            (should (equal (ow-file "main.tex") "a\nMERGED\nc\n"))
            (should (equal (ow-file ".overleaf/base/main.tex") "a\nREMOTE\nc\n"))
            (should-not (overleaf-workspace--conflicts default-directory)))
        (kill-buffer buffer)))
    ;; The merged local change is kept by the next pull, not reported again.
    (should (eq (cdr (assoc "main.tex" (ow-pull))) :keep))))

(defun ow-resolve-taking-server-side (local server base &optional lose-base)
  "Resolve a conflict with ediff, taking the server side everywhere.
LOSE-BASE replaces the ancestor with the server version first, as an
interrupted resolve used to.  Return (FILE CONFLICTS BASE LEFTOVERS)."
  (ow-with-workspace ow-tree `(("d-main" . ,base) ("d-sec" . "s\n") ("x-plot" . "img"))
    (ow-pull)
    (ow-set-file "main.tex" local)
    (setq ow-remote `(("d-main" . ,server) ("d-sec" . "s\n") ("x-plot" . "img")))
    (ow-pull)
    (when lose-base (ow-set-file ".overleaf/base/main.tex" server))
    (overleaf-workspace-resolve "main.tex")
    (with-current-buffer (seq-find (lambda (b) (eq (buffer-local-value 'major-mode b) 'ediff-mode))
                                   (buffer-list))
      (dotimes (n ediff-number-of-differences)
        (ediff-jump-to-difference (1+ n))
        (ediff-copy-B-to-C nil))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
        (ediff-quit nil)))
    (prog1 (list (ow-file "main.tex")
                 (overleaf-workspace--conflicts default-directory)
                 (ow-file ".overleaf/base/main.tex")
                 (seq-filter (lambda (b) (string-match-p "overleaf \\(server\\|base\\)" (buffer-name b)))
                             (buffer-list)))
      (when-let* ((buffer (find-buffer-visiting (expand-file-name "main.tex"))))
        (kill-buffer buffer)))))

(ert-deftest ow-resolve-with-ediff ()
  (should (equal (ow-resolve-taking-server-side "a\nLOCAL\nc\n" "a\nREMOTE\nc\n" "a\nb\nc\n")
                 '("a\nREMOTE\nc\n" nil "a\nREMOTE\nc\n" nil)))
  ;; Without a usable ancestor the two versions are merged directly.
  (should (equal (ow-resolve-taking-server-side "a\nLOCAL\nc\n" "a\nREMOTE\nc\n" "a\nb\nc\n" t)
                 '("a\nREMOTE\nc\n" nil "a\nREMOTE\nc\n" nil))))

(ert-deftest ow-status-buffer-menu-and-diff ()
  (ow-with-workspace ow-tree '(("d-main" . "a\nb\n") ("d-sec" . "s\n") ("x-plot" . "img"))
    (ow-pull)
    (ow-set-file "main.tex" "a\nB\n")
    (overleaf-workspace-status default-directory)
    (with-current-buffer (format "*overleaf: %s*"
                                 (file-name-nondirectory (directory-file-name default-directory)))
      (goto-char (point-min))
      (while (not (equal (tabulated-list-get-id) "main.tex")) (forward-line))
      (unwind-protect
          (progn
            (overleaf-workspace-status-dispatch)
            (let ((menu (with-current-buffer " *transient*"
                          (buffer-substring-no-properties (point-min) (point-max)))))
              (should (string-match-p "main.tex: changed locally" menu))
              (should (string-match-p "d Diff with the server version" menu))))
        (transient-quit-all))
      (overleaf-workspace-diff "main.tex")
      (should (string-match-p "^\\+B$" (with-current-buffer "*Diff*" (buffer-string))))
      (should-error (overleaf-workspace-status-upload))
      ;; The keys are listed below the files, and stay after a refresh.
      (revert-buffer)
      (let ((text (buffer-substring-no-properties (point-min) (point-max))))
        (should (string-match-p "RET visit +d diff +U upload +r resolve" text))
        (should (string-match-p "F pull +P push +g refresh +i show ignored +\\? menu +m all Overleaf commands" text)))
      ;; Every listed key runs the command it is listed for.
      (pcase-dolist (`(,key . ,command)
                     '(("RET" . overleaf-workspace-status-visit) ("d" . overleaf-workspace-diff)
                       ("U" . overleaf-workspace-status-upload) ("r" . overleaf-workspace-resolve)
                       ("F" . overleaf-workspace-status-pull) ("P" . overleaf-workspace-push) ("g" . revert-buffer)
                       ("i" . overleaf-workspace-status-toggle-ignored)
                       ("?" . overleaf-workspace-status-dispatch) ("m" . overleaf-dispatch)))
        (should (eq (keymap-lookup overleaf-workspace-status-mode-map key) command)))
      (should (equal (tabulated-list-get-id) "main.tex"))
      (kill-buffer))))

(ert-deftest ow-status-follows-gitignore ()
  (skip-unless (executable-find "git"))
  (ow-with-workspace ow-tree '(("d-main" . "m\n") ("d-sec" . "s\n") ("x-plot" . "img"))
    (ow-pull)
    (ow-set-file ".gitignore" "*.pdf\nbuild/\n")
    (ow-set-file "figs/.gitignore" "draft-*\n")
    (dolist (path '("main.pdf" "build/out.tex" "figs/draft-1.tex" "notes.tex" "main.aux"))
      (ow-set-file path "x\n"))
    (let ((states (overleaf-workspace--file-states default-directory)))
      (should (eq (alist-get "notes.tex" states nil nil #'equal) 'local))
      (dolist (path '("main.pdf" "build/out.tex" "figs/draft-1.tex" "main.aux"))
        (should (eq (alist-get path states nil nil #'equal) 'ignored))))
    ;; Ignored files are hidden until shown, and can then be uploaded.
    (overleaf-workspace-status default-directory)
    (with-current-buffer (format "*overleaf: %s*"
                                 (file-name-nondirectory (directory-file-name default-directory)))
      (should-not (assoc "main.pdf" tabulated-list-entries))
      (overleaf-workspace-status-toggle-ignored)
      (should (assoc "main.pdf" tabulated-list-entries))
      (goto-char (point-min))
      (while (not (equal (tabulated-list-get-id) "main.pdf")) (forward-line))
      (let ((uploaded nil))
        (cl-letf (((symbol-function 'overleaf-workspace-upload) (lambda (file) (setq uploaded file))))
          (overleaf-workspace-status-upload))
        (should (equal uploaded (expand-file-name "main.pdf"))))
      (kill-buffer))))

(provide 'overleaf-workspace-tests)
;;; overleaf-workspace-tests.el ends here
