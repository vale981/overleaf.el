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
      (should-not (assoc "main.aux" states)))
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

(provide 'overleaf-workspace-tests)
;;; overleaf-workspace-tests.el ends here
