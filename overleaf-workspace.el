;;; overleaf-workspace.el --- Mirror whole Overleaf projects locally  -*- lexical-binding: t; -*-

;; Copyright (C) 2020-2026 Valentin Boettcher

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A workspace is a local directory mirroring an Overleaf project.
;; `overleaf-workspace-clone' creates one.  With `overleaf-workspace-mode'
;; on, opening one of its documents connects it live, and while any of
;; them is connected the closed files are pulled in the background.
;; `overleaf-workspace-pull' does the same on demand.  Syncing is
;; conservative: only files present in the project are updated, nothing
;; is deleted, and local files reach the project only through live
;; editing or `overleaf-workspace-upload'.
;;
;; ROOT/.overleaf/project.eld holds the project and its entities, and
;; ROOT/.overleaf/base/ the last synced server version of every file,
;; used as the ancestor for three-way merges.

;;; Code:

(require 'overleaf)
(require 'plz)
(require 'websocket)

(defgroup overleaf-workspace nil
  "Mirror whole Overleaf projects locally."
  :group 'overleaf
  :prefix "overleaf-workspace-")

(defcustom overleaf-workspace-pull-interval 60
  "Seconds between background pulls of a workspace with a live document."
  :type 'number)

;;;; Metadata

(defun overleaf-workspace-root (&optional file)
  "Return the workspace directory containing FILE, or nil.
FILE defaults to `default-directory'."
  (when-let* ((dir (locate-dominating-file (or file default-directory)
                                           ".overleaf/project.eld")))
    (file-name-as-directory (expand-file-name dir))))

(defun overleaf-workspace--meta-file (root)
  (expand-file-name ".overleaf/project.eld" root))

(defun overleaf-workspace--base-file (root path)
  "The last synced server version of PATH in ROOT."
  (expand-file-name path (expand-file-name ".overleaf/base" root)))

(defun overleaf-workspace--remote-file (root path)
  "Where a server version of PATH conflicting with the local file waits."
  (expand-file-name path (expand-file-name ".overleaf/remote" root)))

(defun overleaf-workspace--read (root)
  "Return the metadata plist of the workspace ROOT.
It has :url, :project-id and :entities, an alist of
\(PATH :type TYPE :id ID [:hash HASH])."
  (with-temp-buffer
    (insert-file-contents (overleaf-workspace--meta-file root))
    (read (current-buffer))))

(defun overleaf-workspace--write (root meta)
  "Store the metadata plist META of the workspace ROOT."
  (make-directory (expand-file-name ".overleaf" root) t)
  (with-temp-file (overleaf-workspace--meta-file root)
    (let ((print-length nil) (print-level nil))
      (insert ";; overleaf.el workspace  -*- mode: lisp-data -*-\n")
      (pp meta (current-buffer)))))

;;;; Files

(defun overleaf-workspace--read-file (file binary)
  "Return the contents of FILE, raw bytes if BINARY, or nil if missing."
  (when (file-regular-p file)
    (with-temp-buffer
      (if binary
          (progn (set-buffer-multibyte nil)
                 (insert-file-contents-literally file))
        (let ((coding-system-for-read 'utf-8-unix))
          (insert-file-contents file)))
      (buffer-string))))

(defun overleaf-workspace--write-file (file content binary)
  "Write CONTENT to FILE, as raw bytes if BINARY."
  (make-directory (file-name-directory file) t)
  (let ((coding-system-for-write (if binary 'no-conversion 'utf-8-unix)))
    (write-region content nil file nil 'silent)))

(defun overleaf-workspace--hash (bytes)
  "The git blob hash of BYTES, as Overleaf reports for files."
  (secure-hash 'sha1 (concat (format "blob %d\0" (length bytes)) bytes)))

;;;; Project tree

(defun overleaf-workspace--entities (folder &optional prefix)
  "Return (PATH :type TYPE :id ID [:hash HASH]) for all of FOLDER.
Folder paths end in a slash; the root folder's is \"\"."
  (let ((prefix (or prefix "")))
    (append
     (list (list prefix :type 'folder :id (plist-get folder :_id)))
     (mapcar (lambda (doc)
               (list (concat prefix (plist-get doc :name)) :type 'doc :id (plist-get doc :_id)))
             (plist-get folder :docs))
     (mapcar (lambda (file)
               (list (concat prefix (plist-get file :name)) :type 'file
                     :id (plist-get file :_id) :hash (plist-get file :hash)))
             (plist-get folder :fileRefs))
     (cl-mapcan (lambda (sub)
                  (overleaf-workspace--entities sub (concat prefix (plist-get sub :name) "/")))
                (plist-get folder :folders)))))

(defun overleaf-workspace--fetch-tree (url project-id callback &optional errback)
  "Fetch the folder tree of PROJECT-ID on URL and call CALLBACK with it.
The tree is the project's root folder as sent in joinProjectResponse.
ERRBACK is called with a description if that fails."
  (let* ((overleaf-url url)
         (cookies (overleaf--get-cookies))
         (base (overleaf--url))
         (errback (or errback (lambda (why) (message "Overleaf: %s" why))))
         (done nil)
         (fail (lambda (why)
                 (unless done
                   (setq done t)
                   (funcall errback why))))
         (headers `(("Cookie" . ,cookies) ("Origin" . ,base))))
    (plz 'get (format "%s/socket.io/1/?projectId=%s&esh=1&ssp=1" base project-id)
      :as 'string :headers headers :connect-timeout 10 :timeout 20
      :then
      (lambda (handshake)
        (let ((ws-id (car (string-split handshake ":"))) (ws nil))
          (setq ws
                (websocket-open
                 (replace-regexp-in-string
                  "\\`http" "ws"
                  (format "%s/socket.io/1/websocket/%s?projectId=%s&esh=1&ssp=1"
                          base ws-id project-id))
                 :custom-header-alist headers
                 :on-message
                 (lambda (socket frame)
                   (let ((text (websocket-frame-text frame)))
                     (when (string-match "\\`5:::\\({.*\\)\\'" text)
                       (let* ((message (json-parse-string (match-string 1 text)
                                                          :object-type 'plist
                                                          :array-type 'list))
                              (name (plist-get message :name))
                              (args (car (plist-get message :args))))
                         (cond
                          ((equal name "joinProjectResponse")
                           (unless done
                             (setq done t)
                             (websocket-close socket)
                             (funcall callback
                                      (car (plist-get (plist-get args :project) :rootFolder)))))
                          ((equal name "connectionRejected")
                           (websocket-close socket)
                           (funcall fail (format "connection rejected: %S" args))))))))
                 :on-close (lambda (_) (funcall fail "connection closed"))))
          (run-with-timer 30 nil (lambda ()
                                   (when (and (not done) (websocket-openp ws))
                                     (websocket-close ws))
                                   (funcall fail "timed out")))))
      :else (lambda (err) (funcall fail (format "handshake failed: %S" (plz-error-message err)))))))

(defun overleaf-workspace--fetch-tree-sync (url project-id)
  "Return the root folder of PROJECT-ID on URL, waiting for it."
  (let ((result nil) (failure nil))
    (overleaf-workspace--fetch-tree url project-id
                                    (lambda (tree) (setq result tree))
                                    (lambda (why) (setq failure why)))
    (while (not (or result failure))
      (accept-process-output nil 0.1))
    (or result (user-error "Overleaf: could not read the project: %s" failure))))

;;;; Deciding what to do with a closed file

(defun overleaf-workspace--decide (local base remote)
  "Return how to sync a closed document with texts LOCAL, BASE and REMOTE.
BASE is the last synced server text; LOCAL and BASE are nil if missing.
The result is :write (take REMOTE), :synced (already equal), :keep
\(only the local file changed), (:merged TEXT) or :conflict."
  (cond ((null local) :write)
        ((equal local remote) :synced)
        ((null base) :conflict)
        ((equal local base) :write)
        ((equal remote base) :keep)
        ((when-let* ((merged (overleaf--merge3 local base remote)))
           (list :merged merged)))
        (t :conflict)))

(defun overleaf-workspace--decide-file (local-hash base-hash remote-hash)
  "Like `overleaf-workspace--decide' for a binary file, by hashes.
Binary files are never merged."
  (cond ((null local-hash) :write)
        ((equal local-hash remote-hash) :synced)
        ((equal local-hash base-hash) :write)
        ((equal remote-hash base-hash) :keep)
        (t :conflict)))

;;;; Pulling

(defvar overleaf-workspace--pulling nil
  "Workspace roots with a pull in progress.")

(defun overleaf-workspace--live-buffer (root path)
  "Return the buffer editing PATH of ROOT live, if any."
  (seq-find (lambda (buffer)
              (with-current-buffer buffer
                (and (equal overleaf-workspace-root root)
                     buffer-file-name
                     (equal (file-relative-name buffer-file-name root) path)
                     (overleaf--connected-p))))
            (buffer-list)))

(defun overleaf-workspace--each (items fn done)
  "Call FN on each of ITEMS in turn, then DONE.
FN takes an item and a function to call when it is finished."
  (if (null items)
      (funcall done)
    (funcall fn (car items)
             (lambda () (overleaf-workspace--each (cdr items) fn done)))))

(defun overleaf-workspace--download (meta entity then fail)
  "Download ENTITY of the project in META and call THEN with its content.
Documents arrive as text, files as raw bytes."
  (let* ((overleaf-url (plist-get meta :url))
         (doc (eq (plist-get (cdr entity) :type) 'doc))
         (url (format (if doc "%s/Project/%s/doc/%s/download" "%s/Project/%s/file/%s")
                      (overleaf--url) (plist-get meta :project-id) (plist-get (cdr entity) :id))))
    (plz 'get url :as 'binary :connect-timeout 10 :timeout 120
      :headers `(("Cookie" . ,(overleaf--get-cookies)))
      :then (lambda (bytes)
              (funcall then (if doc (decode-coding-string bytes 'utf-8-unix) bytes)))
      :else (lambda (err) (funcall fail (plz-error-message err))))))

(defun overleaf-workspace--sync-entity (root meta entity old report done)
  "Bring the closed file of ENTITY in ROOT up to date, then call DONE.
OLD is the entity as last synced, or nil.  REPORT is called with the
path and what happened."
  (let* ((path (car entity))
         (props (cdr entity))
         (binary (eq (plist-get props :type) 'file))
         (file (expand-file-name path root))
         (visiting (find-buffer-visiting file))
         (finish (lambda (what &optional content)
                   (pcase what
                     ((or :write `(:merged ,_))
                      (overleaf-workspace--write-file
                       file (if (consp what) (cadr what) content) binary)
                      (when (and visiting (not (buffer-modified-p visiting)))
                        (with-current-buffer visiting (revert-buffer t t t)))))
                   (pcase what
                     ((or :write :synced `(:merged ,_))
                      (if binary
                          (plist-put props :hash (or (plist-get props :hash)
                                                     (overleaf-workspace--hash content)))
                        (overleaf-workspace--write-file
                         (overleaf-workspace--base-file root path) content nil)))
                     (:conflict
                      (overleaf-workspace--write-file
                       (overleaf-workspace--remote-file root path) content binary))
                     (_ (when binary (plist-put props :hash (plist-get (cdr old) :hash)))))
                   (funcall report path what)
                   (funcall done))))
    (cond
     ((overleaf-workspace--live-buffer root path)
      (funcall report path :live)
      (funcall done))
     ((and visiting (buffer-modified-p visiting))
      (funcall report path :unsaved)
      (funcall done))
     (binary
      (let* ((local (overleaf-workspace--read-file file t))
             (local-hash (and local (overleaf-workspace--hash local)))
             (remote-hash (plist-get props :hash))
             (base-hash (plist-get (cdr old) :hash)))
        (if (and remote-hash (member (overleaf-workspace--decide-file local-hash base-hash remote-hash)
                                     '(:synced :keep)))
            (funcall finish (overleaf-workspace--decide-file local-hash base-hash remote-hash))
          (overleaf-workspace--download
           meta entity
           (lambda (remote)
             (funcall finish (overleaf-workspace--decide-file
                              local-hash base-hash (or remote-hash (overleaf-workspace--hash remote)))
                      remote))
           (lambda (why) (funcall report path (list :failed why)) (funcall done))))))
     (t
      (overleaf-workspace--download
       meta entity
       (lambda (remote)
         (funcall finish
                  (overleaf-workspace--decide
                   (overleaf-workspace--read-file file nil)
                   (overleaf-workspace--read-file (overleaf-workspace--base-file root path) nil)
                   remote)
                  remote))
       (lambda (why) (funcall report path (list :failed why)) (funcall done)))))))

(defun overleaf-workspace--summary (results)
  "Describe the pull RESULTS, an alist of (PATH . WHAT)."
  (let ((count (lambda (pred) (seq-count (lambda (r) (funcall pred (cdr r))) results))))
    (string-join
     (delq nil
           (list (format "%d updated" (funcall count (lambda (w) (memq w '(:write)))))
                 (let ((n (funcall count (lambda (w) (eq (car-safe w) :merged)))))
                   (and (> n 0) (format "%d merged" n)))
                 (let ((n (funcall count (lambda (w) (eq w :keep)))))
                   (and (> n 0) (format "%d with local changes" n)))
                 (let ((n (funcall count (lambda (w) (eq w :conflict)))))
                   (and (> n 0) (format "%d in conflict (M-x overleaf-workspace-resolve)" n)))
                 (let ((n (funcall count (lambda (w) (eq w :unsaved)))))
                   (and (> n 0) (format "%d skipped with unsaved changes" n)))
                 (let ((n (funcall count (lambda (w) (eq (car-safe w) :failed)))))
                   (and (> n 0) (format "%d failed" n)))
                 (let ((n (funcall count (lambda (w) (eq w :gone)))))
                   (and (> n 0) (format "%d no longer in the project (kept locally)" n)))))
     ", ")))

(defun overleaf-workspace-pull (&optional root callback)
  "Bring the closed files of the workspace ROOT up to date with Overleaf.
Files edited live are left alone.  Files changed only locally are kept,
changes on both sides are merged, and overlapping ones are left for
`overleaf-workspace-resolve'.  Nothing is deleted or uploaded.  CALLBACK
is called with the results, an alist of (PATH . WHAT)."
  (interactive)
  (let ((root (or root (overleaf-workspace-root)
                  (user-error "Not in an Overleaf workspace"))))
    (if (member root overleaf-workspace--pulling)
        (when (called-interactively-p 'any)
          (message "Overleaf: a pull of %s is already running" root))
      (push root overleaf-workspace--pulling)
      (let* ((meta (overleaf-workspace--read root))
             (results nil)
             (report (lambda (path what) (push (cons path what) results)))
             (finished (lambda (entities)
                         (setq overleaf-workspace--pulling (delete root overleaf-workspace--pulling))
                         (dolist (old (plist-get meta :entities))
                           (unless (or (assoc (car old) entities)
                                       (eq (plist-get (cdr old) :type) 'folder))
                             (funcall report (car old) :gone)))
                         (overleaf-workspace--write root (plist-put meta :entities entities))
                         (when (or callback (called-interactively-p 'any)
                                   (seq-some (lambda (r) (not (memq (cdr r) '(:synced :live :keep))))
                                             results))
                           (message "Overleaf: pulled %s: %s"
                                    (abbreviate-file-name root) (overleaf-workspace--summary results)))
                         (when callback (funcall callback results)))))
        (overleaf-workspace--fetch-tree
         (plist-get meta :url) (plist-get meta :project-id)
         (lambda (tree)
           (let ((entities (overleaf-workspace--entities tree)))
             (overleaf-workspace--each
              entities
              (lambda (entity next)
                (if (eq (plist-get (cdr entity) :type) 'folder)
                    (progn (make-directory (expand-file-name (car entity) root) t)
                           (funcall next))
                  (overleaf-workspace--sync-entity
                   root meta entity (assoc (car entity) (plist-get meta :entities))
                   report next)))
              (lambda () (funcall finished entities)))))
         (lambda (why)
           (setq overleaf-workspace--pulling (delete root overleaf-workspace--pulling))
           (message "Overleaf: could not pull %s: %s" (abbreviate-file-name root) why)))))))

;;;###autoload
(defun overleaf-workspace-clone (url project-id directory)
  "Mirror the Overleaf project PROJECT-ID on URL into DIRECTORY."
  (interactive
   (let* ((url (read-string "Overleaf URL: " (overleaf--url)))
          (project (let ((overleaf-url url)) (overleaf--read-project))))
     (list url project (read-directory-name "Clone into directory: "))))
  (let ((root (file-name-as-directory (expand-file-name directory))))
    (when (overleaf-workspace-root root)
      (user-error "%s is already inside an Overleaf workspace" root))
    (make-directory root t)
    (overleaf-workspace--write root (list :url url :project-id project-id :entities nil))
    (overleaf-workspace-pull root (lambda (_) (message "Overleaf: cloned into %s" root)))))

;;;; Resolving conflicts

(defun overleaf-workspace--conflicts (root)
  "Return the paths in ROOT with a conflicting server version waiting."
  (let ((dir (expand-file-name ".overleaf/remote" root)))
    (when (file-directory-p dir)
      (mapcar (lambda (file) (file-relative-name file dir))
              (directory-files-recursively dir "")))))

(defun overleaf-workspace--resolved (root path)
  "Take the waiting server version of PATH in ROOT as the new base."
  (let* ((remote (overleaf-workspace--remote-file root path))
         (meta (overleaf-workspace--read root))
         (entity (assoc path (plist-get meta :entities))))
    (if (eq (plist-get (cdr entity) :type) 'file)
        (progn
          (plist-put (cdr entity) :hash
                     (overleaf-workspace--hash (overleaf-workspace--read-file remote t)))
          (overleaf-workspace--write root meta)
          (delete-file remote))
      (make-directory (file-name-directory (overleaf-workspace--base-file root path)) t)
      (rename-file remote (overleaf-workspace--base-file root path) t))))

;;;###autoload
(defun overleaf-workspace-resolve ()
  "Merge the next file whose local and server changes overlapped.
Documents are merged with ediff against the last synced version; for
binary files, choose which version to keep."
  (interactive)
  (let* ((root (or (overleaf-workspace-root) (user-error "Not in an Overleaf workspace")))
         (path (or (car (overleaf-workspace--conflicts root))
                   (user-error "No conflicts in %s" root)))
         (file (expand-file-name path root))
         (remote (overleaf-workspace--remote-file root path))
         (base (overleaf-workspace--base-file root path)))
    (if (eq (plist-get (cdr (assoc path (plist-get (overleaf-workspace--read root) :entities))) :type)
            'file)
        (progn
          (unless (y-or-n-p (format "Keep your local version of %s? " path))
            (copy-file remote file t))
          (overleaf-workspace--resolved root path)
          (message "Overleaf: resolved %s" path))
      (ediff-merge-files-with-ancestor
       file remote base
       (list (lambda ()
               (add-hook 'ediff-quit-merge-hook
                         (lambda ()
                           (when (file-exists-p remote)
                             (overleaf-workspace--resolved root path)
                             (message "Overleaf: resolved %s" path)))
                         nil t)))
       file))))

;;;; Uploading

(defun overleaf-workspace--csrf-token (url)
  "Return a CSRF token for requests that change projects on URL."
  (let* ((overleaf-url url)
         (page (plz 'get (format "%s/project" (overleaf--url))
                 :headers `(("Cookie" . ,(overleaf--get-cookies))))))
    (if (string-match "name=\"ol-csrfToken\"[^>]*content=\"\\([^\"]*\\)\"" page)
        (match-string 1 page)
      (user-error "Overleaf: no CSRF token on the project page"))))

(defun overleaf-workspace--ensure-folder (meta tree path csrf)
  "Return the id of the folder PATH (ending in a slash), creating it."
  (let ((entities (overleaf-workspace--entities tree))
        (overleaf-url (plist-get meta :url)))
    (or (plist-get (cdr (assoc path entities)) :id)
        (let* ((parent-path (file-name-directory (directory-file-name path)))
               (parent (overleaf-workspace--ensure-folder meta tree (or parent-path "") csrf))
               (folder (json-parse-string
                        (plz 'post (format "%s/project/%s/folder" (overleaf--url)
                                           (plist-get meta :project-id))
                          :headers `(("Cookie" . ,(overleaf--get-cookies))
                                     ("X-Csrf-Token" . ,csrf)
                                     ("Origin" . ,(overleaf--url))
                                     ("Content-Type" . "application/json"))
                          :body (json-encode
                                 `(:name ,(file-name-nondirectory (directory-file-name path))
                                   :parent_folder_id ,parent)))
                        :object-type 'plist)))
          ;; Later lookups of this folder find it in the tree.
          (let ((holder (if (string-empty-p (or parent-path "")) tree
                          (overleaf-workspace--find-folder tree parent))))
            (plist-put holder :folders (cons folder (plist-get holder :folders))))
          (plist-get folder :_id)))))

(defun overleaf-workspace--find-folder (folder id)
  "Return the folder with ID inside FOLDER."
  (if (equal (plist-get folder :_id) id)
      folder
    (seq-some (lambda (sub) (overleaf-workspace--find-folder sub id))
              (plist-get folder :folders))))

;;;###autoload
(defun overleaf-workspace-upload (file)
  "Add the local FILE of a workspace to its Overleaf project.
Text files become documents edited live from then on; others become
binary files.  Missing folders are created."
  (interactive (list (read-file-name "Upload to Overleaf: " nil buffer-file-name t)))
  (let* ((file (expand-file-name file))
         (root (or (overleaf-workspace-root file) (user-error "%s is not in an Overleaf workspace" file)))
         (path (file-relative-name file root))
         (meta (overleaf-workspace--read root))
         (overleaf-url (plist-get meta :url)))
    (when (string-prefix-p ".overleaf/" path)
      (user-error "Not uploading workspace metadata"))
    (when (assoc path (plist-get meta :entities))
      (user-error "%s is already part of the project" path))
    (let* ((tree (overleaf-workspace--fetch-tree-sync overleaf-url (plist-get meta :project-id)))
           (_ (when (assoc path (overleaf-workspace--entities tree))
                (user-error "%s is already part of the project; pull first" path)))
           (csrf (overleaf-workspace--csrf-token overleaf-url))
           (folder (overleaf-workspace--ensure-folder meta tree (or (file-name-directory path) "") csrf))
           (response
            (with-temp-buffer
              (unless (eql 0 (call-process
                              "curl" nil t nil "-sS" "--fail-with-body"
                              "-H" (concat "Cookie: " (overleaf--get-cookies))
                              "-H" (concat "X-Csrf-Token: " csrf)
                              "-H" (concat "Origin: " (overleaf--url))
                              "-F" (format "qqfile=@\"%s\"" file)
                              "--form-string" (concat "name=" (file-name-nondirectory file))
                              (format "%s/Project/%s/upload?folder_id=%s"
                                      (overleaf--url) (plist-get meta :project-id) folder)))
                (user-error "Overleaf: upload failed: %s" (buffer-string)))
              (json-parse-string (buffer-string) :object-type 'plist)))
           (type (intern (plist-get response :entity_type)))
           (content (overleaf-workspace--read-file file (eq type 'file))))
      (plist-put meta :entities
                 (append (plist-get meta :entities)
                         (list (append (list path :type type :id (plist-get response :entity_id))
                                       (and (eq type 'file)
                                            (list :hash (overleaf-workspace--hash content)))))))
      (unless (eq type 'file)
        (overleaf-workspace--write-file (overleaf-workspace--base-file root path) content nil))
      (overleaf-workspace--write root meta)
      (when-let* ((buffer (find-buffer-visiting file)))
        (with-current-buffer buffer (overleaf-workspace--connect-buffer)))
      (message "Overleaf: uploaded %s as a %s" path type))))

;;;; Live editing

(defun overleaf-workspace--connect-buffer ()
  "Connect the visited file if it is a document of a workspace."
  (when-let* ((file buffer-file-name)
              (root (overleaf-workspace-root file))
              (meta (ignore-errors (overleaf-workspace--read root)))
              (entity (assoc (file-relative-name file root) (plist-get meta :entities)))
              ((eq (plist-get (cdr entity) :type) 'doc)))
    (setq-local overleaf-workspace-root root
                overleaf-url (plist-get meta :url)
                overleaf-project-id (plist-get meta :project-id)
                overleaf-document-id (plist-get (cdr entity) :id))
    (overleaf-connect)))

(defvar overleaf-workspace--timer nil
  "Timer for background pulls.")

(defun overleaf-workspace--pull-live ()
  "Pull every workspace that has a live document."
  (dolist (root (delete-dups
                 (delq nil (mapcar (lambda (buffer)
                                     (with-current-buffer buffer
                                       (and overleaf-workspace-root (overleaf--connected-p)
                                            overleaf-workspace-root)))
                                   (buffer-list)))))
    (overleaf-workspace-pull root)))

;;;###autoload
(define-minor-mode overleaf-workspace-mode
  "Edit Overleaf workspaces live.
Opening a document of a workspace connects it to Overleaf, and the
closed files of workspaces with a live document are pulled every
`overleaf-workspace-pull-interval' seconds."
  :global t
  :group 'overleaf-workspace
  (when (timerp overleaf-workspace--timer)
    (cancel-timer overleaf-workspace--timer))
  (setq overleaf-workspace--timer nil)
  (if overleaf-workspace-mode
      (progn
        (add-hook 'find-file-hook #'overleaf-workspace--connect-buffer)
        (setq overleaf-workspace--timer
              (run-with-timer overleaf-workspace-pull-interval overleaf-workspace-pull-interval
                              #'overleaf-workspace--pull-live)))
    (remove-hook 'find-file-hook #'overleaf-workspace--connect-buffer)))


(provide 'overleaf-workspace)
;;; overleaf-workspace.el ends here
