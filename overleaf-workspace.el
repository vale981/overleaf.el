;;; overleaf-workspace.el --- Mirror whole Overleaf projects locally  -*- lexical-binding: t; -*-

;; Copyright (C) 2020-2026 Valentin Boettcher

;; SPDX-License-Identifier: GPL-3.0-or-later
;; This file is not part of GNU Emacs.

;;; License:

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or (at
;; your option) any later version.
;;
;; This program is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see https://www.gnu.org/licenses/.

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

(require 'cl-lib)
(require 'overleaf)
(require 'plz)
(require 'websocket)
(require 'ediff)

(defgroup overleaf-workspace nil
  "Mirror whole Overleaf projects locally."
  :group 'overleaf
  :prefix "overleaf-workspace-")

(defcustom overleaf-workspace-pull-interval 60
  "Seconds between background pulls of a workspace with a live document."
  :type 'number)

(defcustom overleaf-workspace-ignored-files
  '("\\`\\." "/\\." "~\\'" "\\`#.*#\\'"
    "\\.\\(aux\\|log\\|out\\|toc\\|lof\\|lot\\|fls\\|fdb_latexmk\\|synctex\\.gz\\|bbl\\|blg\\|bcf\\|run\\.xml\\|nav\\|snm\\|vrb\\|elc\\)\\'")
  "Regexps for workspace files never offered for upload.
They are matched against paths relative to the workspace root."
  :type '(repeat regexp))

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
  "Return the contents of FILE, raw bytes if BINARY, or nil if missing.
File name handlers are bypassed for local files: some, like openwith's,
open a file in another program instead of reading it."
  (when (file-regular-p file)
    (with-temp-buffer
      (let ((file-name-handler-alist (and (file-remote-p file) file-name-handler-alist)))
        (if binary
            (progn (set-buffer-multibyte nil)
                   (insert-file-contents-literally file))
          (let ((coding-system-for-read 'utf-8-unix))
            (insert-file-contents file))))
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

(cl-defstruct (overleaf-workspace--session (:copier nil))
  "A websocket joined to an Overleaf project."
  socket
  (handler nil :documentation "Called with each later Socket.IO message.")
  (closed nil :documentation "Called once the socket closes."))

(defun overleaf-workspace--open (url project-id on-joined errback)
  "Join PROJECT-ID on URL over a new websocket.
Call ON-JOINED with an `overleaf-workspace--session' and the project's
root folder as sent in joinProjectResponse, or ERRBACK with a
description if that fails.  ON-JOINED closes the session's socket."
  (let* ((overleaf-url url)
         (cookies (overleaf--get-cookies))
         (base (overleaf--url))
         (session (make-overleaf-workspace--session))
         (joined nil)
         (failed nil)
         (fail (lambda (why)
                 (unless (or joined failed)
                   (setq failed t)
                   (funcall errback why))))
         (headers `(("Cookie" . ,cookies) ("Origin" . ,base))))
    ;; As `overleaf--start-connection' does: on overleaf.com the handshake
    ;; and the websocket must carry the load balancer cookie.
    (plz 'get (format "%s/socket.io/socket.io.js" base)
         :as 'response :headers headers :connect-timeout 10 :timeout 20
         :then
         (lambda (response)
           (setq headers `(("Cookie" . ,(overleaf--add-load-balancer-cookie cookies response))
                           ("Origin" . ,base)))
           (plz 'get (format "%s/socket.io/1/?projectId=%s&esh=1&ssp=1" base project-id)
                :as 'string :headers headers :connect-timeout 10 :timeout 20
                :then
                (lambda (handshake)
                  (let ((ws-id (car (string-split handshake ":"))))
                    (setf (overleaf-workspace--session-socket session)
                          (websocket-open
                           (replace-regexp-in-string
                            "\\`http" "ws"
                            (format "%s/socket.io/1/websocket/%s?projectId=%s&esh=1&ssp=1"
                                    base ws-id project-id))
                           :custom-header-alist headers
                           :on-message
                           (lambda (socket frame)
                             (overleaf-workspace--session-message
                              session socket (websocket-frame-text frame)
                              (lambda (tree)
                                (unless (or joined failed)
                                  (setq joined t)
                                  (funcall on-joined session tree)))
                              fail))
                           :on-close
                           (lambda (_)
                             (if-let* ((closed (and joined (overleaf-workspace--session-closed session))))
                                 (progn (setf (overleaf-workspace--session-closed session) nil)
                                        (funcall closed))
                               (funcall fail "connection closed")))))
                    (run-with-timer 30 nil
                                    (lambda ()
                                      (unless (or joined failed)
                                        (funcall fail "timed out")
                                        (websocket-close (overleaf-workspace--session-socket session)))))))
                :else (lambda (err) (funcall fail (overleaf-workspace--http-failure "handshake" err)))))
         :else (lambda (err) (funcall fail (overleaf-workspace--http-failure "socket.io.js" err))))))

(defun overleaf-workspace--session-message (session socket text on-joined fail)
  "Handle the Socket.IO message TEXT received by SESSION on SOCKET.
The project's root folder goes to ON-JOINED, a rejection to FAIL, and
any other message to the session's handler."
  (cond
   ((equal text "2::") (websocket-send-text socket "2::"))
   ((string-match "\\`5:::\\({.*\\)\\'" text)
    (let* ((message (json-parse-string (match-string 1 text) :object-type 'plist :array-type 'list))
           (name (plist-get message :name))
           (args (car (plist-get message :args))))
      (cond
       ((equal name "joinProjectResponse")
        (funcall on-joined (car (plist-get (plist-get args :project) :rootFolder))))
       ((equal name "connectionRejected")
        (funcall fail (format "connection rejected: %S" args))
        (websocket-close socket))
       ((overleaf-workspace--session-handler session)
        (funcall (overleaf-workspace--session-handler session) text)))))
   ((overleaf-workspace--session-handler session)
    (funcall (overleaf-workspace--session-handler session) text))))

(defun overleaf-workspace--fetch-tree (url project-id callback &optional errback)
  "Fetch the folder tree of PROJECT-ID on URL and call CALLBACK with it.
The tree is the project's root folder as sent in joinProjectResponse.
ERRBACK is called with a description if that fails."
  (overleaf-workspace--open
   url project-id
   (lambda (session tree)
     (websocket-close (overleaf-workspace--session-socket session))
     (funcall callback tree))
   (or errback (lambda (why) (message "Overleaf: %s" why)))))

(defun overleaf-workspace--http-failure (what err)
  "Describe the failed request WHAT with the plz error ERR."
  (if-let* ((response (plz-error-response err)))
      (format "%s failed: HTTP %s" what (plz-response-status response))
    (format "%s failed: %s" what (or (plz-error-message err) (plz-error-curl-error err)))))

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
      :else (lambda (err)
              (funcall fail (overleaf-workspace--http-failure (file-name-nondirectory url) err))))))

(defun overleaf-workspace--sync-entity (root meta entity old report done)
  "Bring the closed file of ENTITY in ROOT up to date, then call DONE.
OLD is the entity as last synced, or nil.  REPORT is called with the
path and what happened.  An error fails only this file."
  (let* ((path (car entity))
         (props (cdr entity))
         (binary (eq (plist-get props :type) 'file))
         (file (expand-file-name path root))
         (visiting (find-buffer-visiting file))
         (fail (lambda (why)
                 (funcall report path (list :failed why))
                 (funcall done)))
         ;; DECIDE returns what to do; DONE runs outside the error
         ;; handler so that later files' errors are not caught here.
         (finish (lambda (decide &optional content)
                   (funcall report path
                            (condition-case err
                                (let ((what (funcall decide)))
                                  (overleaf-workspace--apply-decision
                                   root path props old visiting binary what content)
                                  what)
                              (error (list :failed (error-message-string err)))))
                   (funcall done)))
         (download (lambda (decide)
                     (overleaf-workspace--download
                      meta entity
                      (lambda (remote) (funcall finish (lambda () (funcall decide remote)) remote))
                      fail))))
    (cond
     ((overleaf-workspace--live-buffer root path)
      (funcall report path :live)
      (funcall done))
     ((and visiting (buffer-modified-p visiting))
      (funcall report path :unsaved)
      (funcall done))
     (binary
      (pcase (condition-case err
                 (list :ok (when-let* ((local (overleaf-workspace--read-file file t)))
                             (overleaf-workspace--hash local)))
               (error (list :error (error-message-string err))))
        (`(:error ,why) (funcall fail why))
        (`(:ok ,local-hash)
         (let* ((remote-hash (plist-get props :hash))
                (base-hash (plist-get (cdr old) :hash))
                (decided (and remote-hash
                              (overleaf-workspace--decide-file local-hash base-hash remote-hash))))
           (if (memq decided '(:synced :keep))
               (funcall finish (lambda () decided))
             (funcall download
                      (lambda (remote)
                        (overleaf-workspace--decide-file
                         local-hash base-hash (or remote-hash (overleaf-workspace--hash remote))))))))))
     (t
      (funcall download
               (lambda (remote)
                 (overleaf-workspace--decide
                  (overleaf-workspace--read-file file nil)
                  (overleaf-workspace--read-file (overleaf-workspace--base-file root path) nil)
                  remote)))))))

(defun overleaf-workspace--apply-decision (root path props old visiting binary what content)
  "Carry out WHAT, the sync decision for PATH in ROOT with server CONTENT.
PROPS are the entity's current properties, OLD the entity as last
synced, and VISITING a buffer visiting the file, if any."
  (let ((file (expand-file-name path root)))
    (pcase what
      ((or :write `(:merged ,_))
       (overleaf-workspace--write-file file (if (consp what) (cadr what) content) binary)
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
      (_ (when binary (plist-put props :hash (plist-get (cdr old) :hash)))))))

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
      (overleaf-workspace--refresh root)
      (let* ((meta (overleaf-workspace--read root))
             (results nil)
             (report (lambda (path what) (push (cons path what) results)))
             (finished (lambda (entities)
                         (setq overleaf-workspace--pulling (delete root overleaf-workspace--pulling))
                         (dolist (old (plist-get meta :entities))
                           (unless (or (assoc (car old) entities)
                                       (eq (plist-get (cdr old) :type) 'folder))
                             (funcall report (car old) :gone)))
                         (setq meta (plist-put meta :entities entities))
                         (setq meta (plist-put meta :last-pull (format-time-string "%F %T")))
                         (setq meta (plist-put meta :last-result (overleaf-workspace--summary results)))
                         (overleaf-workspace--write root meta)
                         (overleaf-workspace--refresh root)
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
                    (progn (condition-case err
                               (make-directory (expand-file-name (car entity) root) t)
                             (error (funcall report (car entity)
                                             (list :failed (error-message-string err)))))
                           (funcall next))
                  (overleaf-workspace--sync-entity
                   root meta entity (assoc (car entity) (plist-get meta :entities))
                   report next)))
              (lambda () (funcall finished entities)))))
         (lambda (why)
           (setq overleaf-workspace--pulling (delete root overleaf-workspace--pulling))
           (overleaf-workspace--refresh root)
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
  "Return the paths in ROOT with a conflicting server version waiting.
Only files of the project count, not whatever else appeared there."
  (let ((dir (expand-file-name ".overleaf/remote" root))
        (entities (plist-get (ignore-errors (overleaf-workspace--read root)) :entities)))
    (when (file-directory-p dir)
      (seq-filter (lambda (path) (assoc path entities))
                  (mapcar (lambda (file) (file-relative-name file dir))
                          (directory-files-recursively dir ""))))))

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

(defun overleaf-workspace--unresolved-p (text)
  "Return non-nil if the merge result TEXT still has ediff's conflict markers."
  (seq-some (lambda (marker) (and (stringp marker) (string-search marker text)))
            ediff-combination-pattern))

(defun overleaf-workspace--finish-resolve (root path merged)
  "Make MERGED the local text of PATH in ROOT and mark PATH resolved.
A buffer visiting the file receives it as edits, which a live
connection sends on, and is saved."
  (let* ((file (expand-file-name path root))
         (buffer (find-buffer-visiting file)))
    (if (not buffer)
        (overleaf-workspace--write-file file merged nil)
      (with-temp-buffer
        (insert merged)
        (overleaf--sync-surgically (current-buffer) buffer))
      (with-current-buffer buffer (save-buffer)))
    (overleaf-workspace--resolved root path)
    (overleaf-workspace--refresh root)))

(defun overleaf-workspace--text-buffer (name text)
  "Return a new read-only buffer NAME holding TEXT, visiting no file."
  (let ((buffer (generate-new-buffer name)))
    (with-current-buffer buffer
      (insert text)
      (set-buffer-modified-p nil)
      (setq buffer-read-only t))
    buffer))

;;;###autoload
(defun overleaf-workspace-resolve (&optional path)
  "Merge PATH, or the next file whose local and server changes overlapped.
Documents are merged with ediff, against the last synced version when
it is known; quitting with no differences left unresolved makes the
merge the local version.  For binary files, choose which version to keep."
  (interactive (list (overleaf-workspace--path-at-point)))
  (let* ((root (or (overleaf-workspace-root) (user-error "Not in an Overleaf workspace")))
         (path (or (and path (member path (overleaf-workspace--conflicts root)) path)
                   (car (overleaf-workspace--conflicts root))
                   (user-error "No conflicts in %s" root)))
         (file (expand-file-name path root))
         (remote (overleaf-workspace--remote-file root path)))
    (if (eq (plist-get (cdr (assoc path (plist-get (overleaf-workspace--read root) :entities))) :type)
            'file)
        (progn
          (unless (y-or-n-p (format "Keep your local version of %s? " path))
            (copy-file remote file t))
          (overleaf-workspace--resolved root path)
          (overleaf-workspace--refresh root)
          (message "Overleaf: resolved %s" path))
      ;; The server and base versions are shown from buffers visiting no
      ;; file: saving them must not touch the workspace's state.
      (let* ((local (or (find-buffer-visiting file) (find-file-noselect file)))
             (remote-text (overleaf-workspace--read-file remote nil))
             (base-text (overleaf-workspace--read-file
                         (overleaf-workspace--base-file root path) nil))
             (remote-buffer (overleaf-workspace--text-buffer
                             (format "*overleaf server: %s*" path) remote-text))
             ;; A base equal to the server version tells nothing; merge
             ;; the two versions directly then.
             (base-buffer (and base-text (not (equal base-text remote-text))
                               (overleaf-workspace--text-buffer
                                (format "*overleaf base: %s*" path) base-text)))
             (finish
              (lambda ()
                (let ((merged (with-current-buffer ediff-buffer-C
                                (buffer-substring-no-properties (point-min) (point-max)))))
                  (kill-buffer ediff-buffer-C)
                  (kill-buffer remote-buffer)
                  (when base-buffer (kill-buffer base-buffer))
                  (if (overleaf-workspace--unresolved-p merged)
                      (message "Overleaf: %s still has unresolved differences; resolve it again" path)
                    (overleaf-workspace--finish-resolve root path merged)
                    (if (overleaf-workspace--live-buffer root path)
                        (message "Overleaf: resolved %s" path)
                      (message "Overleaf: resolved %s; `overleaf-workspace-push' sends it" path))))))
             (startup (list (lambda () (setq-local ediff-quit-merge-hook (list finish))))))
        (when (buffer-modified-p local)
          (user-error "Save %s before resolving it" path))
        (if base-buffer
            (ediff-merge-buffers-with-ancestor local remote-buffer base-buffer startup)
          (ediff-merge-buffers local remote-buffer startup))))))

;;;; Pushing

(defun overleaf-workspace--server-text (text)
  "Return TEXT as Overleaf stores it.
Carriage returns become newlines, and characters outside the BMP two
U+FFFD each."
  (with-temp-buffer
    (insert text)
    (overleaf--replace-astral (point-min) (overleaf--normalize-newlines (point-min) (point-max)))
    (buffer-string)))

(defun overleaf-workspace--push-candidates (root)
  "Return the documents of ROOT changed only locally, as (PATH ID LOCAL).
Documents edited live, with unsaved changes or with a server version
waiting to be resolved are left out."
  (let ((conflicts (overleaf-workspace--conflicts root)))
    (delq nil
          (mapcar
           (lambda (entity)
             (let* ((path (car entity))
                    (file (expand-file-name path root))
                    (visiting (find-buffer-visiting file))
                    (local nil))
               (when (and (eq (plist-get (cdr entity) :type) 'doc)
                          (not (member path conflicts))
                          (not (and visiting (buffer-modified-p visiting)))
                          (not (overleaf-workspace--live-buffer root path))
                          (setq local (overleaf-workspace--read-file file nil))
                          (not (equal local (overleaf-workspace--read-file
                                             (overleaf-workspace--base-file root path) nil))))
                 (list path (plist-get (cdr entity) :id) local))))
           (plist-get (overleaf-workspace--read root) :entities)))))

(defun overleaf-workspace--push-step (doc socket text base message)
  "React to MESSAGE while pushing DOC, a (PATH ID LOCAL) list, over SOCKET.
TEXT is the local text to send and BASE the last synced one.  Return
the outcome, or nil while the update is waiting for its acknowledgment."
  (let ((id (nth 1 doc)))
    (if-let* ((joined (overleaf--parse-join-doc message)))
        (let ((server (and (plist-get joined :lines)
                           (overleaf--decode-utf8 (string-join (plist-get joined :lines) "\n"))))
              (version (plist-get joined :version)))
          (cond
           ((plist-get joined :error)
            (list :failed (format "could not open it: %s"
                                  (or (plist-get (plist-get joined :error) :message)
                                      (plist-get joined :error)))))
           ((equal server text) :synced)
           ((not (equal server base)) '(:failed "changed on Overleaf; pull first"))
           (t
            (let ((ops (or (overleaf--diff-ops server text) (error "Could not compute the changes"))))
              (websocket-send-text
               socket
               (format "5:2+::{\"name\":\"applyOtUpdate\",\"args\":[\"%s\",{\"doc\":\"%s\",\"op\":%s,\"v\":%d,\"lastV\":%d,\"hash\":\"%s\"}]}"
                       id id (json-encode (apply #'vector (overleaf--ops-to-utf16 ops text)))
                       version (1- version) (overleaf--hash text)))
              nil))))
      ;; The acknowledgment carries arguments only for an error.
      (when (string-match "\\`6:::2\\(?:\\+\\(.*\\)\\)?\\'" message)
        (let ((err (and (match-string 1 message)
                        (car (json-parse-string (match-string 1 message) :object-type 'plist
                                                :array-type 'list :null-object nil)))))
          (if err
              (list :failed (format "%s" (or (plist-get err :message) err)))
            :pushed))))))

(defun overleaf-workspace--push-doc (session root doc report done)
  "Send the local changes of DOC, a (PATH ID LOCAL) list, over SESSION.
ROOT is the workspace.  Call REPORT with the path and the outcome, then
DONE."
  (pcase-let* ((`(,path ,id ,local) doc)
               (socket (overleaf-workspace--session-socket session))
               (text (overleaf-workspace--server-text local))
               (base (overleaf-workspace--read-file (overleaf-workspace--base-file root path) nil))
               (finished nil)
               (timer nil)
               (finish
                (lambda (what)
                  (unless finished
                    (setq finished t)
                    (when timer (cancel-timer timer))
                    (setf (overleaf-workspace--session-handler session) nil
                          (overleaf-workspace--session-closed session) nil)
                    (funcall report path
                             (condition-case err
                                 (progn
                                   (when (memq what '(:pushed :synced))
                                     (overleaf-workspace--write-file
                                      (overleaf-workspace--base-file root path) text nil)
                                     (unless (equal text local)
                                       (overleaf-workspace--write-file (expand-file-name path root) text nil)))
                                   what)
                               (error (list :failed (error-message-string err)))))
                    (funcall done)))))
    (if (not (websocket-openp socket))
        (funcall finish '(:failed "connection closed"))
      (setf (overleaf-workspace--session-handler session)
            (lambda (message)
              (when-let* ((what (condition-case err
                                    (overleaf-workspace--push-step doc socket text base message)
                                  (error (list :failed (error-message-string err))))))
                (funcall finish what)))
            (overleaf-workspace--session-closed session)
            (lambda () (funcall finish '(:failed "connection closed"))))
      (setq timer (run-with-timer 30 nil (lambda ()
                                           (funcall finish '(:failed "timed out"))
                                           (websocket-close socket))))
      (websocket-send-text
       socket (format "5:1+::{\"name\":\"joinDoc\",\"args\":[\"%s\",{\"encodeRanges\":true}]}" id)))))

(defun overleaf-workspace--push-summary (results)
  "Describe the push RESULTS, an alist of (PATH . WHAT)."
  (let ((failed (seq-filter (lambda (r) (eq (car-safe (cdr r)) :failed)) results))
        (synced (seq-count (lambda (r) (eq (cdr r) :synced)) results)))
    (string-join
     (delq nil
           (list (format "%d pushed" (seq-count (lambda (r) (eq (cdr r) :pushed)) results))
                 (and (> synced 0) (format "%d already on Overleaf" synced))
                 (and failed
                      (format "not pushed: %s"
                              (mapconcat (lambda (r) (format "%s (%s)" (car r) (nth 2 r)))
                                         failed ", ")))))
     ", ")))

;;;###autoload
(defun overleaf-workspace-push (&optional root callback)
  "Send the documents changed only locally in the workspace ROOT to Overleaf.
That covers resolved conflicts and edits made while the documents were
closed.  A document that also changed on Overleaf since the last pull
is left alone; pull first.  Binary files are not pushed.  CALLBACK is
called with the results, an alist of (PATH . WHAT)."
  (interactive)
  (let* ((root (or root (overleaf-workspace-root) (user-error "Not in an Overleaf workspace")))
         (docs (overleaf-workspace--push-candidates root))
         (meta (overleaf-workspace--read root)))
    (cond
     ((null docs)
      (message "Overleaf: no local changes to push in %s" (abbreviate-file-name root))
      (when callback (funcall callback nil)))
     ((and (called-interactively-p 'any)
           (not (y-or-n-p (format "Push %s to Overleaf? " (mapconcat #'car docs ", ")))))
      (message "Overleaf: push cancelled"))
     (t
      (let ((results nil))
        (overleaf-workspace--open
         (plist-get meta :url) (plist-get meta :project-id)
         (lambda (session _tree)
           (overleaf-workspace--each
            docs
            (lambda (doc next)
              (overleaf-workspace--push-doc session root doc
                                            (lambda (path what) (push (cons path what) results))
                                            next))
            (lambda ()
              (websocket-close (overleaf-workspace--session-socket session))
              (overleaf-workspace--refresh root)
              (message "Overleaf: pushed %s: %s" (abbreviate-file-name root)
                       (overleaf-workspace--push-summary results))
              (when callback (funcall callback results)))))
         (lambda (why)
           (message "Overleaf: could not push %s: %s" (abbreviate-file-name root) why))))))))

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
  (interactive (list (read-file-name "Upload to Overleaf: " nil
                                     (or (and (overleaf-workspace--path-at-point)
                                              (expand-file-name (overleaf-workspace--path-at-point)))
                                         buffer-file-name)
                                     t)))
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
      (overleaf-workspace--refresh root)
      (message "Overleaf: uploaded %s as a %s" path type))))

;;;; Status

(defun overleaf-workspace-status-line (&optional root)
  "Summarize the state of the workspace ROOT in one line."
  (let* ((root (or root (overleaf-workspace-root)))
         (meta (ignore-errors (overleaf-workspace--read root)))
         (conflicts (length (overleaf-workspace--conflicts root))))
    (string-join
     (delq nil
           (list (cond ((member root overleaf-workspace--pulling) "pulling...")
                       ((plist-get meta :last-pull)
                        (format "pulled %s (%s)" (plist-get meta :last-pull)
                                (plist-get meta :last-result)))
                       (t "never pulled"))
                 (and (> conflicts 0) (format "%d to resolve" conflicts))
                 (and (not (bound-and-true-p overleaf-workspace-mode)) "workspace mode off")))
     ", ")))

(defun overleaf-workspace--mode-line ()
  "Mode line item for buffers in a workspace."
  (when overleaf-workspace-root
    (let ((conflicts (length (overleaf-workspace--conflicts overleaf-workspace-root)))
          (pulling (member overleaf-workspace-root overleaf-workspace--pulling)))
      (when (or pulling (> conflicts 0))
        (propertize (concat " " (if pulling "↻" "") (if (> conflicts 0) (format "!%d" conflicts) ""))
                    'help-echo (overleaf-workspace-status-line overleaf-workspace-root))))))

(add-hook 'overleaf-mode-line-functions #'overleaf-workspace--mode-line)

(defun overleaf-workspace--refresh (root)
  "Update the mode lines and status buffer showing the workspace ROOT."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (cond ((and (equal overleaf-workspace-root root) overleaf-mode)
             (overleaf--update-modeline))
            ((and (derived-mode-p 'overleaf-workspace-status-mode)
                  (equal default-directory root))
             (overleaf-workspace--status-redisplay))))))

(defvar overleaf-workspace--scratch-git-dir nil
  "An empty repository for reading the .gitignore files outside of git.")

(defun overleaf-workspace--git-ignored (root paths)
  "Return those of PATHS, relative to ROOT, that .gitignore rules exclude.
Inside a git repository its rules apply, including parent directories
and global excludes; elsewhere ROOT's own .gitignore files do."
  (when (and paths (executable-find "git"))
    (let* ((default-directory root)
           (args (if (eql 0 (call-process "git" nil nil nil "rev-parse" "--is-inside-work-tree"))
                     '("check-ignore" "--no-index" "--stdin" "-z")
                   (unless (and overleaf-workspace--scratch-git-dir
                                (file-directory-p overleaf-workspace--scratch-git-dir))
                     (setq overleaf-workspace--scratch-git-dir (make-temp-file "overleaf-git" t))
                     (call-process "git" nil nil nil "init" "-q" "--bare"
                                   overleaf-workspace--scratch-git-dir))
                   (list (concat "--git-dir=" overleaf-workspace--scratch-git-dir)
                         (concat "--work-tree=" root)
                         "check-ignore" "--no-index" "--stdin" "-z"))))
      (with-temp-buffer
        (insert (string-join paths "\0") "\0")
        (apply #'call-process-region (point-min) (point-max) "git" t t nil args)
        (split-string (buffer-string) "\0" t)))))

(defun overleaf-workspace--file-states (root)
  "Return (PATH . STATE) for the files of the workspace ROOT.
STATE is one of live, synced, modified, conflict, missing, local and
ignored, the latter for local files excluded by .gitignore or
`overleaf-workspace-ignored-files'."
  (let* ((meta (overleaf-workspace--read root))
         (conflicts (overleaf-workspace--conflicts root))
         (entities (seq-remove (lambda (e) (eq (plist-get (cdr e) :type) 'folder))
                               (plist-get meta :entities)))
         (states
          (mapcar
           (lambda (entity)
             (let* ((path (car entity))
                    (binary (eq (plist-get (cdr entity) :type) 'file))
                    (local (overleaf-workspace--read-file (expand-file-name path root) binary)))
               (cons path
                     (cond ((member path conflicts) 'conflict)
                           ((overleaf-workspace--live-buffer root path) 'live)
                           ((null local) 'missing)
                           ((if binary
                                (equal (overleaf-workspace--hash local) (plist-get (cdr entity) :hash))
                              (equal local (overleaf-workspace--read-file
                                            (overleaf-workspace--base-file root path) nil)))
                            'synced)
                           (t 'modified)))))
           entities))
         (local-only
          (seq-remove
           (lambda (path) (assoc path entities))
           (mapcar (lambda (file) (file-relative-name file root))
                   (directory-files-recursively
                    root "" nil (lambda (dir) (not (string-prefix-p "." (file-name-nondirectory dir))))))))
         (ignored (append (overleaf-workspace--git-ignored root local-only)
                          (seq-filter (lambda (path)
                                        (seq-some (lambda (re) (string-match-p re path))
                                                  overleaf-workspace-ignored-files))
                                      local-only))))
    (append states
            (mapcar (lambda (path) (cons path (if (member path ignored) 'ignored 'local)))
                    local-only))))

(defconst overleaf-workspace--state-descriptions
  '((live . ("live" success)) (synced . ("synced" shadow))
    (modified . ("changed locally" warning)) (conflict . ("to resolve" error))
    (missing . ("missing locally" warning)) (local . ("not uploaded" font-lock-comment-face))
    (ignored . ("ignored" shadow)))
  "How the status buffer shows each file state.")

(defvar-local overleaf-workspace--states nil
  "The (PATH . STATE) list shown in a status buffer.")

(defvar-local overleaf-workspace-status-show-ignored nil
  "Non-nil if the status buffer lists ignored local files too.")

(defun overleaf-workspace--status-refresh ()
  "Recompute the entries of the status buffer."
  (setq overleaf-workspace--states
        (sort (overleaf-workspace--file-states default-directory)
              (lambda (a b) (string< (car a) (car b)))))
  (setq tabulated-list-entries
        (delq nil
              (mapcar (lambda (state)
                        (unless (and (eq (cdr state) 'ignored) (not overleaf-workspace-status-show-ignored))
                          (pcase-let ((`(,text ,face)
                                       (alist-get (cdr state) overleaf-workspace--state-descriptions)))
                            (list (car state) (vector (propertize text 'face face) (car state))))))
                      overleaf-workspace--states)))
  (setq header-line-format
        (concat " " (overleaf-workspace-status-line default-directory))))

(defconst overleaf-workspace--status-hints
  '(("File" ("RET" . "visit") ("d" . "diff") ("U" . "upload") ("r" . "resolve"))
    ("Workspace" ("F" . "pull") ("P" . "push") ("g" . "refresh") ("i" . "show ignored")
     ("?" . "menu") ("m" . "all Overleaf commands")))
  "The keys the status buffer lists below the files, by group.")

(defun overleaf-workspace--status-hints ()
  "Describe the main keys of the status buffer, one line per group."
  (mapconcat
   (pcase-lambda (`(,group . ,keys))
     (concat (propertize (format "%-11s" group) 'face 'bold)
             (mapconcat (pcase-lambda (`(,key . ,what))
                          (concat (propertize key 'face 'help-key-binding) " "
                                  (if (and (equal key "i") overleaf-workspace-status-show-ignored)
                                      "hide ignored"
                                    what)))
                        keys "   ")))
   overleaf-workspace--status-hints "\n"))

(defun overleaf-workspace--status-redisplay (&rest _)
  "Recompute and redraw the status buffer, keeping point on its file."
  (overleaf-workspace--status-refresh)
  (tabulated-list-print t)
  (let ((inhibit-read-only t))
    (save-excursion
      (goto-char (point-max))
      (insert "\n" (overleaf-workspace--status-hints) "\n"))))

(defun overleaf-workspace--path-at-point ()
  "The workspace path on the current line of the status buffer, if any."
  (and (derived-mode-p 'overleaf-workspace-status-mode) (tabulated-list-get-id)))

(defun overleaf-workspace-status-visit ()
  "Visit the file on the current line."
  (interactive)
  (find-file (expand-file-name (or (overleaf-workspace--path-at-point) (user-error "No file here")))))

(defun overleaf-workspace--state-at-point ()
  "The state of the file on the current line of the status buffer."
  (alist-get (overleaf-workspace--path-at-point) overleaf-workspace--states nil nil #'equal))

;;;###autoload
(defun overleaf-workspace-diff (&optional path)
  "Show how the local PATH differs from the server's version.
That is the waiting server version for a conflict, and the last synced
one otherwise."
  (interactive (list (overleaf-workspace--path-at-point)))
  (let* ((root (or (overleaf-workspace-root) (user-error "Not in an Overleaf workspace")))
         (path (or path (and buffer-file-name (file-relative-name buffer-file-name root))
                   (user-error "No file here")))
         (entity (assoc path (plist-get (overleaf-workspace--read root) :entities)))
         (remote (overleaf-workspace--remote-file root path))
         (server (cond ((not (eq (plist-get (cdr entity) :type) 'doc))
                        (user-error "%s is not a document of the project" path))
                       ((file-exists-p remote) remote)
                       (t (overleaf-workspace--base-file root path))))
         (old (overleaf-workspace--text-buffer
               (format "*overleaf server: %s*" path)
               (or (overleaf-workspace--read-file server nil) ""))))
    (unwind-protect
        (diff old (expand-file-name path root) nil 'no-async)
      (kill-buffer old))))

(defun overleaf-workspace-status-toggle-ignored ()
  "Show or hide the ignored local files."
  (interactive)
  (setq overleaf-workspace-status-show-ignored (not overleaf-workspace-status-show-ignored))
  (overleaf-workspace--status-redisplay))

(defun overleaf-workspace-status-upload ()
  "Upload the file on the current line, even an ignored one."
  (interactive)
  (unless (memq (overleaf-workspace--state-at-point) '(local ignored))
    (user-error "Only files not yet in the project can be uploaded"))
  (overleaf-workspace-upload (expand-file-name (overleaf-workspace--path-at-point))))

(defun overleaf-workspace--status-dispatch-description ()
  "Describe the file at point for `overleaf-workspace-status-dispatch'."
  (concat (propertize "Overleaf workspace" 'face 'transient-heading)
          (propertize
           (if-let* ((path (overleaf-workspace--path-at-point)))
               (format "  %s: %s" path
                       (car (alist-get (overleaf-workspace--state-at-point)
                                       overleaf-workspace--state-descriptions)))
             (concat "  " (overleaf-workspace-status-line default-directory)))
           'face 'transient-inactive-value)))

(transient-define-prefix overleaf-workspace-status-dispatch ()
  "Show the commands of the workspace status buffer."
  [:description overleaf-workspace--status-dispatch-description
   ["File at point"
    ("v" "Visit" overleaf-workspace-status-visit :inapt-if-not overleaf-workspace--path-at-point)
    ("d" "Diff with the server version" overleaf-workspace-diff
     :inapt-if-not (lambda () (memq (overleaf-workspace--state-at-point) '(modified conflict))))
    ("U" "Upload" overleaf-workspace-status-upload
     :inapt-if-not (lambda () (memq (overleaf-workspace--state-at-point) '(local ignored))))
    ("r" "Resolve" overleaf-workspace-resolve
     :inapt-if-not (lambda () (eq (overleaf-workspace--state-at-point) 'conflict)))]
   ["Workspace"
    ("F" "Pull" overleaf-workspace-status-pull)
    ("P" "Push local changes" overleaf-workspace-push)
    ("g" "Refresh" revert-buffer)
    ("i" overleaf-workspace-status-toggle-ignored
     :description (lambda () (if overleaf-workspace-status-show-ignored
                                 "Hide ignored files" "Show ignored files")))
    ("W" overleaf-workspace-mode
     :description (lambda () (format "Workspace mode (%s)"
                                     (if (bound-and-true-p overleaf-workspace-mode) "on" "off"))))
    ("m" "All Overleaf commands" overleaf-dispatch)]])

(defun overleaf-workspace-status-pull ()
  "Pull the workspace of this status buffer."
  (interactive)
  (overleaf-workspace-pull default-directory))

(defvar-keymap overleaf-workspace-status-mode-map
  :parent tabulated-list-mode-map
  "RET" #'overleaf-workspace-status-visit
  "v" #'overleaf-workspace-status-visit
  "d" #'overleaf-workspace-diff
  "F" #'overleaf-workspace-status-pull
  "P" #'overleaf-workspace-push
  "U" #'overleaf-workspace-status-upload
  "i" #'overleaf-workspace-status-toggle-ignored
  "r" #'overleaf-workspace-resolve
  "R" #'overleaf-workspace-resolve
  "?" #'overleaf-workspace-status-dispatch
  "h" #'overleaf-workspace-status-dispatch
  "m" #'overleaf-dispatch)

(define-derived-mode overleaf-workspace-status-mode tabulated-list-mode "Overleaf Workspace"
  "List the files of an Overleaf workspace and their state.
\{overleaf-workspace-status-mode-map}"
  (setq tabulated-list-format [("State" 16 t) ("File" 60 t)]
        tabulated-list-padding 2)
  (setq-local revert-buffer-function #'overleaf-workspace--status-redisplay)
  (tabulated-list-init-header))

;;;###autoload
(defun overleaf-workspace-status (&optional root)
  "Show the files of the workspace ROOT and their state."
  (interactive)
  (let ((root (or root (overleaf-workspace-root) (user-error "Not in an Overleaf workspace"))))
    (with-current-buffer (get-buffer-create
                          (format "*overleaf: %s*" (file-name-nondirectory (directory-file-name root))))
      (setq default-directory root)
      (overleaf-workspace-status-mode)
      (overleaf-workspace--status-redisplay)
      (goto-char (point-min))
      (pop-to-buffer (current-buffer)))))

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
