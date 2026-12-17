;;; overleaf.el --- Sync and track changes live with overleaf -*- lexical-binding: t; -*-
;; Copyright (C) 2020-2025 Valentin Boettcher


;; Author: Valentin Boettcher
;; Maintainer: Valentin Boettcher <overleaf at protagon.space>
;; Created: March 18, 2025
;; URL: https://github.com/vale981/overleaf.el
;; Package-Requires: ((emacs "29.4") (plz "0.9") (websocket "1.15") (webdriver "0.1") (posframe "1.4.4"))
;; Version: 1.1.9
;; Keywords: hypermedia, tex, comm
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

;; Provides a minor mode that allows to sync the changes of a buffer
;; to an overleaf instance (https://github.com/overleaf/overleaf).

(require 'webdriver)
(require 'webdriver-firefox)
(require 'webdriver-chrome)
(require 'websocket)
(require 'transient)
(require 'plz)
(require 'posframe)
(require 'xref)
(require 'ediff)
(require 'diff)

(defvar ediff-buffer-A)
(defvar ediff-buffer-B)
(defvar ediff-buffer-C)
(defvar ediff-ancestor-buffer)

;;; Code:

;;;; Variables

(defgroup overleaf nil
  "Sync and track changes live with overleaf."
  :prefix "overleaf-"
  :group 'tools)

(defcustom overleaf-user-colors
  ["green" "red" "blue" "pink" "goldenrod"]
  "The colors used to display cursors and names."
  :type '(repeat color)
  ;; Customize UI cannot work with variable length vectors, so we need
  ;; these conversion functions.
  :get (lambda (name) (append (symbol-value name) nil))
  :set (lambda (name value) (set name (vconcat value))))

(defcustom overleaf-cursor-gravatars nil
  "Display gravatars at other users' cursor positions."
  :type 'boolean)

(defvar overleaf-cookies nil
  "The overleaf session cookies.

Can a string or function that returns a string containing the overleaf
authentication cookies.

For example the variable can be bound to a function that loads the
cookies from a gpg encrypted file.  See
`overleaf-read-cookies-from-file' or `overleaf-read-cookies-from-firefox'..

The cookies are most easily obtained from the developer tools in the
browser.")

(defun overleaf--buffer-string (&optional start end)
  "Return the buffer contents between START and END with no text properties.
If START and END are nil, return the whole buffer.
Widen the buffer before extracting the contents."
  (save-restriction
    (widen)
    (buffer-substring-no-properties
     (or start (point-min))
     (or end (point-max)))))

;;;###autoload
(defun overleaf-read-cookies-from-file (file)
  "Return a cookie saving function to load the cookie-string from FILE.
To be used with `overleaf-cookies'."
  (lambda ()
    (with-temp-buffer
      (insert-file-contents (expand-file-name file))
      (read (string-trim (buffer-string))))))

(defun overleaf--sqlite-select-firefox-overleaf-cookies (dbfile)
  "Return Overleaf cookies from Firefox cookie DBFILE.
Tries each domain in `overleaf--cookie-domains', most specific
first, and returns as soon as one of them has matching cookies.
Returns a list of (host cookie-string expiry)."
  (let ((db (sqlite-open dbfile)))
    (unwind-protect
        (cl-some
         (lambda (domain)
           (when-let*
               ((rows
                 (sqlite-select
                  db
                  (concat
                   "SELECT host, name, value, expiry FROM moz_cookies "
                   "WHERE (name = 'overleaf_session2' OR name = 'overleaf.sid') "
                   "AND (host = ? OR host = '.' || ?)")
                  (list domain domain))))
             (mapcar
              (lambda (row)
                (pcase-let* ((`(,host ,name ,value ,expiry) row))
                  `(,host
                    ,(format "%s=%s" name value)
                    ,expiry)))
              rows)))
         (overleaf--cookie-domains))
      (sqlite-close db))))

;;;###autoload
(cl-defun overleaf-read-cookies-from-firefox (&key (firefox-folder "~/.mozilla/firefox/") (profile nil))
  "Make a cookie saving function reading the database at FIREFOX-FOLDER.

To be used with `overleaf-cookies'.  The Firefox folder should be
located at `~/.mozilla/firefox/'.  If PROFILE is provided, choose this
profile.  Otherwise prompt."
  (lambda ()
    (setopt overleaf-cache-cookies nil)
    (if (sqlite-available-p)
        (let* ((profile-blocks
                (with-temp-buffer
                  (insert-file-contents (expand-file-name (concat firefox-folder "/profiles.ini")))
                  (goto-char (point-min))
                  (let ((matches))
                    (while (re-search-forward "^\\[.+\\]\n\\(\\(?:.*\n?\\)*?\\)\\(?:^\\[\\|$\\)" (point-max) t)
                      (backward-char)
                      (push (match-string 1) matches))
                    matches)))
               (profiles
                (remq 'nil
                      (mapcar (lambda (block)
                                (save-match-data
                                  (when-let*
                                      ((path (and (string-match "^Path=\\(.*?\\)$" block)
                                                  (match-string 1 block)))
                                       (name (and (string-match "^Name=\\(.*?\\)$" block)
                                                  (match-string 1 block))))
                                    `(:fields (,name) :data ,path))))
                              profile-blocks)))

               (profile (if profile
                            (plist-get
                             (seq-find
                              (lambda (row)
                                (string= (car (plist-get row :fields)) profile))
                              profiles)
                             :data)
                          (overleaf--completing-read "Profile: " profiles)))

               (cookie-file
                (if profile
                    (expand-file-name (concat firefox-folder "/" profile "/cookies.sqlite"))
                  (user-error "Profile does not exist"))))
          (condition-case err
              (overleaf--sqlite-select-firefox-overleaf-cookies cookie-file)
            (sqlite-error
             (condition-case _err
                 (let* ((temp-dir (make-temp-file "overleaf-firefox-cookies." t))
                        (temp-cookie-file (expand-file-name "cookies.sqlite" temp-dir))
                        (cookie-file-wal (concat cookie-file "-wal"))
                        (temp-cookie-file-wal (concat temp-cookie-file "-wal"))
                        (cookie-file-shm (concat cookie-file "-shm"))
                        (temp-cookie-file-shm (concat temp-cookie-file "-shm")))
                   (unwind-protect
                       (progn
                         (copy-file cookie-file temp-cookie-file t t)
                         (when (file-exists-p cookie-file-wal)
                           (ignore-errors
                             (copy-file cookie-file-wal temp-cookie-file-wal t t)))
                         (when (file-exists-p cookie-file-shm)
                           (ignore-errors
                             (copy-file cookie-file-shm temp-cookie-file-shm t t)))
                         (overleaf--sqlite-select-firefox-overleaf-cookies temp-cookie-file))
                     (ignore-errors (delete-directory temp-dir t))))
               (sqlite-error
                (signal 'sqlite-error err))))))
      (user-error "Sqlite not available!"))))

(defcustom overleaf-cookie-file (locate-user-emacs-file "overleaf-cookies.eld")
  "File in which logins keep the session cookies across Emacs sessions.
It is written readable only by you.  A name ending in \".gpg\" is
encrypted with EasyPG.  If nil, cookies last only for the session.
Only used while `overleaf-cookies' and `overleaf-save-cookies' have
their default values."
  :type '(choice (file :tag "File") (const :tag "Don't keep" nil)))

(defun overleaf--write-cookie-file (cookies)
  "Store the printed cookie alist COOKIES in `overleaf-cookie-file'."
  (when overleaf-cookie-file
    (let ((file (expand-file-name overleaf-cookie-file)))
      (make-directory (file-name-directory file) t)
      (with-file-modes #o600
        (with-temp-file file (insert cookies)))
      (set-file-modes file #o600))))

(defun overleaf--read-cookie-file ()
  "Return the cookie alist stored in `overleaf-cookie-file', or nil."
  (when-let* ((file (and overleaf-cookie-file (expand-file-name overleaf-cookie-file)))
              ((file-readable-p file)))
    (with-temp-buffer
      (insert-file-contents file)
      (read (current-buffer)))))

(defvar overleaf-save-cookies (lambda (cookies)
                                (setq overleaf-cookies (read cookies))
                                (overleaf--write-cookie-file cookies))
  "A function (lambda) that stores the session cookies.
The function receives a string containing the printed representation
of the session cookies alist (see `overleaf--get-full-cookies') and
stores it in a way that `overleaf-cookies' can access it.  The default
implementation reads the string back into its Lisp value, sets
`overleaf-cookies' to that, and keeps it in `overleaf-cookie-file' for
later sessions.  Alternatively, see `overleaf-save-cookies-to-file'
\(paired with `overleaf-read-cookies-from-file', which does the
corresponding `read' when loading it back).")

;;;###autoload
(defun overleaf-save-cookies-to-file (file)
  "Return a cookie saving function to save the cookie-string to FILE.
To be used with `overleaf-save-cookies'."
  (lambda (cookies)
    (with-temp-file file
      (insert cookies))))

(defcustom overleaf-default-url "https://www.overleaf.com"
  "The default url of the overleaf server."
  :type 'string)

(defcustom overleaf-flush-interval .5
  "The idle-timer delay to flush the edit queue."
  :type 'float)

(defcustom overleaf-debug nil
  "Whether to log debug messages."
  :type 'boolean)

(defcustom overleaf-use-nerdfont nil
  "Whether to use nerd-font icons for the modeline."
  :type 'boolean)

(defcustom overleaf-context-size 10
  "Standard context window size for finding where to re-apply an edit."
  :type 'integer)

(defcustom overleaf-webdriver-browser 'firefox
  "Which browser `overleaf-login-via-browser' drives via WebDriver.
`firefox' requires `geckodriver' and `chrome' requires `chromedriver'
to be installed and on `exec-path'."
  :type '(choice (const :tag "Firefox (geckodriver)" firefox)
                 (const :tag "Chrome/Chromium (chromedriver)" chrome)))

(defcustom overleaf-webdriver-profile-directory 'default
  "Directory of the persistent browser profile for `overleaf-login-via-browser'.
`default' (the default) automatically uses (creating it on first use)
a profile directory under `user-emacs-directory', specific to the
current `overleaf-webdriver-browser' -- so logins, browser extensions
\(e.g. a password manager\), and other browser state persist across
invocations with no setup required.

Set this to nil instead for a fresh, empty profile every login (no
persistence), or to a directory of your own choosing to use that
profile instead of the automatic one.

Either way, this must be a profile dedicated to this purpose, not the
one your regular browser is currently using -- Firefox and Chrome both
refuse to run two instances against the same profile at once."
  :type '(choice (const :tag "Automatic, persistent profile (default)" default)
                 (const :tag "Fresh profile every time" nil)
                 directory))

(defcustom overleaf-cache-cookies t
  "Whether to cache the cookies after obtaining them.

This does nothing if `overleaf-read-cookies-from-firefox'
or `overleaf-read-cookies-from-chromium' is used."
  :type 'boolean)

(defcustom overleaf-ancestor-location 'local
  "Where to store the overleaf ancestor backup files."
  :type '(choice (const :tag "Local directory" local)
                 (const :tag "Centralized (~/.emacs.d/overleaf-ancestors/)" centralized))
  :group 'overleaf)

(defcustom overleaf-user-info-template "%n\t%e\t%i"
  "The `format-spec' template used in `overleaf-list-users'.
The following specification characters can be used:
%n -- user's name
%e -- user's email address
%i -- user's internal ID
%w -- `which-function' at user's current cursor position
      (produces an empty string if `which-function-mode' is not enabled)"
  :type 'string
  :group 'overleaf-mode)

(defvar-local overleaf-auto-save nil
  "Whether to auto-save the buffer each time a change is synced.")

(defvar-local overleaf-project-id nil
  "The overleaf project id.

When having a project opened in the browser the URL should read
\"https://[overleaf-domain]/project/[project-id]\".")

(defvar-local overleaf-document-id nil
  "The overleaf document id as a string.

The id is most easily obtained by downloading the file that is to be
edited from the overleaf interface.   The download URL will then be of the form
\"https://[overleaf-domain]/project/[project-id]/doc/[document-id]\".")

(defvar-local overleaf-track-changes nil
  "Whether or not to track changes in overleaf.")

(defvar-local overleaf-url nil
  "The url of the overleaf server.")


;;;###autoload
(eval-and-compile
  (put 'overleaf-auto-save 'safe-local-variable #'booleanp)
  (put 'overleaf-url 'safe-local-variable #'stringp)
  (put 'overleaf-track-changes 'safe-local-variable #'booleanp)
  (put 'overleaf-project-id 'safe-local-variable #'overleaf-id-p)
  (put 'overleaf-document-id 'safe-local-variable #'overleaf-id-p)
  ;; Do not ignore :propertize forms.  See variable `mode-line-format'.
  (put 'overleaf--mode-line 'risky-local-variable t))

(defvar-local overleaf--is-overleaf-change nil
  "Is set to t if the current change in the buffer comes from overleaf.
Used to inhibit the change detection.")

(defvar-local overleaf--user-positions nil
  "A hash table relating user ids to overlays representing their cursors.")

(defvar-local overleaf--reconnect-timer nil
  "Timer for the next automatic reconnect, or nil.")

(defvar-local overleaf--reconnect-delay 1
  "Delay in seconds for the next reconnect, capped at 60 seconds.")

(defvar-local overleaf--connection-token nil
  "Identity of the current asynchronous connection attempt.")

(defvar-local overleaf--connection-timeout nil
  "Watchdog covering HTTP negotiation and the initial document download.")

(defvar-local overleaf--http-process nil
  "Curl process for the current connection attempt.")

(defvar-local overleaf--websocket nil
  "The websocket instance connected to overleaf.")

(defvar-local overleaf--flush-edit-queue-timer nil
  "A timer that flushes the edit queue.

See `overleaf--edit-queue'.")

(defvar-local overleaf--edit-queue '()
  "A list of edits that can be send in one go.")

(defvar-local overleaf--edits-in-flight nil
  "If non-nil, we still await the acknowledgment from overleaf.")

(defvar-local overleaf--last-change-type nil)
(defvar-local overleaf--deletion-buffer "")

(defvar-local overleaf--doc-version -2
  "Current version of the document.")

(defvar-local overleaf--sequence-id -1
  "An internal counter for the websocket communication.")

(defvar-local overleaf--mode-line ""
  "Contents of the mode-line indicator.")

(defvar overleaf--ws->buffer-table (make-hash-table :test #'eql)
  "A hash table associating web-sockets to buffers.")

(defvar overleaf--buffer nil
  "The current overleaf buffer (used in lexical binding).")

(defvar-local overleaf--user-id ""
  "The public id of the user.")

(defvar-local overleaf--buffer-before-edit-queue ""
  "The contents of the buffer before any edits were queued.")

(defvar-local overleaf--reconnect-pending-ops nil
  "Local edits captured across a reconnect, for automatic replay.
Set by `overleaf--capture-reconnect-state' right before
`overleaf-connect' clears `overleaf--edit-queue' and
`overleaf--edits-in-flight', and consumed by
`overleaf--handle-initial-load'.")

(defvar-local overleaf--reconnect-base-text nil
  "The server text that `overleaf--reconnect-pending-ops' apply to.
Replaying all of them is only safe when this matches the freshly
rejoined server text, i.e.\\= nobody else changed the document while we
were disconnected.")

(defvar-local overleaf--server-version nil
  "Server version of the text that in-flight and queued edits apply to.")

(defvar-local overleaf--reconnect-version nil
  "`overleaf--server-version' captured across a reconnect.
The document is rejoined from this version, so the server sends the
updates missed in between instead of only its current text.")

(defvar-local overleaf--reconnect-source nil
  "Public id of the previous connection.
Missed updates from that id are our own in-flight edits.")

(defvar-local overleaf-workspace-root nil
  "The workspace directory this buffer's file belongs to, or nil.
Workspace buffers keep their Overleaf ids in the workspace instead of
file-local variables, and their merge ancestor in ROOT/.overleaf/base/.
See overleaf-workspace.el.")

(defvar-local overleaf--undo-rebases nil
  "Remote changes not yet carried into `buffer-undo-list', newest first.
Each is (TAIL . CHANGE): CHANGE was made when the undo list was TAIL.")

(defvar-local overleaf--undo-rebase-timer nil
  "Idle timer for `overleaf--rebase-undo-history'.")

(defvar-local overleaf--early-updates nil
  "Remote updates received while joining the document, newest first.")

(defvar-local overleaf--join-lost-history nil
  "Non-nil when the server could not send the updates missed while away.")

(defvar-local overleaf--join-from-version nil
  "The version the pending joinDoc request asked to catch up from.")

(defvar-local overleaf--reconnect-inflight-count 0
  "How many of `overleaf--reconnect-pending-ops' were in flight.
The server may have applied them even though the acknowledgment was
lost with the connection.")

(defvar-local overleaf--history nil
  "An list that relates version numbers to the buffer text at that version.
Should only contain known-good states.  Is limited to length
`overleaf-history-buffer-length'.")

(defvar-local overleaf-history-buffer-length 50
  "How many past versions of the buffer to keep in memory.")

(defvar-local overleaf--recent-updates nil
  "An alist of recent updates received from overleaf.

An alist that contains the `overleaf-update-buffer-length'
recent updates.  It has elements of the form `((from-version
. (to-version . update)) ...)'.")

(defvar-local overleaf-update-buffer-length 50
  "How many past updates of the buffer to keep in memory.")

(defvar overleaf--current-cookies nil
  "The current cookies so we don't have to read them every time.")

(defvar-local overleaf--receiving nil
  "When t we are currently in the process of receiving and processing an update.")

(defvar-local overleaf--window-configuration nil
  "The window configuration to restore after ediff exits.")

(easy-menu-define overleaf-menu nil
  "Overleaf menu."
  '("Overleaf"
    ["Connect" overleaf-connect
     :help "Connect to overleaf"]
    ["Disconnect" overleaf-disconnect
     :help "Disconnect from overleaf"]
    ["Toggle auto save" overleaf-toggle-auto-save
     :help "Toggle auto-save on overleaf"]
    ["Toggle track changes" overleaf-toggle-track-changes
     :help "Toggle track-changes on overleaf"]
    ["Browse project" overleaf-browse-project
     :help "Browse project with `browse-url'"
     :active overleaf-project-id]
    ["Goto cursor" overleaf-goto-cursor
     :help "Jump to the cursor of another user."
     :active (overleaf--other-users-p)]
    ["List active users" overleaf-list-users
     :help "List other active users in an xref buffer"
     :active (overleaf--other-users-p)]))

(defvar overleaf--menu-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line down-mouse-1] overleaf-menu)
    map))

(cl-defstruct overleaf--queued-message
  "A container that holds a queued message."
  edits
  doc-version
  hash
  track-changes
  buffer-before
  buffer
  context)

(cl-defstruct overleaf--update
  "An update received from or sent to overleaf.

EDITS are a list of edit operations (inserts and deletes).
FROM-VERSION is the buffer version being edited.
TO-VERSION is the buffer version we hope to reach.
HASH is a hash obtained from `overleaf--get-hash' after the
edit is performed.
BUFFER is the buffer value after applying the update."
  edits
  from-version
  to-version
  hash
  buffer)


;;;; Macros
(defmacro overleaf--warn (&rest args)
  "Print a warning message passing ARGS on to `display-warning'."
  `(display-warning 'overleaf (format ,@args)))

(defmacro overleaf--message (string &rest args)
  "Print a message with format string STRING and arguments ARGS."
  `(message  ,(concat "Overleaf: " string) ,@args))

(defmacro overleaf--save-context (&rest body)
  "Like `save-excursion' but using text search with context window.

Executes BODY and then tries to reset the point.
The context window size is configured using `overleaf-context-size'."
  (let ((pos (gensym))
        (context-before (gensym))
        (context-after (gensym))
        (context (gensym)))
    `(let ((,pos (point)))
       (cl-destructuring-bind (,context-before ,context-after ,context) (overleaf--extract-context-at-point)
         ,@body
         (save-restriction
           (widen)
           (goto-char ,pos)
           (when (> ,pos 1)
             (ignore-errors (backward-char (1+ (length ,context-before)))))
           (if (search-forward ,context nil t)
               (ignore-errors (backward-char (length ,context-after)))
             (if (search-backward ,context nil t)
                 (ignore-errors (forward-char (length ,context-before)))
               (goto-char ,pos))))))))

;;;; Logging
(defsubst overleaf--debug (format-string &rest args)
  "Print a debug message with format string FORMAT-STRING and arguments ARGS."
  (when overleaf-debug
    (if (buffer-live-p overleaf--buffer)
        (with-current-buffer overleaf--buffer
          (with-current-buffer (get-buffer-create (format "*overleaf-%s*" overleaf-document-id))
            (setq buffer-read-only nil)
            (goto-char (point-max))
            (insert (apply #'format format-string args))
            (insert "\n")
            (setq buffer-read-only t)))
      (apply #'warn format-string args))))

;;;; Communication

(defun overleaf--get-full-cookies ()
  "Load the association list domain<->cookies."
  (if (and overleaf--current-cookies overleaf-cache-cookies)
      overleaf--current-cookies
    (condition-case err
        (setq overleaf--current-cookies
              (or (if (or (functionp overleaf-cookies)
                          (fboundp 'overleaf-cookies))
                      (funcall overleaf-cookies)
                    overleaf-cookies)
                  ;; Cookies from a login in an earlier session.
                  (overleaf--read-cookie-file)))
      (error
       (overleaf--warn "Error while loading cookies: %s" (error-message-string err))
       nil))))

(defun overleaf--get-cookies ()
  "Load the cookies from `overleaf-cookies'."
  (if-let*
      ((cookie-domains (overleaf--cookie-domains))
       (cookies
        (cl-some (lambda (cookie-domain)
                   (cl-some (lambda (prefix)
                              (alist-get (concat prefix cookie-domain)
                                         (overleaf--get-full-cookies)
                                         nil nil #'string=))
                            '("." "")))
                 cookie-domains))
       (now (time-convert nil 'integer))) ; Current unix time in seconds.
      (pcase-let ((`(,value ,validity) cookies))
        (if (or (not validity) (< now validity))
            value
          (setq overleaf--current-cookies nil)
          (user-error "Cookies for %s are expired.  Please refresh them using `overleaf-login' or manually"
                      (car cookie-domains))))
    (setq overleaf--current-cookies nil)
    (user-error "Cookies for %s are not set.  Please set them using `overleaf-login' or manually"
                (car (overleaf--cookie-domains)))))

(defun overleaf--connected-p ()
  "Return t if the buffer is connected to overleaf."
  (and overleaf--websocket
       (websocket-openp overleaf--websocket)
       (>= overleaf--doc-version -1)))

(defun overleaf--on-open (websocket)
  "Handle the open even of the web-socket WEBSOCKET."
  (let ((overleaf--buffer
         (gethash websocket overleaf--ws->buffer-table)))

    (when (buffer-live-p overleaf--buffer)
      (with-current-buffer overleaf--buffer
        (overleaf--update-modeline)

        (add-hook 'after-change-functions #'overleaf--after-change-function nil :local)
        (add-hook 'before-change-functions #'overleaf--before-change-function nil :local)
        (add-hook 'pre-command-hook #'overleaf--rebase-undo-before-command nil :local)

        (setq-local
         overleaf--flush-edit-queue-timer
         (progn
           (when overleaf--flush-edit-queue-timer
             (cancel-timer overleaf--flush-edit-queue-timer))
           (run-with-idle-timer overleaf-flush-interval t
                                (lambda (buffer)
                                  (when (buffer-live-p buffer)
                                    (with-current-buffer buffer
                                      (unless overleaf--receiving
                                        (overleaf--flush-edit-queue buffer)))))
                                overleaf--buffer)))))))

(defun overleaf--on-message (ws frame)
  "Handle a message received from websocket WS with contents FRAME."
  (let ((overleaf--buffer
         (gethash ws overleaf--ws->buffer-table)))
    (when (buffer-live-p overleaf--buffer)
      (overleaf--debug "Got message %S" frame)
      (overleaf--parse-message ws (websocket-frame-text frame)))))

(defun overleaf--cancel-connection-attempt ()
  "Invalidate callbacks and cancel the outstanding connection request."
  (setq overleaf--connection-token nil)
  (when (timerp overleaf--connection-timeout)
    (cancel-timer overleaf--connection-timeout))
  (setq overleaf--connection-timeout nil)
  (when (and (processp overleaf--http-process)
             (process-live-p overleaf--http-process))
    (delete-process overleaf--http-process))
  (setq overleaf--http-process nil))

(defun overleaf--cancel-reconnect ()
  "Cancel automatic reconnection and invalidate any in-progress attempt."
  (when (timerp overleaf--reconnect-timer)
    (cancel-timer overleaf--reconnect-timer))
  (setq overleaf--reconnect-timer nil)
  (overleaf--cancel-connection-attempt))

(defun overleaf--close-transport ()
  "Close transport resources without discarding local edit state."
  (when (timerp overleaf--flush-edit-queue-timer)
    (cancel-timer overleaf--flush-edit-queue-timer))
  (setq overleaf--flush-edit-queue-timer nil)
  (when overleaf--user-positions
    (maphash (lambda (_ overlay) (delete-overlay overlay))
             overleaf--user-positions)
    (clrhash overleaf--user-positions))
  (when overleaf--websocket
    (let ((ws overleaf--websocket))
      ;; Remove ownership before closing: websocket-close invokes on-close,
      ;; and a late callback must not tear down a replacement connection.
      (setq overleaf--websocket nil)
      (remhash ws overleaf--ws->buffer-table)
      (condition-case nil (websocket-close ws) (error nil)))))

(defun overleaf--schedule-reconnect ()
  "Schedule one reconnect with exponential backoff, without blocking Emacs."
  (unless overleaf--reconnect-timer
    (let ((buffer (current-buffer))
          (delay overleaf--reconnect-delay)
          timer)
      (setq timer
            (run-with-timer
             delay nil
             (lambda ()
               (when (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (when (eq timer overleaf--reconnect-timer)
                     (setq overleaf--reconnect-timer nil)
                     (overleaf--start-connection)))))))
      (setq overleaf--reconnect-timer timer
            overleaf--reconnect-delay (min 60 (* 2 delay)))
      (overleaf--message "Offline; retrying in %s seconds. Local edits retained." delay)
      (overleaf--update-modeline))))

(defun overleaf--connection-failed (buffer token &optional stop)
  "Handle a failed attempt for BUFFER and TOKEN.
If STOP is non-nil, require user action instead of retrying."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (eq token overleaf--connection-token)
        (overleaf--cancel-connection-attempt)
        (overleaf--close-transport)
        (setq buffer-read-only nil)
        (if stop
            (overleaf--message "%s" stop)
          (overleaf--schedule-reconnect))
        (overleaf--update-modeline)))))

(defun overleaf--on-close (ws)
  "Handle closure of WS without making network requests in the callback."
  (let ((buffer (gethash ws overleaf--ws->buffer-table)))
    (remhash ws overleaf--ws->buffer-table)
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (eq ws overleaf--websocket)
          (setq overleaf--websocket nil)
          (overleaf--cancel-connection-attempt)
          (overleaf--close-transport)
          (setq buffer-read-only nil)
          (overleaf--schedule-reconnect)
          (overleaf--update-modeline))))))

(defun overleaf--sync-surgically (source-buf target-buf)
  "Make TARGET-BUF's text equal to SOURCE-BUF's with small edits.
Each edit goes through the change hooks, so only what differs is sent
to Overleaf.  Both buffers are widened for the duration."
  (unless (eq source-buf target-buf)
    (let* ((text-of (lambda (b) (with-current-buffer b
                                  (save-restriction (widen)
                                    (buffer-substring-no-properties (point-min) (point-max))))))
           (ops (overleaf--diff-ops (funcall text-of target-buf) (funcall text-of source-buf))))
      (with-current-buffer target-buf
        (save-excursion
          (save-restriction
            (widen)
            (let ((inhibit-read-only t))
              (if (not (listp ops))
                  (replace-buffer-contents source-buf)
                (dolist (op ops)
                  (goto-char (1+ (plist-get op :p)))
                  (if-let* ((text (plist-get op :i)))
                      (insert text)
                    (delete-region (point) (+ (point) (length (plist-get op :d))))))
                (unless (equal (funcall text-of target-buf) (funcall text-of source-buf))
                  (replace-buffer-contents source-buf))))))))))

(defun overleaf--handle-pong (ws)
  "Respond to a heart-beat message from WS."
  (websocket-send-text ws "2::"))

;; Check without side effects whether OPS replay cleanly onto BASE-TEXT.
(defun overleaf--apply-ops-to-text (text ops)
  "Return TEXT with the sequential OPS applied."
  (with-temp-buffer
    (insert text)
    (overleaf--apply-changes-internal (mapcar #'copy-sequence ops))
    (buffer-substring-no-properties (point-min) (point-max))))

(defun overleaf--replay-reproduces-p (base-text ops expected-text)
  "Return non-nil if applying OPS to BASE-TEXT succeeds and yields EXPECTED-TEXT."
  (equal (ignore-errors (overleaf--apply-ops-to-text base-text ops)) expected-text))

(defun overleaf--send-join-doc (ws &optional from-version)
  "Join the document over WS, with the updates since FROM-VERSION if non-nil.
The acknowledgment id 1 is never used by edits, whose ids start at 2."
  (setq-local overleaf--join-from-version from-version)
  (websocket-send-text
   ws (format "5:1+::{\"name\":\"joinDoc\",\"args\":[\"%s\",%s{\"encodeRanges\":true}]}"
              overleaf-document-id
              (if from-version (format "%d," from-version) ""))))

(defun overleaf--catch-up (updates server-text)
  "Apply UPDATES missed while disconnected underneath the pending edits.
Return non-nil if the buffer is then SERVER-TEXT plus the pending
edits, which are left in `overleaf--edit-queue'."
  (setq-local overleaf--doc-version (1- overleaf--reconnect-version))
  (dolist (update updates)
    (let ((version (plist-get update :v)))
      (if (and overleaf--edits-in-flight
               (equal (plist-get (plist-get update :meta) :source)
                      overleaf--reconnect-source))
          (overleaf--apply-changes nil version nil nil)
        (overleaf--apply-changes (plist-get update :op) version
                                 (plist-get update :lastV) nil t))))
  ;; What is still unacknowledged never reached the server.
  (setq overleaf--edit-queue
        (append (cl-mapcan (lambda (u) (copy-sequence (overleaf--update-edits u)))
                           overleaf--edits-in-flight)
                overleaf--edit-queue)
        overleaf--edits-in-flight nil)
  (equal (ignore-errors
           (overleaf--text-before-ops overleaf--edit-queue (overleaf--buffer-string)))
         server-text))

(defun overleaf--line-hunks (from to)
  "Return the line hunks turning the text FROM into TO.
Each is (OLD-START OLD-COUNT NEW-START NEW-COUNT); a START whose COUNT
is 0 names the line before the empty range.  This reads diff's normal
output format, which POSIX specifies, unlike the zero-context unified
hunk coordinates that BSD and GNU diff print differently."
  (let ((old-file (make-temp-file "overleaf-old"))
        (new-file (make-temp-file "overleaf-new"))
        (coding-system-for-write 'utf-8-unix)
        (hunks nil))
    (unwind-protect
        (progn
          (write-region from nil old-file nil 'silent)
          (write-region to nil new-file nil 'silent)
          (with-temp-buffer
            (let ((status (call-process diff-command nil t nil "-a" old-file new-file)))
              (unless (memq status '(0 1))
                (error "Overleaf: diff failed (exit %s): %s" status (buffer-string))))
            (goto-char (point-min))
            (while (re-search-forward
                    "^\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)?\\([acd]\\)\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)?$"
                    nil t)
              (let* ((l1 (string-to-number (match-string 1)))
                     (l2 (if (match-string 2) (string-to-number (match-string 2)) l1))
                     (kind (match-string 3))
                     (r1 (string-to-number (match-string 4)))
                     (r2 (if (match-string 5) (string-to-number (match-string 5)) r1)))
                (push (list l1 (if (equal kind "a") 0 (1+ (- l2 l1)))
                            r1 (if (equal kind "d") 0 (1+ (- r2 r1))))
                      hunks)))))
      (delete-file old-file)
      (delete-file new-file))
    (nreverse hunks)))

(defun overleaf--line-starts (text)
  "Return a vector of the offsets at which each line of TEXT starts."
  (let ((starts (list 0)) (i 0))
    (while (setq i (string-search "\n" text i))
      (push (setq i (1+ i)) starts))
    (vconcat (nreverse starts))))

(defun overleaf--diff-ops (from to)
  "Return small sequential ops that turn the text FROM into TO, or nil.
Line hunks from diff are narrowed to the characters that changed."
  (let* ((hunks (ignore-errors (overleaf--line-hunks from to)))
         (old-starts (overleaf--line-starts from))
         (new-starts (overleaf--line-starts to))
         (range (lambda (starts text start count)
                  ;; With COUNT 0, START is the line before the empty range.
                  (let ((beg (if (zerop count)
                                 (if (< start (length starts)) (aref starts start) (length text))
                               (aref starts (1- start))))
                        (end-line (+ (if (zerop count) start (1- start)) count)))
                    (cons beg (if (< end-line (length starts)) (aref starts end-line) (length text))))))
         (ops nil))
    ;; Bottom-up, so each op leaves the positions of the next one intact.
    (pcase-dolist (`(,os ,oc ,ns ,nc) (reverse hunks))
      (pcase-let* ((`(,ob . ,oe) (funcall range old-starts from os oc))
                   (`(,nb . ,ne) (funcall range new-starts to ns nc))
                   (old (substring from ob oe))
                   (new (substring to nb ne))
                   (`(,prefix . ,suffix) (overleaf--common-affix-lengths old new))
                   (deleted (substring old prefix (- (length old) suffix)))
                   (inserted (substring new prefix (- (length new) suffix))))
        (unless (string-empty-p deleted)
          (push (list :p (+ ob prefix) :d deleted) ops))
        (unless (string-empty-p inserted)
          (push (list :p (+ ob prefix) :i inserted) ops))))
    (setq ops (nreverse ops))
    (cond ((equal from to) (list))
          ((and hunks (overleaf--replay-reproduces-p from ops to)) ops))))

(defun overleaf--merge3 (local ancestor remote)
  "Merge LOCAL and REMOTE, both derived from ANCESTOR, with diff3.
Return the merged text, or nil if the changes overlap or diff3 fails."
  (let ((files (mapcar (lambda (text)
                         (let ((file (make-temp-file "overleaf-merge"))
                               (coding-system-for-write 'utf-8-unix))
                           (write-region text nil file nil 'silent)
                           file))
                       (list local ancestor remote))))
    (unwind-protect
        (with-temp-buffer
          (let ((coding-system-for-read 'utf-8-unix))
            (and (eql 0 (ignore-errors (apply #'call-process "diff3" nil t nil "-m" files)))
                 (buffer-string))))
      (mapc #'delete-file files))))

(defun overleaf--ancestor-merge (local-text server-text)
  "Return LOCAL-TEXT merged into SERVER-TEXT using the saved ancestor, or nil.
Local text still equal to the ancestor just takes SERVER-TEXT."
  (when-let* ((file (overleaf--ancestor-file))
              ((file-exists-p file))
              (ancestor (with-temp-buffer
                          (let ((coding-system-for-read 'utf-8-unix))
                            (insert-file-contents file))
                          (buffer-string))))
    (if (equal local-text ancestor)
        server-text
      (overleaf--merge3 local-text ancestor server-text))))

(defun overleaf--ops-size (ops)
  "Return how many characters OPS insert and delete."
  (apply #'+ (mapcar (lambda (op) (length (or (plist-get op :i) (plist-get op :d) ""))) ops)))

(defun overleaf--merge-without-history (server-text version)
  "Merge pending edits into SERVER-TEXT, at VERSION, without missed updates.
The changes others made are the difference between the pending edits'
base and SERVER-TEXT; apply that underneath the pending edits like a
remote update.  The in-flight update reached the server if that makes
the difference smaller.  Return non-nil on success."
  (let* ((base overleaf--reconnect-base-text)
         (inflight (cl-mapcan (lambda (u) (copy-sequence (overleaf--update-edits u)))
                              overleaf--edits-in-flight))
         (without (overleaf--diff-ops base server-text))
         (with (and inflight
                    (let ((sent (ignore-errors (overleaf--apply-ops-to-text base inflight))))
                      (and sent (cons sent (overleaf--diff-ops sent server-text))))))
         (without-ok (or without (equal base server-text)))
         (with-ok (and with (or (cdr with) (equal (car with) server-text))))
         (reached (and with-ok
                       (or (not without-ok)
                           (< (overleaf--ops-size (cdr with)) (overleaf--ops-size without)))))
         (missed (if reached (cdr with) without))
         (missed-base (if reached (car with) base)))
    (when (or reached without-ok)
      (setq overleaf--edit-queue (if reached
                                     overleaf--edit-queue
                                   (append inflight overleaf--edit-queue))
            overleaf--edits-in-flight nil
            overleaf--buffer-before-edit-queue missed-base)
      (when missed
        (overleaf--apply-changes (overleaf--convert-op-positions missed missed-base t)
                                 version nil nil t))
      (equal (ignore-errors
               (overleaf--text-before-ops overleaf--edit-queue (overleaf--buffer-string)))
             server-text))))

(defun overleaf--parse-join-doc (message)
  "Parse the joinDoc acknowledgment MESSAGE.
Its arguments are [error, lines, version, ops, ranges].  Return a plist
with :lines, :version and :ops, or with :error; nil for other messages."
  (when-let* (((string-match "\\`6:::1\\+" message))
              (args (ignore-errors
                      (json-parse-string (substring message (match-end 0))
                                         :array-type 'list :object-type 'plist
                                         :null-object nil))))
    (let ((lines (nth 1 args)) (version (nth 2 args)))
      (cond ((car args) (list :error (car args)))
            ((and (listp lines) (seq-every-p #'stringp lines) (integerp version))
             (list :lines lines :version version :ops (nth 3 args)))))))

(defun overleaf--handle-initial-load (ws message)
  "Handle the initial document load message (ID 6)."
  (save-match-data
    ;; Type 6 also carries ordinary acknowledgments; only the joinDoc
    ;; one carries document lines and a version.
    (when-let* ((joined (overleaf--parse-join-doc message))
                ((or (not (plist-get joined :error))
                     (progn
                       (if overleaf--join-from-version
                           ;; The server no longer has the missed updates.
                           (progn
                             (setq-local overleaf--join-lost-history t)
                             (overleaf--send-join-doc ws))
                         (overleaf--warn "Could not join the document %s: %S.  If it was \
deleted or replaced on Overleaf, set `overleaf-document-id' to the new one."
                                         overleaf-document-id (plist-get joined :error))
                         (overleaf--connection-failed (current-buffer) overleaf--connection-token
                                                      "Disconnected: could not join the document."))
                       nil)))
                (version (1- (plist-get joined :version)))
                (overleaf--is-overleaf-change t))
      (progn
        (let ((hash (and (not (buffer-modified-p))
                         (save-restriction (widen) (buffer-hash)))))
          (setq-local buffer-read-only nil)
          (let* ((server-text (overleaf--decode-utf8 (string-join (plist-get joined :lines) "\n")))
                 (local-text (save-restriction
                               (widen)
                               (buffer-substring-no-properties (point-min) (point-max))))
                 ;; Rebase pending edits over the updates we missed, like
                 ;; any remote update; this needs no reload at all.
                 (caught-up (if overleaf--join-from-version
                                (overleaf--catch-up (plist-get joined :ops) server-text)
                              (and overleaf--join-lost-history
                                   overleaf--reconnect-base-text
                                   (overleaf--merge-without-history server-text version))))
                 ;; Otherwise replay pending edits whose replay onto
                 ;; SERVER-TEXT reproduces LOCAL-TEXT, or fall back to the
                 ;; backup and conflict path.
                 (auto-replay (and (not caught-up)
                                   (overleaf--reconnect-replay-ops server-text local-text)))
                 ;; A new download buffer has no local document to merge.
                 ;; An empty visited file or a reconnect can represent an
                 ;; intentional deletion, so those still need conflict checks.
                 (fresh-download (and (string-empty-p local-text)
                                      (not buffer-file-name)
                                      (not overleaf--reconnect-base-text)
                                      (not overleaf--reconnect-pending-ops)))
                 ;; A first open of a visited file: merge with the version
                 ;; last synced, and only prompt when the changes overlap.
                 (merged (and (not (or caught-up auto-replay fresh-download
                                       (string= local-text server-text)
                                       overleaf--reconnect-base-text))
                              (overleaf--ancestor-merge local-text server-text)))
                 (needs-merge (not (or caught-up fresh-download auto-replay merged
                                       (string= local-text server-text)))))
            (when needs-merge
              ;; Back up unconditionally before the destructive reset below:
              ;; `overleaf--resolve-conflicts' only writes the backup once the
              ;; user answers its (async) ediff prompt, so without this, a
              ;; declined or missed prompt would lose the local edits for good.
              (overleaf--message "Local changes differ from server, backed up to %s"
                                 (overleaf--save-local-backup local-text)))
            ;; The buffer is about to be torn down and rebuilt from
            ;; SERVER-TEXT, which makes any undo history recorded so far
            ;; meaningless (its entries reference positions in a buffer
            ;; that's about to stop existing).  Clear it *before* the
            ;; reset rather than after, so that if AUTO-REPLAY below
            ;; re-records the user's own pending edits, that fresh,
            ;; position-accurate entry survives and stays undoable.
            (overleaf--cancel-connection-attempt)
            (setq overleaf--reconnect-delay 1)
            (unless caught-up
              (setq buffer-undo-list nil
                    overleaf--undo-rebases nil
                    overleaf--last-change-type nil
                    overleaf--deletion-buffer ""
                    overleaf--edit-queue nil
                    overleaf--edits-in-flight nil
                    overleaf--history nil
                    overleaf--recent-updates nil)
              (overleaf--reset-buffer-to server-text))
            (setq-local overleaf--buffer-before-edit-queue server-text)
            (when (and merged (not (equal merged server-text)))
              ;; Send the merged local changes as ordinary edits.
              (let ((overleaf--is-overleaf-change nil)
                    (overleaf--receiving nil)
                    (target (current-buffer)))
                (with-temp-buffer
                  (insert merged)
                  (overleaf--sync-surgically (current-buffer) target))))
            (cond
             (auto-replay
              (setq-local overleaf--edit-queue (overleaf--apply-changes-internal auto-replay :record-undo))
              (overleaf--message "Reconnected; replaying %d pending edit(s)" (length overleaf--edit-queue)))
             (needs-merge
              (run-with-timer
               0 nil
               #'overleaf--resolve-conflicts
               (current-buffer) local-text)))
            (setq-local overleaf--reconnect-pending-ops nil
                        overleaf--reconnect-base-text nil
                        overleaf--join-from-version nil
                        overleaf--join-lost-history nil))

          (overleaf--set-version version)
          (setq-local overleaf--server-version (1+ version))
          (let ((early (sort (nreverse overleaf--early-updates)
                             (lambda (a b) (< (plist-get a :v) (plist-get b :v))))))
            (setq-local overleaf--early-updates nil)
            (dolist (update early)
              (when (>= (plist-get update :v) overleaf--server-version)
                (overleaf--apply-changes (plist-get update :op) (plist-get update :v)
                                         (plist-get update :lastV) nil t))))
          (overleaf--push-to-history version)
          (when overleaf--edit-queue
            (overleaf--flush-edit-queue (current-buffer)))

          ;; Copied from `fill-paragraph':
          ;; If we didn't change anything in the buffer (and the buffer
          ;; was previously unmodified), then flip the modification status
          ;; back to "unchanged".
          (when (and hash
                     (equal hash (save-restriction (widen) (buffer-hash))))
            (set-buffer-modified-p nil))))
      (run-with-idle-timer
       1 nil
       (lambda (buffer)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (overleaf--write-buffer-variables))))
       overleaf--buffer)
      (overleaf--update-modeline))))

(defun overleaf--handle-event (ws id message-raw)
  "Handle event messages with JSON payload (ID 5)."
  (when message-raw
    (when-let* ((message (json-parse-string message-raw :object-type 'plist :array-type 'list))
                (name (plist-get message :name)))
      (pcase name
        ("clientTracking.clientUpdated"
         (let ((args (car (plist-get message :args))))
           (overleaf--update-cursor
            (plist-get args :id)
            (plist-get args :name)
            (plist-get args :email)
            (plist-get args :row)
            (plist-get args :column))))
        ("clientTracking.clientDisconnected"
         (let ((id (car (plist-get message :args))))
           (overleaf--remove-cursor id)))
        ("connectionRejected"
         (if (equal (plist-get (car (plist-get message :args)) :code) "TooManyRequests")
             ;; Rate limited, e.g. after many reconnects: back off and retry.
             (progn
               (overleaf--cancel-connection-attempt)
               (overleaf--close-transport)
               (setq buffer-read-only nil)
               (overleaf--schedule-reconnect))
           (overleaf--warn "Connection error: %S" (plist-get message :args))
           (overleaf-disconnect)))
        ("otUpdateError"
         (overleaf--debug "-------- Update ERROR")
         (overleaf--warn "Update error %S" (car (plist-get message :args)))
         (overleaf-connect))
        ("joinProjectResponse"
         (setq-local overleaf--user-id
                     (plist-get
                      (car (plist-get message :args))
                      :publicId))
         (unwind-protect
             (unless overleaf-document-id
               ;; User input has no network deadline.  Start a fresh download
               ;; watchdog after selection, if this socket still owns the buffer.
               (when (timerp overleaf--connection-timeout)
                 (cancel-timer overleaf--connection-timeout))
               (setq overleaf--connection-timeout nil)
               (let* ((root
                       (overleaf--pget
                        (car (plist-get message :args))
                        :project
                        :rootFolder 0))
                      (collection
                       (overleaf--get-files root)))
                 (setq-local overleaf-document-id
                             (overleaf--completing-read
                              "Select file: "
                              collection))))

           (when (eq ws overleaf--websocket)
             (if overleaf-document-id
                 (progn
                   (when overleaf--connection-token
                     (when (timerp overleaf--connection-timeout)
                       (cancel-timer overleaf--connection-timeout))
                     (setq overleaf--connection-timeout
                           (run-with-timer 30 nil #'overleaf--connection-failed
                                           (current-buffer) overleaf--connection-token)))
                   (overleaf--send-join-doc ws overleaf--reconnect-version))
               (overleaf--warn "Invalid document id %S" overleaf-document-id)
               (overleaf-disconnect)))))
        ("serverPing"
         (overleaf--debug "Received Ping -> PONG")
         (let ((res (concat id ":::" (json-encode `(:name "clientPong" :args ,(plist-get message :args))))))
           (websocket-send-text ws res)))
        ("otUpdateApplied"
         (let* ((args (car (plist-get message :args)))
                (doc (plist-get args :doc)))
           (if (and doc overleaf-document-id (not (string= doc overleaf-document-id)))
               (overleaf--debug "%S Ignoring update for unrelated document %S" (buffer-name) doc)
             (let ((last-version (plist-get args :lastV))
                   (version (plist-get args :v))
                   (hash (plist-get args :hash))
                   (overleaf--is-overleaf-change t)
                   (edits (plist-get args :op)))
               (overleaf--debug "%S Got update with version %s->%s (buffer version %s) %S" (buffer-name) last-version version overleaf--doc-version message)
               (cond
                ;; Not joined yet: the document is loading.  Keep remote
                ;; updates; those newer than the snapshot apply afterwards.
                ((< overleaf--doc-version -1)
                 (when (plist-member args :op)
                   (push args overleaf--early-updates)))
                ;; Already part of the text, e.g. sent before the snapshot.
                ((and (plist-member args :op) (integerp version)
                      overleaf--server-version (< version overleaf--server-version))
                 (overleaf--debug "Ignoring update %s already applied" version))
                (t
                 (overleaf--apply-changes edits version last-version hash
                                          (plist-member args :op))))))
           (overleaf--send-position-update)))))))

(defun overleaf--parse-message (ws message)
  "Parse a Socket.IO MESSAGE without splitting delimiters inside its payload."
  (with-current-buffer overleaf--buffer
    (setq-local overleaf--receiving t)
    (unwind-protect
        (cond
         ((equal message "2::") (overleaf--handle-pong ws))
         ((string-match "\\`\\([0-9]+\\):[^:]*:[^:]*:" message)
          (let ((id (match-string 1 message))
                (payload (substring message (match-end 0))))
            (pcase id
              ("6" (overleaf--handle-initial-load ws message))
              ("5" (overleaf--handle-event ws id payload))))))
      (setq-local overleaf--receiving nil))))

(defun overleaf--get-files (folder &optional parent)
  "Recursively parse overleafs FOLDER structure to list all documents.

Optionally a PARENT prefix string may be provided."
  (let* ((docs
          (plist-get folder :docs))
         (folders
          (plist-get folder :folders))
         (name (let ((tmpname (plist-get folder :name)))
                 (if (string= tmpname "rootFolder")
                     ""
                   tmpname)))
         (parent (concat (or parent "") name "/")))
    (apply #'nconc
           (mapcar
            (lambda (file)
              `(:fields (,(concat parent  (plist-get file :name))) :data ,(plist-get file :_id)))
            docs)
           (mapcar
            (lambda (folder)
              (overleaf--get-files folder parent))
            folders))))

(defconst overleaf--astral-regexp "[\U00010000-\U0010FFFF]"
  "Match characters that take two UTF-16 code units.
Overleaf measures lengths and positions in UTF-16 code units, Emacs in
characters.")

(defun overleaf--astral-count (beg end)
  "Return the number of characters between BEG and END taking two UTF-16 units."
  (save-excursion
    (goto-char beg)
    (let ((count 0))
      (while (re-search-forward overleaf--astral-regexp end t)
        (cl-incf count))
      count)))

(defun overleaf--replace-astral (begin end)
  "Replace characters outside the BMP between BEGIN and END as Overleaf does.
Overleaf's server turns each UTF-16 surrogate of an insertion into
U+FFFD, so every such character becomes two.  Return the new END."
  (let ((pt (copy-marker (point) t))
        (end (copy-marker end t))
        (count 0))
    (goto-char begin)
    (while (re-search-forward overleaf--astral-regexp end t)
      (replace-match "��" t t)
      (cl-incf count))
    (goto-char pt)
    (when (> count 0)
      (overleaf--message "Overleaf does not support characters outside the BMP; replaced %d with ��" count))
    (prog1 (marker-position end)
      (set-marker pt nil)
      (set-marker end nil))))

(defun overleaf--normalize-newlines (begin end)
  "Turn carriage returns between BEGIN and END into newlines.
Overleaf stores a document as lines split at \\r\\n, \\r and \\n, so a
carriage return would make the stored text differ from the live one and
every client would report the document out of sync.  Return the new END."
  (let ((pt (copy-marker (point) t))
        (end (copy-marker end t)))
    (goto-char begin)
    (while (re-search-forward "\r\n?" end t)
      (replace-match "\n" t t))
    (goto-char pt)
    (prog1 (marker-position end)
      (set-marker pt nil)
      (set-marker end nil))))

(defun overleaf--utf16-length (text)
  "Return the length of TEXT in UTF-16 code units."
  (with-temp-buffer
    (insert text)
    (+ (length text) (overleaf--astral-count (point-min) (point-max)))))

(defun overleaf--utf16-to-char-offset (offset)
  "Return the 0-based character offset of UTF-16 OFFSET in the current buffer."
  (save-excursion
    (goto-char (point-min))
    (let ((extra 0))
      (while (and (re-search-forward overleaf--astral-regexp nil t)
                  (< (+ (1- (match-beginning 0)) extra) offset))
        (cl-incf extra))
      (- offset extra))))

(defun overleaf--ops-need-utf16-p (ops text)
  "Return non-nil if OPS or TEXT contain characters outside the BMP."
  (or (string-match-p overleaf--astral-regexp text)
      (seq-some (lambda (op)
                  (string-match-p overleaf--astral-regexp
                                  (or (plist-get op :i) (plist-get op :d) "")))
                ops)))

(defun overleaf--text-after-ops (text ops)
  "Return TEXT with the sequential OPS applied, or nil if one does not fit.
Unlike `overleaf--apply-ops-to-text', a deletion must match exactly, as
on the server."
  (with-temp-buffer
    (insert text)
    (catch 'mismatch
      (dolist (op ops (buffer-string))
        (let* ((p (1+ (plist-get op :p)))
               (d (plist-get op :d))
               (end (+ p (length d))))
          (unless (<= 1 p end (point-max)) (throw 'mismatch nil))
          (goto-char p)
          (cond ((not d) (insert (plist-get op :i)))
                ((equal d (buffer-substring-no-properties p end)) (delete-region p end))
                (t (throw 'mismatch nil))))))))

(defun overleaf--check-edit-queue ()
  "Make the edit queue turn `overleaf--buffer-before-edit-queue' into the buffer.
The change hooks can misread a change, for instance when
`combine-change-calls' reports a smaller region than was changed, or
miss one made with modification hooks inhibited.  A queue that does
not reproduce the buffer is replaced by the difference."
  (let ((base overleaf--buffer-before-edit-queue)
        (text (overleaf--buffer-string))
        (target (current-buffer)))
    (unless (equal (overleaf--text-after-ops base overleaf--edit-queue) text)
      (overleaf--debug "Edit queue %S does not reproduce the buffer; sending the difference"
                       overleaf--edit-queue)
      (let* ((ops (mapcar
                   (lambda (op)
                     (if-let* ((i (plist-get op :i)))
                         (list :p (plist-get op :p)
                               :i (replace-regexp-in-string overleaf--astral-regexp "��" i t t))
                       op))
                   (cond ((equal base text) nil)
                         ((overleaf--diff-ops base text))
                         ((string-empty-p base) `((:p 0 :i ,text)))
                         ((string-empty-p text) `((:p 0 :d ,base)))
                         (t `((:p 0 :d ,base) (:p 0 :i ,text))))))
             (sent (overleaf--text-after-ops base ops)))
        ;; Overleaf replaces characters outside the BMP in insertions.
        (unless (equal sent text)
          (let ((overleaf--is-overleaf-change t))
            (with-temp-buffer
              (insert sent)
              (overleaf--sync-surgically (current-buffer) target))))
        (setq overleaf--edit-queue ops)))))

(defun overleaf--text-before-ops (ops text)
  "Return the text that sequential OPS turned into TEXT."
  (with-temp-buffer
    (insert text)
    (dolist (op (reverse ops))
      (goto-char (1+ (plist-get op :p)))
      (when-let* ((i (plist-get op :i))) (delete-char (length i)))
      (when-let* ((d (plist-get op :d))) (insert d)))
    (buffer-string)))

(defun overleaf--convert-op-positions (ops base to-utf16)
  "Return copies of sequential OPS with ``:p`` converted between units.

Args:
    ops: Operations applying in sequence to ``base``.
    base: The text the first operation applies to.
    to-utf16: Non-nil converts character offsets to UTF-16 offsets,
        nil converts UTF-16 offsets to character offsets."
  (with-temp-buffer
    (insert base)
    (mapcar
     (lambda (op)
       (let* ((p (plist-get op :p))
              (char-p (if to-utf16 p (overleaf--utf16-to-char-offset p)))
              (new (copy-sequence op)))
         (plist-put new :p (if to-utf16
                               (+ p (overleaf--astral-count (point-min) (1+ p)))
                             char-p))
         (goto-char (1+ char-p))
         (when-let* ((d (plist-get op :d))) (delete-char (length d)))
         (when-let* ((i (plist-get op :i))) (insert i))
         new))
     ops)))

(defun overleaf--ops-to-utf16 (ops text)
  "Convert OPS, which turned some base text into TEXT, to UTF-16 positions."
  (if (overleaf--ops-need-utf16-p ops text)
      (overleaf--convert-op-positions ops (overleaf--text-before-ops ops text) t)
    ops))

(defun overleaf--remote-ops-to-chars (ops)
  "Convert remote OPS from UTF-16 to character positions.
OPS apply to the server's text, i.e. the buffer without the in-flight
and queued local edits."
  (let ((local (append (cl-mapcan (lambda (u) (copy-sequence (overleaf--update-edits u)))
                                  overleaf--edits-in-flight)
                       overleaf--edit-queue))
        (text (overleaf--buffer-string)))
    (if (overleaf--ops-need-utf16-p (append ops local) text)
        (overleaf--convert-op-positions ops (overleaf--text-before-ops local text) nil)
      ops)))

(defun overleaf--hash (text)
  "Return the hash of TEXT as Overleaf's server computes it."
  (secure-hash 'sha1 (format "blob %i\x00%s" (overleaf--utf16-length text) text)))

(defun overleaf--get-hash ()
  "Get the hash of the overleaf buffer, as computed by Overleaf's server."
  (with-current-buffer overleaf--buffer
    (overleaf--hash (overleaf--buffer-string))))

(defun overleaf--push-to-history (version &optional buffer-string)
  "Push the buffer to the version history.
Push the contents of the buffer or BUFFER-STRING of VERSION to the local
overleaf version history."
  (when (and version overleaf--buffer)
    (with-current-buffer overleaf--buffer
      (setq-local overleaf--history
                  (overleaf--splice-into overleaf--history version
                                         (or buffer-string (overleaf--buffer-string)) t))
      (setq-local overleaf--history
                  (overleaf--truncate
                   overleaf--history
                   overleaf-history-buffer-length))
      (when overleaf-auto-save
        (save-buffer)))))

(defun overleaf--push-to-recent-updates (update)
  "Splice the UPDATE of type `overleaf--update' into `overleaf--recent-updates'."
  (let ((from-version (overleaf--update-from-version update))
        (to-version (overleaf--update-to-version update)))
    (when (and from-version to-version overleaf--buffer)
      (with-current-buffer overleaf--buffer
        (setq-local overleaf--recent-updates
                    (overleaf--splice-into
                     overleaf--recent-updates from-version (cons to-version update)
                     t))
        (setq-local overleaf--recent-updates
                    (overleaf--truncate
                     overleaf--recent-updates overleaf-update-buffer-length))))))

(defun overleaf--send-position-update ()
  "Send a position tracking update to overleaf."
  (with-current-buffer overleaf--buffer
    (when (overleaf--connected-p)
      (save-restriction
        (widen)
        (websocket-send-text
         overleaf--websocket
         (format
          "5:::{\"name\":\"clientTracking.updatePosition\",\"args\":[{\"row\":%i,\"column\":%i,\"doc_id\":\"%s\"}]}"
          (1- (line-number-at-pos)) (- (point) (line-beginning-position)) overleaf-document-id))))))

(defun overleaf--move-position (pos changes &optional stick-left)
  "Move buffer position POS over CHANGES.
CHANGES are (START LENGTH INSERTP), non-overlapping and highest START
first.  With STICK-LEFT, POS stays before text inserted right at it."
  (dolist (change changes pos)
    (pcase-let ((`(,start ,len ,insertp) change))
      (setq pos (cond (insertp (if (or (> pos start) (and (= pos start) (not stick-left)))
                                   (+ pos len)
                                 pos))
                      ((<= pos start) pos)
                      ((<= pos (+ start len)) start)
                      (t (- pos len)))))))

(defun overleaf--move-range (beg end changes)
  "Move the text between BEG and END over CHANGES, highest piece first.
Text inserted inside it splits it, so its pieces exclude that text."
  (let ((pieces (list (cons beg end))))
    (dolist (change changes pieces)
      (let ((start (car change)) (len (cadr change)) (insertp (caddr change))
            (next nil))
        (dolist (piece pieces)
          (let ((b (car piece)) (e (cdr piece)))
            (if (and insertp (< b start e))
                (progn (push (cons (+ start len) (+ e len)) next)
                       (push (cons b start) next))
              (let ((b (overleaf--move-position b (list change)))
                    (e (overleaf--move-position e (list change) t)))
                (when (< b e) (push (cons b e) next))))))
        (setq pieces (nreverse next))))))

(defun overleaf--changes-before-entry (changes entry)
  "Express CHANGES in the buffer as it was before the undo ENTRY's change."
  (cond
   ;; ENTRY inserted [BEG, END); before it, that text did not exist.
   ((and (consp entry) (integerp (car entry)) (integerp (cdr entry)))
    (let ((beg (car entry)) (end (cdr entry)) (out nil))
      (dolist (change changes (nreverse out))
        (let* ((start (car change)) (len (cadr change)) (insertp (caddr change))
               (s (cond ((<= start beg) start) ((>= start end) (- start (- end beg))) (t beg))))
          (if insertp
              (push (list s len t) out)
            (let* ((e (+ start len))
                   (e (cond ((<= e beg) e) ((>= e end) (- e (- end beg))) (t beg))))
              (when (> e s) (push (list s (- e s) nil) out))))))))
   ;; ENTRY deleted TEXT at POS; before it, TEXT was there.
   ((and (consp entry) (stringp (car entry)) (integerp (cdr entry)))
    (let ((pos (abs (cdr entry))) (n (length (car entry))) (out nil))
      (dolist (change changes (nreverse out))
        (let ((start (car change)) (len (cadr change)) (insertp (caddr change)))
          (cond ((<= (+ start (if insertp 0 len)) pos) (push change out))
                ((> start pos) (push (list (+ start n) len insertp) out))
                ;; A deletion around POS leaves TEXT alone.
                (t (push (list (+ pos n) (- (+ start len) pos) nil) out)
                   (push (list start (- pos start) nil) out)))))))
   (t changes)))

(defun overleaf--rebase-undo-list (entries changes)
  "Return undo ENTRIES moved over CHANGES made after all of them.
See `overleaf--move-position' for CHANGES.  Each entry's positions refer
to the buffer after its own change, so CHANGES are carried down the
list into each older entry's buffer."
  (let ((out nil))
    (while (and (consp entries) changes)
      (let ((entry (car entries)))
        (setq entries (cdr entries))
        (cond
         ((integerp entry) (push (overleaf--move-position entry changes) out))
         ((not (consp entry)) (push entry out))
         ((and (integerp (car entry)) (integerp (cdr entry)))
          ;; Highest piece first, so undoing one leaves the others in place.
          (dolist (piece (overleaf--move-range (car entry) (cdr entry) changes))
            (push piece out)))
         ((and (stringp (car entry)) (integerp (cdr entry)))
          (let* ((pos (cdr entry))
                 (moved (overleaf--move-position (abs pos) changes)))
            (push (cons (car entry) (if (< pos 0) (- moved) moved)) out)))
         ((and (null (car entry)) (consp (cdr entry)) (consp (cddr entry))
               (consp (cdddr entry)) (integerp (car (cdddr entry)))
               (integerp (cdr (cdddr entry))))
          (pcase-let ((`(nil ,prop ,val ,beg . ,end) entry))
            (pcase-dolist (`(,b . ,e) (overleaf--move-range beg end changes))
              (push `(nil ,prop ,val ,b . ,e) out))))
         (t (push entry out)))
        (setq changes (overleaf--changes-before-entry changes entry))))
    (nconc (nreverse out) entries)))

(defun overleaf--forget-remote-change (record-undo undo-before start length insertp)
  "Restore the undo list UNDO-BEFORE after a remote change.
The change inserted (if INSERTP) or deleted LENGTH characters at START.
Moving the older undo entries over it waits until Emacs is idle or an
undo command runs.  With RECORD-UNDO, keep the change's own undo entries."
  (unless (or record-undo (eq buffer-undo-list t) (eq undo-before t))
    (setq buffer-undo-list undo-before)
    (push (cons undo-before (list start length insertp)) overleaf--undo-rebases)
    (unless overleaf--undo-rebase-timer
      (setq overleaf--undo-rebase-timer
            (run-with-idle-timer 0.5 nil #'overleaf--rebase-undo-history (current-buffer))))))

(defun overleaf--find-undo-tail (tail)
  "Return (PREVIOUS . CELL) for TAIL in `buffer-undo-list', or nil.
Typing may have dropped TAIL itself if it was a boundary; then its rest
counts."
  (let ((prev nil) (cell buffer-undo-list)
        (fallback (and (consp tail) (null (car tail)) (cdr tail))))
    (while (and cell (not (eq cell tail)) (not (and fallback (eq cell fallback))))
      (setq prev cell cell (cdr cell)))
    (and (or (eq cell tail) (and fallback (eq cell fallback)))
         (cons prev cell))))

(defun overleaf--rebase-undo-history (&optional buffer)
  "Move the undo entries in BUFFER over the remote changes made since."
  (when (buffer-live-p (or buffer (current-buffer)))
    (with-current-buffer (or buffer (current-buffer))
      (when (timerp overleaf--undo-rebase-timer)
        (cancel-timer overleaf--undo-rebase-timer))
      (setq overleaf--undo-rebase-timer nil)
      (let ((pending (reverse overleaf--undo-rebases)))
        (setq overleaf--undo-rebases nil)
        (while (and pending (listp buffer-undo-list))
          (pcase-let* ((`(,tail . ,change) (pop pending))
                       (found (overleaf--find-undo-tail tail)))
            (when found
              (let ((rebased (overleaf--rebase-undo-list (cdr found) (list change))))
                (if (car found)
                    (setcdr (car found) rebased)
                  (setq buffer-undo-list rebased))
                ;; Later changes made on this same list now sit on top of
                ;; its rebased copy.
                (dolist (later pending)
                  (when (eq (car later) tail)
                    (setcar later rebased)))))))))))

(defun overleaf--rebase-undo-before-command ()
  "Bring the undo history up to date before an undo command runs."
  (when (and overleaf--undo-rebases (symbolp this-command)
             (string-match-p "undo" (symbol-name this-command)))
    (overleaf--rebase-undo-history)))

(defun overleaf--apply-changes-internal (edits &optional record-undo)
  "Parse the edit list EDITS and apply them to the buffer.

Returns the edits as applied.  This is required because deletions might
no longer be possible, or will occur at a different location.  If CONTEXT
is provided use the context to fine tune where the edit is applied.

Unless RECORD-UNDO is non-nil, undo entries for EDITS are discarded:
EDITS then represents a remote change the user never made, and
leaving it in the undo history would mean `undo' could do something
the user didn't ask for.  Pass RECORD-UNDO when EDITS are instead a
replay of the user's own not-yet-sent edits (e.g. after a reconnect or
a local-queue rewind), so those remain undoable.

Signals an error if an op's position is out of range, or if a
deletion's target text can no longer be found anywhere in the buffer
even via the fuzzy fallback -- in both cases our model of the document
has desynced from its actual contents, and continuing to apply further
ops (whose positions assume this one succeeded) would silently
corrupt the buffer rather than surface the problem."
  (let ((overleaf--is-overleaf-change t)
        (new-edits nil))
    (save-restriction
      (widen)
      (dolist (op edits)
        (let ((pos (1+ (plist-get op :p)))
              (undo-before buffer-undo-list))
          (unless (<= 1 pos (1+ (buffer-size)))
            (error "Overleaf: edit position %d out of range (buffer size %d)"
                   (plist-get op :p) (buffer-size)))
          (goto-char pos)
          (if-let* ((insert (plist-get op :i)))
              (progn
                (insert insert)
                (overleaf--forget-remote-change record-undo undo-before pos (length insert) t)
                (push `(:p ,(1- pos) :i ,insert) new-edits))

            (if-let* ((delete (plist-get op :d)))
                (let ((len (length delete)))
                  (if (and (<= (+ pos len) (1+ (buffer-size)))
                           (string= (buffer-substring-no-properties pos (+ pos len)) delete))
                      (progn
                        (delete-region pos (+ pos len))
                        (overleaf--forget-remote-change record-undo undo-before pos len nil)
                        (push `(:p ,(1- pos) :d ,delete) new-edits))
                    (overleaf--debug "Fuzzy deletion fallback for '%s' at %d" delete pos)
                    (save-match-data
                      (if (re-search-forward (regexp-quote delete) nil t)
                          (progn
                            (let ((delete-loc (1- (- (point) (length delete)))))
                              (replace-match "")
                              (overleaf--forget-remote-change
                               record-undo undo-before (1+ delete-loc) (length delete) nil)
                              (push `(:p ,delete-loc :d ,delete) new-edits)))
                        (error "Overleaf: could not locate text to delete: %S" delete))))))))))
    (nreverse new-edits)))

(defun overleaf--verify-buffer (hash &optional text)
  "Verify that TEXT, by default the buffer's, has the hash HASH.
Re-connect if this is not the case."
  (overleaf--debug "Verify")
  (when (and hash
             (not (string= (overleaf--hash (or text (overleaf--buffer-string))) hash)))
    (overleaf--debug "%s" (overleaf--buffer-string))
    (overleaf--warn "Hash mismatch... reconnecting")
    (setq-local buffer-read-only t)
    (overleaf-connect)))

(defun overleaf--transform-component (op other side)
  "Transform OP against concurrent OTHER; SIDE resolves equal-position inserts.
Return a list: an overlapping deletion can split or disappear.  Inputs
are never mutated.  SIDE is `left' when OP wins an insertion tie."
  (let* ((p (plist-get op :p)) (q (plist-get other :p))
         (i (plist-get op :i)) (d (plist-get op :d))
         (oi (plist-get other :i)) (od (plist-get other :d)))
    (cond
     ((not (or oi od)) (list (copy-sequence op)))
     ((not (or i d))
      (let ((copy (copy-sequence op)))
        (plist-put copy :p (1- (overleaf--transform-point (1+ p) (list other))))
        (list copy)))
     (i
      (list
       (list :p (if oi
                    (if (or (< q p) (and (= q p) (eq side 'right)))
                        (+ p (length oi)) p)
                  (- p (min (length od) (max 0 (- p q)))))
             :i i)))
     (oi
      (cond
       ((<= q p) (list (list :p (+ p (length oi)) :d d)))
       ((>= q (+ p (length d))) (list (copy-sequence op)))
       (t (list (list :p p :d (substring d 0 (- q p)))
                (list :p (+ p (length oi)) :d (substring d (- q p)))))))
     (t
      (let* ((end (+ p (length d))) (other-end (+ q (length od)))
             (start-overlap (max p q)) (end-overlap (min end other-end)))
        (when (< start-overlap end-overlap)
          (unless (equal (substring d (- start-overlap p) (- end-overlap p))
                         (substring od (- start-overlap q) (- end-overlap q)))
            (error "Overleaf: concurrent deletions disagree about shared text")))
        (let ((remaining (concat (substring d 0 (min (length d) (max 0 (- q p))))
                                 (substring d (min (length d) (max 0 (- other-end p)))))))
          (unless (string-empty-p remaining)
            (list (list :p (- p (min (length od) (max 0 (- p q))))
                        :d remaining)))))))))

(defun overleaf--transform-pair (left right)
  "Return (LEFT-AFTER-RIGHT RIGHT-AFTER-LEFT) for sequential text operations.
LEFT wins equal-position insertion ties.  Transform both paths from their
common base, including split deletions, without mutating either input."
  (let ((left (mapcar #'copy-sequence left))
        (right-result nil))
    (dolist (r right)
      (let ((rs (list (copy-sequence r))) (ls left) (next-left nil))
        (while ls
          (cond
           ((null rs)
            (setq next-left (nconc next-left ls) ls nil))
           ((null (cdr rs))
            (let ((l (pop ls)) (r1 (car rs)))
              (setq next-left
                    (nconc next-left (overleaf--transform-component l r1 'left)))
              (setq rs (overleaf--transform-component r1 l 'right))))
           (t
            (pcase-let ((`(,new-left ,new-right) (overleaf--transform-pair ls rs)))
              (setq next-left (nconc next-left new-left)
                    rs new-right ls nil)))))
        (setq left next-left right-result (nconc right-result rs))))
    (list left right-result)))

(defun overleaf--transform-edits (edits history-edits)
  "Rebase EDITS onto HISTORY-EDITS using Overleaf's client-left tie rule."
  (car (overleaf--transform-pair edits history-edits)))

(defun overleaf--transform-point (pos edits)
  "Move 1-based POS through sequential EDITS, following inserted text."
  (let ((p (1- pos)))
    (dolist (op edits)
      (let ((q (plist-get op :p)) (i (plist-get op :i)) (d (plist-get op :d)))
        (setq p (if i
                    (if (<= q p) (+ p (length i)) p)
                  (- p (min (length d) (max 0 (- p q))))))))
    (1+ p)))

(defun overleaf--apply-changes (edits version last-version hash &optional remote-p)
  "Apply change EDITS  from version LAST-VERSION to VERSION to have the hash HASH.

If there are some updates to the buffer that haven't yet been
acknowledged by overleaf or even haven't yet been sent we have to replay
them on top of the changes received from overleaf in the meantime.
REMOTE-P distinguishes a remote empty operation from our own acknowledgment."
  (overleaf--debug "VERSION: %S -> %S Current: %S Edits: %S In flight: %S" last-version version overleaf--doc-version edits overleaf--edits-in-flight)
  (overleaf-queue-pending-edit)
  (overleaf--check-edit-queue)
  (setq edits (overleaf--remote-ops-to-chars edits))
  (let ((overleaf--is-overleaf-change t))
    (if (and overleaf--edits-in-flight (not edits) (not remote-p))
        (progn
          (let ((update (pop overleaf--edits-in-flight)))
            (overleaf--debug "%S ACK received for version %s (expected %s)"
                             (buffer-name) version (overleaf--update-to-version update))
            (setf (overleaf--update-to-version update) version)
            (setf (overleaf--update-from-version update) (1- version))
            (overleaf--push-to-recent-updates update)
            (overleaf--push-to-history version (overleaf--buffer-string))
            (overleaf--set-version version)
            (setq-local overleaf--server-version (1+ version))
            ;; Edits made meanwhile were held back; send them now
            ;; rather than at the next idle period.
            (when (or overleaf--edit-queue overleaf--last-change-type)
              (run-at-time 0 nil
                           (lambda (buffer)
                             (when (buffer-live-p buffer)
                               (overleaf--flush-edit-queue buffer)))
                           (current-buffer)))))

      (when (or edits remote-p)
        ;; Track the point exactly through every buffer mutation below
        ;; (using the edits as *actually* applied, not just their nominal
        ;; positions) instead of re-finding it via a text search, which
        ;; can snap to the wrong spot when the text around point isn't
        ;; unique (e.g. repeated LaTeX boilerplate).
        (with-current-buffer overleaf--buffer
          (let ((original-point (point)))
            ;; Any failure while applying/replaying edits below means our
            ;; model of the document has desynced from its real contents
            ;; (see the errors `overleaf--apply-changes-internal' can
            ;; signal) -- treat that like a hash mismatch: stop editing
            ;; and reconnect to resync, rather than risk silently
            ;; corrupting the buffer by pressing on with bookkeeping
            ;; built on top of a partially-applied, inconsistent state.
            (condition-case err
                (let ((saved-point original-point))
                  ;; Overleaf transforms incoming client ops on the left,
                  ;; so pending local edits win insertion ties.  Rebase the
                  ;; remote edits over each in-flight update and then over
                  ;; the queue, all of which are already in the buffer, and
                  ;; rebase those local edits over the remote ones in turn.
                  (dolist (update overleaf--edits-in-flight)
                    (pcase-let ((`(,local ,remote)
                                 (overleaf--transform-pair
                                  (overleaf--update-edits update) edits)))
                      (setq edits remote)
                      (setf (overleaf--update-edits update) local)))
                  (let* ((base (and overleaf--edit-queue
                                    (or (overleaf--text-after-ops
                                         overleaf--buffer-before-edit-queue edits)
                                        (error "Overleaf: remote edits do not fit the document"))))
                         (applied (progn
                                    (when overleaf--edit-queue
                                      (pcase-let ((`(,local ,remote)
                                                   (overleaf--transform-pair overleaf--edit-queue edits)))
                                        (setq edits remote
                                              overleaf--edit-queue local)))
                                    (overleaf--apply-changes-internal edits)))
                         (base (or base (overleaf--buffer-string))))
                    (setq saved-point (overleaf--transform-point saved-point applied))
                    (overleaf--set-version version)
                    (setq-local overleaf--server-version (1+ version))
                    ;; Overleaf forwards the sender's hash unchanged even
                    ;; when its server rebases the operation.  Such a hash
                    ;; describes the sender's old branch, not this document.
                    ;; Only contiguous, untransformed updates are comparable.
                    (when (and hash (not overleaf--edits-in-flight)
                               (integerp last-version)
                               (= last-version (1- version)))
                      (overleaf--verify-buffer hash base))
                    (overleaf--push-to-history version base)
                    (overleaf--push-to-recent-updates
                     (make-overleaf--update
                      :edits edits
                      :from-version (1- version) ;; we updated it so that there's no jump
                      :to-version version
                      :buffer ""))
                    (dolist (update overleaf--edits-in-flight)
                      (setf (overleaf--update-buffer update) base))
                    (if overleaf--edit-queue
                        (setq overleaf--buffer-before-edit-queue base)
                      (overleaf--reset-edit-queue)))

                  (goto-char saved-point))
              (error
               (overleaf--warn "Could not apply update, buffer desynced: %s" (error-message-string err))
               (goto-char (min original-point (point-max)))
               (setq-local buffer-read-only t)
               (overleaf-connect)))))))

    (overleaf--update-modeline)))

;;;; Misc

;;;###autoload
(defun overleaf-id-p (id)
  "Return t if ID is an overleaf project/document id."
  (string-match-p "^[a-z0-9]+$" (format "%s" id)))

(defun overleaf--pget (plist &rest keys)
  "Recursively find KEYS in PLIST."
  (while keys
    (let ((key (pop keys)))
      (if (integerp key)
          (setq plist (nth key plist))
        (setq plist (plist-get plist key)))))
  plist)

(defun overleaf--completing-read (prompt collection &optional padding)
  "Perform a completing read with PROMPT.

The COLLECTION contains row of the form `(:fields ([string 1] \...)
:data [data] [optional: :propertize [arguments to propeRTIZE-string]] )'
where the fields are displayed as columns of the table separated by
PADDING (2 characters by default)."
  (let* ((num-fields (1- (length (plist-get (car collection) :fields))))
         (padding (or padding 2))
         (field-widths
          (mapcar
           (lambda (field)
             (apply #'max
                    (mapcar
                     (lambda (row)
                       (length (nth field (plist-get row :fields))))
                     collection)))
           (number-sequence 0 num-fields)))
         (format-string
          (apply #'concat
                 (mapcar (lambda (width)
                           (format "%%-%is" (+ padding width)))
                         field-widths)))
         (final-collection
          (cl-loop for row in collection
                   collect `(,(let ((str (apply #'format format-string (plist-get row :fields))))
                                (if-let* ((args (plist-get row :propertize)))
                                    (apply #'propertize str args)
                                  str))
                             ,(plist-get row :data)))))
    (car (cdr
          (assoc
           (completing-read prompt
                            final-collection
                            nil t)
           final-collection)))))

(defun overleaf--set-version (vers)
  "Set the buffer version to VERS."
  (overleaf--debug "Setting buffer version to %s" vers)
  (setq-local overleaf--doc-version vers))

(defun overleaf--write-buffer-variables ()
  "Write the current buffer-local variables to the buffer."
  (when (and (overleaf--connected-p) (not overleaf-workspace-root))
    (let ((overleaf--is-overleaf-change nil)
          (track-changes overleaf-track-changes))
      (save-excursion
        (save-restriction
          (setq-local overleaf-track-changes nil)
          (add-file-local-variable 'overleaf-document-id overleaf-document-id)
          (add-file-local-variable 'overleaf-project-id overleaf-project-id)
          (add-file-local-variable 'overleaf-track-changes track-changes)
          (add-file-local-variable 'overleaf-auto-save overleaf-auto-save)
          (add-file-local-variable 'overleaf-url overleaf-url)))
      (overleaf--flush-edit-queue (current-buffer))
      (setq-local overleaf-track-changes track-changes))))

(defun overleaf--save-buffer ()
  "Safely save the buffer."
  (let ((overleaf--is-overleaf-change t))
    (setq-local buffer-read-only t)
    (save-buffer)
    (setq-local buffer-read-only nil)))

(defun overleaf--splice-into (list vers content &optional unique)
  "Splice a new element CONTENT into a an alist LIST sorted by VERS.
If unique is t the element with key VERS will be overwritten."
  (let ((head-vers (car (car list))))
    (if (or (not head-vers) (< vers head-vers))
        `((,vers . ,content) ,@list)
      (if (and unique (= vers head-vers))
          `((,vers . ,content) ,@(cdr list))
        `(,(car list) ,@(overleaf--splice-into (cdr list) vers content unique))))))

(defun overleaf--truncate (list max-length)
  "Remove the first elements from LIST to make it MAX-LENGTH long."
  (nthcdr (max 0 (- (length list) max-length)) list))

(defun overleaf--url ()
  "Return a sanitized version of the url without trailing slash."
  (string-trim (string-trim (or overleaf-url overleaf-default-url)) "" "/"))

(defun overleaf--cookie-domains ()
  "Return the domains for which the cookies will be valid.
The value is computed from the current value of `overleaf-url'."
  (let ((domain-parts (string-split (replace-regexp-in-string ".*?://" "" (overleaf--url)) "\\.")))
    (mapcar (lambda (num-parts)
              (string-join (last domain-parts num-parts) ".")
              )
            (reverse (number-sequence 2 (length domain-parts))))))

(defun overleaf--decode-utf8 (string)
  "Decode the weird overleaf utf8 decoding in STRING."
  (decode-coding-string
   (mapconcat #'byte-to-string string) 'utf-8))

(defun overleaf--random-string (&optional CountX)
  "Return a random string of length COUNTX.

Pilfered from
URL `http://xahlee.info/emacs/emacs/elisp_insert_random_number_string.html'
Version: 2024-04-03"
  (let ((xcharset "abcdfghjkmnpqrstvwxyz23456789") xcount xvec)
    (setq xcount (length xcharset))
    (setq xvec (mapcar (lambda (_) (aref xcharset (random xcount))) (make-vector (if CountX CountX 5) 0)))
    (mapconcat #'char-to-string xvec)))

(defun overleaf--random-hex-string (&optional CountX)
  "Return a random hex string of length COUNTX."
  (let ((xcharset "0123456789abcdef") xcount xvec)
    (setq xcount (length xcharset))
    (setq xvec (mapcar (lambda (_) (aref xcharset (random xcount))) (make-vector (if CountX CountX 5) 0)))
    (mapconcat #'char-to-string xvec)))

(defun overleaf--extract-context-at-point (&optional length)
  "Return context `(before after total)' of length LENGTH around the point."
  (let* ((length (or length overleaf-context-size))
         (pos (point))
         (context-before (overleaf--buffer-string (max 1 (- pos length)) pos))
         (context-after (overleaf--buffer-string pos (min (point-max) (+ pos length))))
         (context (concat context-before context-after)))
    (overleaf--debug "using context: %S %S %S" context-before context-after context)
    (list context-before context-after context)))

(defun overleaf--reset-buffer-to (contents)
  "Erase the buffer and insert CONTENTS while trying to keep the point position.

This is always a synthetic rebuild (never an edit the user actually
made), so it's kept out of the undo history entirely -- callers that
need the user's own edits to remain undoable record those separately."
  (let ((buffer-undo-list t))
    (overleaf--save-context
     (save-restriction
       (widen)
       (erase-buffer)
       (insert contents)))))

;;;; Webdriver
(defun overleaf--webdriver-service-class ()
  "Return the `webdriver-service' subclass for `overleaf-webdriver-browser'."
  (pcase overleaf-webdriver-browser
    ('firefox 'webdriver-service-firefox)
    ('chrome 'webdriver-service-chrome)
    (type (user-error "Unknown `overleaf-webdriver-browser': %s" type))))

(defun overleaf--webdriver-executable ()
  "Return the driver executable name for `overleaf-webdriver-browser'."
  (pcase overleaf-webdriver-browser
    ('firefox "geckodriver")
    ('chrome "chromedriver")
    (type (user-error "Unknown `overleaf-webdriver-browser': %s" type))))

(defun overleaf--webdriver-make-service ()
  "Create and start a WebDriver service for `overleaf-webdriver-browser'."
  (let ((service (make-instance (overleaf--webdriver-service-class))))
    (webdriver-service-start service)
    service))

(defun overleaf--webdriver-default-profile-directory ()
  "Return the automatic, `overleaf-webdriver-browser'-specific profile directory."
  (expand-file-name (format "overleaf-webdriver-profile-%s" overleaf-webdriver-browser)
                    user-emacs-directory))

(defun overleaf--webdriver-make-capabilities ()
  "Return WebDriver capabilities for `overleaf-webdriver-profile-directory'.
Return nil (meaning \"use a fresh profile\") only when that variable is
explicitly nil."
  (when overleaf-webdriver-profile-directory
    (let ((dir (expand-file-name
                (if (eq overleaf-webdriver-profile-directory 'default)
                    (overleaf--webdriver-default-profile-directory)
                  overleaf-webdriver-profile-directory))))
      (make-directory dir t)
      (pcase overleaf-webdriver-browser
        ('firefox
         (let ((caps (make-instance 'webdriver-capabilities-firefox)))
           (webdriver-capabilities-firefox-add-args caps (list "-profile" dir) t)
           caps))
        ('chrome
         (let ((caps (make-instance 'webdriver-capabilities-chrome)))
           (webdriver-capabilities-add caps :goog:chromeOptions
                                       (list :args (vector (concat "--user-data-dir=" dir)))
                                       t)
           caps))
        (type (user-error "Unknown `overleaf-webdriver-browser': %s" type))))))

(defmacro overleaf--with-webdriver (&rest body)
  "Execute BODY if the driver for `overleaf-webdriver-browser' is found."
  `(let ((driver (overleaf--webdriver-executable)))
     (if (not (executable-find driver))
         (message-box "Please install %s (for %s) or set the cookies / document and project id manually."
                      driver overleaf-webdriver-browser)
       ,@body)))

(defmacro overleaf--webdriver-wait-until (timeout &rest body)
  "Poll BODY until it returns non-nil.
Retries on `webdriver-error' (e.g. while a page is still navigating).
Signals an error after TIMEOUT seconds instead of blocking forever, so
a caller's `unwind-protect' can still clean up the browser instead of
leaving it stuck open.  Returns BODY's value."
  (let ((deadline (gensym))
        (result (gensym))
        (delay .2))
    `(let ((,deadline (+ (float-time) ,timeout))
           (,result nil))
       (while (not ,result)
         (when (> (float-time) ,deadline)
           (error "Timed out after %s seconds waiting for login to complete" ,timeout))
         (setq ,result (condition-case nil (progn ,@body) (webdriver-error nil)))
         (unless ,result (sleep-for ,delay)))
       ,result)))


(defun overleaf--webdriver-set-cookies (session)
  "Set the cookies in the webdriver session SESSION."
  (let ((cookie-domains (overleaf--cookie-domains))
        (cookies (overleaf--get-cookies)))
    (when cookies
      (dolist (cookie (string-split cookies ";"))
        (pcase-let ((`(,name ,value) (string-split cookie "=")))
          (dolist (cookie-domain cookie-domains)
            (webdriver-add-cookie
             session
             `(:name ,(string-trim name) :value ,(string-trim value) :domain
                     ,cookie-domain))))))))


;;;; Change Detection

(defvar-local overleaf--before-change "")
(defvar-local overleaf--before-change-begin -1)
(defvar-local overleaf--before-change-end -1)
(defvar-local overleaf--last-change-begin 0)
(defvar-local overleaf--last-change-end 0)
(defvar-local overleaf--change-context nil)
(defvar-local overleaf--buffer-before-change nil)

(defun overleaf--after-change-function (begin end length)
  "The after change hook that is called after the buffer changed.
The change is in the region BEGIN - END of length LENGTH to be sent to
overleaf."
  (let ((overleaf--buffer (current-buffer)))
    (overleaf--debug "after (%i %i) %i (%i %i) %S" begin end length overleaf--last-change-begin overleaf--last-change-end overleaf--last-change-type)
    (unless (or overleaf--is-overleaf-change (and (= begin end) (zerop length)))
      (if overleaf--receiving
          (overleaf--reset-buffer-to overleaf--buffer-before-change)
        ;; `combine-change-calls' runs this hook without inhibiting
        ;; modification hooks, so the rewrite would be seen as a change
        ;; of its own and clobber the state of this one.
        (setq end (let ((overleaf--is-overleaf-change t))
                    (overleaf--replace-astral begin (overleaf--normalize-newlines begin end))))
        (let ((new (overleaf--buffer-string begin end)))

          (unless overleaf--change-context
            (save-excursion
              (let ((buf-text overleaf--buffer-before-edit-queue)
                    (pos overleaf--before-change-begin))
                (setq-local overleaf--change-context
                            (with-temp-buffer
                              (insert buf-text)
                              (goto-char pos)
                              (overleaf--extract-context-at-point))))))


          (overleaf--debug "change %s -> %s" (json-encode-string overleaf--before-change) (json-encode-string new))
          (unless (and (equal new overleaf--before-change))
            (let ((empty-before (equal overleaf--before-change ""))
                  (empty-after (equal new "")))

              (cond
               (empty-before
                (let ((begin-matches (= begin overleaf--last-change-end))
                      (end-matches (= begin overleaf--last-change-begin)))
                  (overleaf--debug "insert \"%s\" %S" new overleaf--last-change-begin)

                  (if (or (not overleaf--last-change-type) (eq overleaf--last-change-type :d) (not (or begin-matches end-matches)))
                      (progn
                        (overleaf--debug "looks like a new insert!")

                        (setq overleaf--last-change-type :i)
                        (setq overleaf--last-change-end end)
                        (setq overleaf--last-change-begin begin))
                    (setq overleaf--last-change-type :i)

                    ;; extend
                    (cond
                     (begin-matches
                      (overleaf--debug "Extending right to %s" end)
                      (setq overleaf--last-change-end end))
                     (end-matches
                      (overleaf--debug "Extending left to %s" end)
                      (setq overleaf--last-change-begin begin)
                      (setq overleaf--last-change-end (+ overleaf--last-change-end (- end begin))))))))
               (empty-after
                (overleaf--debug "delete")

                (unless overleaf--last-change-type
                  (setq-local overleaf--last-change-begin overleaf--before-change-begin)
                  (setq-local overleaf--last-change-end end))

                (setq overleaf--last-change-type :d)
                (if (> overleaf--last-change-begin  overleaf--before-change-begin)
                    (progn
                      (setq overleaf--last-change-begin overleaf--before-change-begin)
                      (setq-local overleaf--deletion-buffer (concat overleaf--before-change overleaf--deletion-buffer)))
                  (setq-local overleaf--deletion-buffer (concat overleaf--deletion-buffer overleaf--before-change)))
                ;; A deletion leaves a single point behind; a stale end
                ;; would make unrelated deletions look adjacent.
                (setq-local overleaf--last-change-begin overleaf--before-change-begin
                            overleaf--last-change-end overleaf--before-change-begin))
               (t
                (overleaf-queue-pending-edit)
                (overleaf--queue-replacement overleaf--before-change
                                             overleaf--before-change-begin
                                             (+ overleaf--before-change-begin
                                                (- (length overleaf--before-change) length)
                                                (- end begin))))))))))))

(defun overleaf--common-affix-lengths (a b)
  "Return (PREFIX . SUFFIX), the common prefix and suffix lengths of A and B.
The two never overlap in either string."
  (let* ((n (min (length a) (length b)))
         (cmp (compare-strings a 0 n b 0 n))
         (prefix (if (eq cmp t) n (1- (abs cmp))))
         (suffix 0))
    (while (and (< (+ prefix suffix) n)
                (eq (aref a (- (length a) suffix 1))
                    (aref b (- (length b) suffix 1))))
      (cl-incf suffix))
    (cons prefix suffix)))

(defun overleaf--queue-replacement (old begin end)
  "Queue the replacement of OLD by the buffer text between BEGIN and END.
Only the changed middle is sent: unchanged text that is sent again
would come back altered if it holds characters Overleaf replaces."
  (pcase-let* ((`(,prefix . ,suffix)
                (overleaf--common-affix-lengths old (overleaf--buffer-string begin end)))
               (from (+ begin prefix))
               (to (overleaf--replace-astral from (- end suffix)))
               (deleted (substring old prefix (- (length old) suffix)))
               (inserted (overleaf--buffer-string from to)))
    (overleaf--debug "====> Replacement: deleting %S, inserting %S" deleted inserted)
    (unless (string-empty-p deleted)
      (overleaf--queue-edit `(:p ,(1- from) :d ,deleted)))
    (unless (string-empty-p inserted)
      (overleaf--queue-edit `(:p ,(1- from) :i ,inserted)))))

(defun overleaf--before-change-function (begin end)
  "Change hook called to signal an impending change between BEGIN and END.

Mainly used to detect switchover between deletion and insertion."
  (unless overleaf--is-overleaf-change
    (let ((overleaf--buffer (current-buffer)))
      (if overleaf--receiving
          (setq overleaf--buffer-before-change (overleaf--buffer-string))
        (overleaf--debug "before (%i %i) (%i %i)" begin end overleaf--last-change-begin overleaf--last-change-end)
        (setq-local overleaf--before-change (overleaf--buffer-string begin end))
        (setq-local overleaf--before-change-begin begin)
        (setq-local overleaf--before-change-end end)
        (unless overleaf--change-context
          (save-excursion
            (goto-char begin)
            (setq-local overleaf--change-context (overleaf--extract-context-at-point))
            (overleaf--debug "Change context: %S" overleaf--change-context)))
        (when
            (or
             (not (or (= begin overleaf--last-change-begin)
                      (= begin overleaf--last-change-end)
                      (= end overleaf--last-change-begin)
                      (= end overleaf--last-change-end)))
             (and (= end begin) (or (eq overleaf--last-change-type :d)))
             (and (eq overleaf--last-change-type :i) (or (> end begin) (> (length overleaf--before-change) 0)))
             ;; (or (> (max (- end begin) (- overleaf--last-change-end overleaf--last-change-begin))
             ;;        10))
             )
          (overleaf--debug "Edit type switchover --> flushing edit queue %s" overleaf--edit-queue)
          (overleaf-queue-pending-edit))))))

(defun overleaf--reset-edit-queue ()
  "Empty the edit queue and reset buffer to before the edit queue."
  (setq-local overleaf--buffer-before-edit-queue (overleaf--buffer-string))
  (setq overleaf--edit-queue '())
  (setq overleaf--change-context nil))

(defun overleaf--flush-edit-queue (buffer)
  "Send an edit message and append it to the edit queue of BUFFER."
  (when buffer
    (let ((overleaf--buffer buffer))
      (with-current-buffer buffer
        (overleaf-queue-pending-edit)
        (overleaf--send-position-update)
        ;; Like ShareJS, keep at most one update in flight.  Overleaf
        ;; rebases an update over every op after its version, which
        ;; would include our own unacknowledged predecessor.
        (when (and (overleaf--connected-p) (not overleaf--edits-in-flight)
                   (progn (overleaf--check-edit-queue) overleaf--edit-queue))
          (let ((buf-string (overleaf--buffer-string))
                (next-version (1+ overleaf--doc-version))
                (edits (mapcar #'copy-sequence overleaf--edit-queue))
                (hash (overleaf--get-hash)))
            (setq-local buffer-read-only t)
            (overleaf--debug "======> FLUSH %S %i %S" (buffer-name) overleaf--doc-version overleaf--edit-queue)
            (overleaf--debug "Change context: %S" overleaf--change-context)
            (websocket-send-text
             overleaf--websocket
             (format "5:%i+::{\"name\":\"applyOtUpdate\",\"args\":[\"%s\",{\"doc\":\"%s\",\"op\":%s%s,\"v\":%i,\"lastV\":%i,\"hash\":\"%s\"}]}"
                     overleaf--sequence-id
                     overleaf-document-id
                     overleaf-document-id
                     (json-encode (apply #'vector (overleaf--ops-to-utf16 edits buf-string)))
                     (if overleaf-track-changes
                         (format ",\"meta\": {\"tc\":\"%s\"}"
                                 (overleaf--random-hex-string 18))
                       "")
                     next-version
                     overleaf--doc-version
                     hash))

            (setq-local overleaf--sequence-id (1+ overleaf--sequence-id))
            (setq overleaf--edits-in-flight
                  (nconc overleaf--edits-in-flight
                         (list
                          (make-overleaf--update
                           :from-version overleaf--doc-version
                           :to-version next-version
                           :edits edits
                           :hash hash
                           :buffer buf-string))))
            (overleaf--debug "send %S %i %i" (buffer-name) overleaf--doc-version next-version)
            (overleaf--reset-edit-queue)
            (overleaf--set-version next-version)
            (setq-local buffer-read-only nil)))))))

(defun overleaf--queue-edit (edit)
  "Add EDIT to the edit queue."
  (overleaf--debug "====> adding %s to queue" edit)
  (setq overleaf--edit-queue (nconc overleaf--edit-queue (list edit)))
  (setq-local overleaf--last-change-type nil)
  (setq-local overleaf--last-change-begin -1)
  (setq-local overleaf--last-change-end -1)
  (setq-local overleaf--deletion-buffer ""))

(defun overleaf-queue-pending-edit (&optional buffer)
  "Queue the edit in BUFFER that was in the process of being recorded.

See `overleaf--before-change-function' and `overleaf--after-change-function'."
  (let ((overleaf--buffer (or buffer overleaf--buffer)))
    (when overleaf--buffer
      (with-current-buffer overleaf--buffer
        (when overleaf--last-change-type
          (overleaf--debug "======> %s %i %i %s" overleaf--last-change-type overleaf--last-change-begin (point) overleaf--deletion-buffer)
          (pcase overleaf--last-change-type
            (:d
             (overleaf--queue-edit
              `(:p ,(- overleaf--last-change-begin 1) :d ,overleaf--deletion-buffer)))
            (:i
             (overleaf--queue-edit
              `(:p ,(- overleaf--last-change-begin 1) :i ,(overleaf--buffer-string overleaf--last-change-begin overleaf--last-change-end))))))))))

;;;; Cursors
(cl-defstruct overleaf--user-data
  "A container that holds information about a user on overleaf."
  id
  email
  name
  row
  column
  overlay)

(defun overleaf--id-to-color (id)
  "Hashes the ID to get a color to use for it.

Stolen from `rainbow-identifiers.el'."
  (let* ((hash (secure-hash 'sha1 id nil nil t))
         (len (length hash))
         (i 0)
         (result 0))
    (while (< i len)
      (setq result (+ (* result 256) (aref hash i)))
      (setq i (1+ i)))
    (aref overleaf-user-colors (mod result (length overleaf-user-colors)))))

(defvar overleaf--gravatar-cache (make-hash-table :test #'equal))

(defun overleaf--name-posframe-show (overlay)
  "Show a posframe showing the name corresponding to the OVERLAY."
  (when (and
         overlay
         (equal overleaf--buffer (window-buffer))
         (< (window-start) (overlay-start overlay))
         (> (window-end) (overlay-start overlay)))
    (let* ((buf (format "*overleaf-name-posframe %s*" overleaf-document-id))
           (text (overlay-get overlay 'name))
           (email (overlay-get overlay 'email))
           (gravatar (gethash email overleaf--gravatar-cache)))
      (when (and overleaf-cursor-gravatars
                 gravatar
                 (not (eq gravatar 'error)))
        (setq text (concat " " text))
        (put-text-property 0 1 'display gravatar text))
      (posframe-show buf
                     :string text
                     :timeout 1
                     :foreground-color "white"
                     :buffer overleaf--buffer
                     :background-color (overlay-get overlay 'color)
                     :position (save-excursion
                                 (goto-char (overlay-start overlay))
                                 (point))))))

(defun overleaf--row-col-to-pos (row column)
  "Translate ROW and COLUMN into a char position."
  (save-excursion
    (save-restriction
      (widen)
      (when row
        ;; Overleaf's 'row' is 0-indexed.  'count-lines' is 1-based.
        (if (> (1+ row) (count-lines (point-min) (point-max)))
            nil
          (goto-char (point-min))
          (forward-line row)
          (let ((pos (+ (point) column)))
            (if (> pos (point-max))
                nil
              pos)))))))

(defun overleaf--make-cursor-overlay (id name email row column)
  "Create a cursor overlay.

The overlay stores the ID, the NAME, the EMAIL of the user and is
displayed at line ROW and char COLUMN."
  (with-current-buffer overleaf--buffer
    (when-let* ((color (overleaf--id-to-color id))
                (pos (overleaf--row-col-to-pos row column)))
      (save-excursion
        (goto-char pos)
        (let* (;; this hack is necessary, as otherwise the font
               ;; property won't be applied
               (face `(:foreground "white" :background ,color))
               (overlay (make-overlay pos (1+ pos)))
               (show-name-fn (lambda (&rest _)
                               (overleaf--name-posframe-show overlay))))
          (overlay-put overlay 'face `(:foreground "white" :background ,color))
          (overlay-put overlay 'id id)
          (overlay-put overlay 'priority 1000)
          (overlay-put overlay 'name name)
          (overlay-put overlay 'email email)
          (overlay-put overlay 'help-echo name)
          (overlay-put overlay 'color color)
          (overlay-put overlay 'modification-hooks
                       (list show-name-fn))
          (overlay-put overlay 'insert-in-front-hooks
                       (list show-name-fn))
          (overlay-put overlay 'insert-in-behind-hooks
                       (list show-name-fn))
          (overlay-put overlay 'face face)

          overlay)))))

(defun overleaf--update-cursor (id name email row column)
  "Create or update a cursor overlay identified by ID.

The overlay stores the ID, the NAME, the EMAIL and is displayed
at line ROW and char COLUMN."
  (with-current-buffer overleaf--buffer
    (unless (equal id overleaf--user-id)
      (when (and overleaf-cursor-gravatars
                 (not (gethash email overleaf--gravatar-cache)))
        (gravatar-retrieve
         email
         (lambda (gravatar email)
           (puthash email gravatar overleaf--gravatar-cache))
         (list email)))
      (when-let* ((overlay
                   ;; recreating the overlay is necessary as otherwise the
                   ;; face properties won't be applied
                   (progn (overleaf--remove-cursor id)
                          (when-let* ((overlay (overleaf--make-cursor-overlay id name email row column)))
                            (puthash id overlay
                                     overleaf--user-positions))))
                  (newpos (overleaf--row-col-to-pos row column)))
        (overleaf--name-posframe-show overlay)))))

(defun overleaf--remove-cursor (id)
  "Remove the cursor with ID."
  (with-current-buffer overleaf--buffer
    (when-let* ((overlay (gethash id overleaf--user-positions))
                (pos (overlay-start overlay)))
      (delete-overlay overlay)
      (remhash id overleaf--user-positions)
      pos)))

;;;; Interface

(defun overleaf-goto-cursor ()
  "Go to the cursor position of another user."
  (interactive)
  (unless (overleaf--connected-p)
    (user-error "Not connected to Overleaf"))
  (unless (overleaf--other-users-p)
    (user-error "No other users edit this document"))
  (let ((choices nil))
    (maphash
     (lambda (id overlay)
       (setq choices
             (cl-pushnew `(:fields
                           (,(overlay-get overlay 'name)
                            ,(overlay-get overlay 'email)
                            ,(overlay-get overlay 'id))
                           :data ,id
                           :propertize
                           (face
                            (:foreground ,(overlay-get overlay 'color))))
                         choices)))
     overleaf--user-positions)
    (goto-char
     (overlay-start
      (gethash
       (overleaf--completing-read "User: " choices)
       overleaf--user-positions)))))

(defun overleaf--other-users-p ()
  "Return non-nil if there are active remote users.
I.e., their cursor positions are known."
  (and overleaf--user-positions
       (< 0 (hash-table-count overleaf--user-positions))))

(defun overleaf--format-user-info (id overlay)
  "Return a formatted user info given by ID and OVERLAY.
Format these according to `overleaf-user-info-template'."
  (propertize
   (format-spec overleaf-user-info-template
                `((?n . ,(overlay-get overlay 'name))
                  (?e . ,(overlay-get overlay 'email))
                  (?i . ,id)
                  (?w . ,(if (bound-and-true-p which-function-mode)
                             (with-current-buffer (overlay-buffer overlay)
                               (save-excursion
                                 (save-restriction
                                   (widen)
                                   (goto-char (overlay-start overlay))
                                   (declare-function which-function "which-func")
                                   (or (which-function) ""))))
                           ""))))
   'face `(:foreground ,(overlay-get overlay 'color))))

(cl-defstruct (xref-overleaf-location
               (:constructor xref-make-overleaf-location (buffer position)))
  buffer position)

(cl-defmethod xref-location-line ((l xref-overleaf-location))
  "Return the line number corresponding to the location L."
  (pcase-let (((cl-struct xref-overleaf-location buffer position) l))
    (with-current-buffer buffer
      (save-excursion
        (save-restriction
          (widen)
          (goto-char position)
          (line-number-at-pos nil t))))))

(cl-defmethod xref-location-marker ((l xref-overleaf-location))
  "Make a marker at the location L."
  (pcase-let (((cl-struct xref-overleaf-location buffer position) l))
    (let ((m (make-marker)))
      (move-marker m position buffer))))

(cl-defmethod xref-location-group ((l xref-overleaf-location))
  "Get the group of the location L."
  (pcase-let (((cl-struct xref-overleaf-location buffer) l))
    (with-current-buffer buffer
      (format "%s (%s)"
              (or (buffer-file-name buffer)
                  (format "(buffer %s)" (buffer-name buffer)))
              overleaf-document-id))))

(defun overleaf-list-users ()
  "List other users' cursor positions in an xref buffer.
See variable `overleaf-user-info-template' for customization."
  (interactive)
  (let* ((xref-fn
          (lambda ()
            (let ((xrefs))
              (maphash (lambda (_ buff)
                         (when (buffer-live-p buff)
                           (with-current-buffer buff
                             (maphash
                              (lambda (id overlay)
                                (cl-pushnew
                                 (xref-make
                                  (overleaf--format-user-info id overlay)
                                  (xref-make-overleaf-location (overlay-buffer overlay)
                                                               (overlay-start overlay)))
                                 xrefs))
                              overleaf--user-positions))))
                       overleaf--ws->buffer-table)
              xrefs))))
    (if (overleaf--other-users-p)
        (xref-show-xrefs xref-fn nil)
      (overleaf--message "No other users edit this document."))))

(defun overleaf-toggle-track-changes ()
  "Toggle track-changes feature change on overleaf."
  (interactive)
  (setq-local overleaf-track-changes (not overleaf-track-changes))
  (overleaf--write-buffer-variables)
  (overleaf--update-modeline))

(defun overleaf-toggle-auto-save ()
  "Toggle track-changes feature change on overleaf."
  (interactive)
  (setq-local overleaf-auto-save (not overleaf-auto-save))
  (overleaf--write-buffer-variables))

(defun overleaf-browse-project ()
  "Browse the current project with `browse-url'.
`overleaf-url' and `overleaf-project-id' define the current project."
  (interactive)
  (unless overleaf-project-id
    (user-error "Variable `overleaf-project-id' is not set"))
  (browse-url (format "%s/project/%s" (overleaf--url) overleaf-project-id)))


;;;###autoload
(defun overleaf-login-via-browser (url)
  "Log into overleaf URL by driving a real browser via WebDriver.
This is `overleaf-login's fallback for sites that need something a
plain HTTP request can't do, such as solving a CAPTCHA, SSO, or
two-factor authentication: you complete the login yourself in the
browser window that pops up, and this obtains the resulting cookies.

After running this command, wait for the browser window to pop up and
for the login page to load.  Note that if the cookies are still valid,
the login page may not be shown and this command terminates without
user input.  Gives up (closing the browser) after 5 minutes if you
never navigate away from the login page, e.g. because you didn't
finish logging in.

Drives Firefox (via `geckodriver') or Chrome/Chromium (via
`chromedriver'), per `overleaf-webdriver-browser'; the corresponding
driver must be installed and on `exec-path'."
  (interactive
   (list
    (read-string "Overleaf URL: " (overleaf--url))))

  (overleaf--with-webdriver
   (unless overleaf-save-cookies
     (user-error "Variable `overleaf-save-cookies' needs to be set"))

   (setq-local overleaf-url url)
   (let ((session (make-instance 'webdriver-session
                                 :service (overleaf--webdriver-make-service)
                                 :requested-capabilities (overleaf--webdriver-make-capabilities))))
     (unwind-protect
         (let ((full-cookies (overleaf--get-full-cookies)))
           (webdriver-session-start session)
           (webdriver-goto-url session (concat (overleaf--url) "/login"))
           (overleaf--message "Log in to overleaf in the browser window that just opened...")

           ;; Overleaf redirects to the project dashboard after login.
           ;; Merely leaving /login is not enough: SSO (e.g. Google)
           ;; navigates to a third-party site first, whose cookies
           ;; `webdriver-get-all-cookies' would then return.
           (overleaf--webdriver-wait-until 300
             (string-match-p "\\`[^:]+://[^/]+/project"
                             (webdriver-get-current-url session)))

           (let* ((cookies (webdriver-get-all-cookies session))
                  (session-cookie
                   (seq-find (lambda (cookie)
                               (member (alist-get 'name cookie)
                                       '("overleaf_session2" "overleaf.sid")))
                             cookies)))
             (unless session-cookie
               (error "No Overleaf session cookie found after login"))
             (setf (alist-get (car (overleaf--cookie-domains)) full-cookies nil nil #'string=)
                   (list
                    (mapconcat (lambda (cookie)
                                 (format "%s=%s" (alist-get 'name cookie) (alist-get 'value cookie)))
                               cookies "; ")
                    (alist-get 'expiry session-cookie)))
             (funcall overleaf-save-cookies
                      (prin1-to-string full-cookies))
             (setq overleaf--current-cookies nil)
             (overleaf--message "Logged in, cookies saved.")))
       ;; `webdriver-session-stop' only force-kills the geckodriver
       ;; process (which takes the browser window down with it) *after*
       ;; its own graceful "end session" request succeeds; if that
       ;; request fails for any reason the browser is left orphaned
       ;; with nothing left to clean it up.  Killing the process
       ;; directly is idempotent, so it's safe to also do unconditionally
       ;; here regardless of how the graceful shutdown went.
       (ignore-errors (webdriver-session-stop session))
       (ignore-errors (webdriver-service-stop (oref session service)))))))

;;;###autoload
(define-obsolete-function-alias 'overleaf-authenticate
  'overleaf-login-via-browser "1.1.9")

(defun overleaf--parse-session-cookie (response)
  "Extract the overleaf session cookie from a plz RESPONSE's headers.
Returns (NAME-VALUE . EXPIRY), where EXPIRY is a Unix timestamp
integer, or nil (meaning no expiry was given) -- or nil altogether if
RESPONSE didn't set a session cookie."
  (when-let* ((set-cookie (alist-get 'set-cookie (plz-response-headers response)))
              ((string-match "\\(overleaf\\.sid\\|overleaf_session2\\)=[^;]*" set-cookie)))
    (cons (match-string 0 set-cookie)
          (when (string-match "Expires=\\([^;]+\\)" set-cookie)
            (time-convert (date-to-time (match-string 1 set-cookie)) 'integer)))))

;;;###autoload
(defun overleaf-login (url)
  "Log into overleaf URL via a direct HTTP request, without a browser.

Prompts for an email and password, reads the CSRF token off the login
page, POSTs the credentials to establish a session and stores the
resulting cookie via `overleaf-save-cookies' (which must be set).

This works directly for self-hosted Overleaf instances, whose login
form is a plain POST.  The public overleaf.com site requires solving a
reCAPTCHA challenge on login, which can't be done over a plain HTTP
request; when that's detected, this offers to fall back to
`overleaf-login-via-browser' (which drives a real, visible browser via
`geckodriver', letting you solve the challenge there) instead."
  (interactive
   (list
    (read-string "Overleaf URL: " (overleaf--url))))
  (unless (and (boundp 'overleaf-cookies)
               (boundp 'overleaf-save-cookies) overleaf-save-cookies)
    (user-error "Variable `overleaf-save-cookies' needs to be set"))

  (setq-local overleaf-url url)
  (let* ((login-url (concat (overleaf--url) "/login"))
         (email (read-string "Email: "))
         (password (read-passwd "Password: ")))
    (unwind-protect
        (let* ((login-page-response (plz 'get login-url :as 'response))
               (login-page (plz-response-body login-page-response))
               (csrf-token
                (if (string-match "name=\"ol-csrfToken\" content=\"\\([^\"]+\\)\"" login-page)
                    (match-string 1 login-page)
                  (error "Could not find a CSRF token on the login page")))
               (session-cookie (car (overleaf--parse-session-cookie login-page-response)))
               (response
                (plz 'post login-url
                  :as 'response
                  :headers `(("Content-Type" . "application/x-www-form-urlencoded")
                             ("Accept" . "application/json")
                             ("Cookie" . ,session-cookie))
                  :body (mapconcat
                         (lambda (field)
                           (concat (url-hexify-string (car field)) "="
                                   (url-hexify-string (cdr field))))
                         `(("_csrf" . ,csrf-token)
                           ("email" . ,email)
                           ("password" . ,password))
                         "&"))))
          (if (<= 200 (plz-response-status response) 299)
              (pcase-let ((`(,new-cookie . ,expiry)
                           (or (overleaf--parse-session-cookie response)
                               (cons session-cookie nil)))
                          (full-cookies (overleaf--get-full-cookies)))
                (setf (alist-get (car (overleaf--cookie-domains)) full-cookies nil nil #'string=)
                      (list new-cookie expiry))
                (funcall overleaf-save-cookies (prin1-to-string full-cookies))
                (setq overleaf--current-cookies nil)
                (overleaf--message "Logged in as %s" email))
            (let ((err (ignore-errors
                         (json-parse-string (plz-response-body response)
                                             :object-type 'plist :array-type 'list))))
              (if (and err (equal (plist-get err :errorReason) "cannot_verify_user_not_robot"))
                  (if (y-or-n-p "This instance requires solving a CAPTCHA; open a browser to log in instead? ")
                      (overleaf-login-via-browser (overleaf--url))
                    (user-error "Login requires solving a CAPTCHA; use `overleaf-login-via-browser' instead"))
                (user-error "Login failed: %s"
                            (or (and err (overleaf--pget err :message :key))
                                (and err (overleaf--pget err :message :text))
                                (plz-response-body response)))))))
      (setq password nil))))

;;;###autoload
(defun overleaf-find-file (url)
  "Choose a project and file interactively.

Optionally prompt for the overleaf server URL."
  (interactive
   (list
    (read-string "Overleaf URL: " (overleaf--url))))

  (overleaf-disconnect)
  (setq-local overleaf-url url)
  (setq-local overleaf-project-id (overleaf--read-project))
  (setq-local overleaf-document-id nil)
  (overleaf-connect))

(declare-function mm-url-decode-entities-string "mm-url")

(defun overleaf--read-project ()
  "Read one of the user's projects on `overleaf-url' and return its id."
  (require 'mm-url)
  (let* ((cookies (overleaf--get-cookies))
         (project-page (plz 'get (format "%s/project" (overleaf--url))
                         :headers `(("Cookie" . ,cookies)
                                    ("Origin" . ,(overleaf--url)))))
         (projects (plist-get
                    (save-match-data
                      (string-match "name=\"ol-prefetchedProjectsBlob\".*?content=\"\\(.*?\\)\"" project-page)
                      (json-parse-string
                       (url-unhex-string (mm-url-decode-entities-string
                                          (match-string 1 project-page)))
                       :object-type 'plist :array-type 'list))
                    :projects))
         (collection (mapcar (lambda (project)
                               `(:fields
                                 (,(plist-get project :name)
                                  ,(plist-get (plist-get project :owner) :email))
                                 :data ,(plist-get project :id)))
                             projects)))
    (overleaf--completing-read "Project: " collection)))

(defun overleaf--capture-reconnect-state ()
  "Capture pending local edits before they are cleared by reconnecting.

Edit queues remain intact across failed connection attempts.  Capture
both queued and in-flight edits before a successful download replaces
the buffer, including edits made while waiting for a retry.  Paired with
`overleaf--reconnect-base-text', `overleaf--handle-initial-load' uses
this to replay the edits automatically when it is safe to do so."
  ;; Include the edit still being coalesced (not yet in the queue).
  (overleaf-queue-pending-edit (current-buffer))
  (when overleaf--server-version
    (overleaf--check-edit-queue))
  (setq-local overleaf--reconnect-version overleaf--server-version)
  ;; A failed attempt has already cleared the id; keep the last real one.
  (unless (string-empty-p overleaf--user-id)
    (setq-local overleaf--reconnect-source overleaf--user-id))
  (let ((inflight (cl-mapcan (lambda (u) (copy-sequence (overleaf--update-edits u)))
                             overleaf--edits-in-flight)))
    (setq-local overleaf--reconnect-pending-ops
                (append inflight (copy-sequence overleaf--edit-queue))
                overleaf--reconnect-inflight-count (length inflight)
                ;; A buffer that never joined has no baseline, which marks
                ;; its download as a first one.
                overleaf--reconnect-base-text
                (and overleaf--server-version
                     (ignore-errors
                       (overleaf--text-before-ops overleaf--reconnect-pending-ops
                                                  (overleaf--buffer-string)))))))

(defun overleaf--reconnect-replay-ops (server-text local-text)
  "Return the captured edits that turn SERVER-TEXT into LOCAL-TEXT, or nil.
The update in flight when the connection dropped may or may not have
reached the server, so the edits to replay depend on SERVER-TEXT."
  (when-let* ((ops (if (equal overleaf--reconnect-base-text server-text)
                       overleaf--reconnect-pending-ops
                     (nthcdr overleaf--reconnect-inflight-count
                             overleaf--reconnect-pending-ops))))
    (and (overleaf--replay-reproduces-p server-text ops local-text) ops)))

(defun overleaf--connection-request (buffer token url cookies then)
  "Request URL asynchronously for BUFFER and TOKEN, using COOKIES and THEN."
  (setq overleaf--http-process
        (plz 'get url :as 'response :noquery t :connect-timeout 5 :timeout 15
          :headers `(("Cookie" . ,cookies) ("Origin" . ,(overleaf--url)))
          :then
          (lambda (response)
            (when (buffer-live-p buffer)
              (with-current-buffer buffer
                (when (eq token overleaf--connection-token)
                  (setq overleaf--http-process nil)
                  (condition-case nil
                      (funcall then response)
                    (error (overleaf--connection-failed buffer token)))))))
          :else
          (lambda (err)
            (let* ((response (plz-error-response err))
                   (status (and response (plz-response-status response))))
              (overleaf--connection-failed
               buffer token
               (when (and status (<= 400 status) (< status 500)
                          (not (memq status '(408 429))))
                 (format "HTTP %s: check login/project access, then reconnect with overleaf-connect."
                         status))))))))

(defun overleaf--add-load-balancer-cookie (cookies response)
  "Return COOKIES with the load balancer cookie RESPONSE sets, if any.
overleaf.com routes the Socket.IO handshake and the websocket to the
same backend only with this GCLB cookie."
  (let* ((header (alist-get 'set-cookie (plz-response-headers response)))
         (gclb (and header
                    (save-match-data
                      (and (string-match "\\(GCLB=.*?\\);" header)
                           (match-string 1 header))))))
    (if gclb (concat cookies "; " gclb) cookies)))

(defun overleaf--start-connection ()
  "Begin an asynchronous connection, retaining edits until download succeeds."
  (let ((buffer (current-buffer))
        (token (list 'overleaf-connection)))
    (setq overleaf--connection-token token)
    (condition-case err
        (let ((cookies (overleaf--get-cookies)))
          (overleaf--capture-reconnect-state)
          ;; Edits are allowed while waiting for a retry.  Freeze only during
          ;; negotiation/download so the captured replay remains consistent.
          (setq buffer-read-only t
                overleaf--doc-version -2
                overleaf--early-updates nil)
          (setq overleaf--connection-timeout
                (run-with-timer 30 nil #'overleaf--connection-failed buffer token))
          (overleaf--connection-request
           buffer token (format "%s/socket.io/socket.io.js" (overleaf--url)) cookies
           (lambda (response)
             (let ((full-cookies (overleaf--add-load-balancer-cookie cookies response)))
               (overleaf--connection-request
                buffer token
                (format "%s/socket.io/1/?projectId=%s&esh=1&ssp=1"
                        (overleaf--url) overleaf-project-id)
                full-cookies
                (lambda (handshake)
                  (let ((ws-id (car (string-split (plz-response-body handshake) ":"))))
                    (unless (and ws-id (string-match-p "\\`[[:alnum:]_-]+\\'" ws-id))
                      (error "Invalid Socket.IO handshake"))
                    (setq overleaf--user-positions (make-hash-table :test #'equal)
                          overleaf--doc-version -2
                          overleaf--user-id ""
                          overleaf--receiving nil
                          overleaf--sequence-id 2)
                    (setq overleaf--websocket
                          (websocket-open
                           (replace-regexp-in-string
                            "\\`http" "ws"
                            (format "%s/socket.io/1/websocket/%s?projectId=%s&esh=1&ssp=1"
                                    (overleaf--url) ws-id overleaf-project-id))
                           :on-message #'overleaf--on-message
                           :on-close #'overleaf--on-close
                           :on-open #'overleaf--on-open
                           :nowait t
                           :custom-header-alist `(("Cookie" . ,full-cookies)
                                                  ("Origin" . ,(overleaf--url)))))
                    (puthash overleaf--websocket buffer overleaf--ws->buffer-table)
                    (overleaf--update-modeline)))))))
          (overleaf--update-modeline))
      (user-error (overleaf--connection-failed buffer token (error-message-string err)))
      (error (overleaf--connection-failed buffer token)))))

;;;###autoload
(defun overleaf-connect ()
  "Connect current buffer to Overleaf asynchronously.
Network failures retry with backoff; `overleaf-disconnect' cancels retries.
Requires `overleaf-cookies'.  Prompt for project/document when needed."
  (interactive)
  (overleaf-mode t)
  (overleaf-disconnect)
  (unless (overleaf--get-full-cookies)
    (user-error "Not logged in: use `overleaf-login' or set `overleaf-cookies'"))
  (unless overleaf-url
    (setq-local overleaf-url (read-string "Overleaf URL: " (overleaf--url))))
  (if overleaf-project-id
      (progn
        (setq overleaf--reconnect-delay 1)
        (overleaf--start-connection))
    (overleaf-find-file (overleaf--url))))


(defun overleaf--ancestor-file ()
  "Return the file path for the overleaf ancestor backup."
  (when buffer-file-name
    (pcase (if overleaf-workspace-root 'workspace overleaf-ancestor-location)
      ('workspace
       (expand-file-name (file-relative-name buffer-file-name overleaf-workspace-root)
                         (expand-file-name ".overleaf/base" overleaf-workspace-root)))
      ('local
       (concat (file-name-directory buffer-file-name)
               "." (file-name-nondirectory buffer-file-name)
               ".overleaf-ancestor"))
      ('centralized
       (let ((dir (expand-file-name "overleaf-ancestors/" user-emacs-directory)))
         (unless (file-directory-p dir)
           (make-directory dir t))
         (concat dir (md5 buffer-file-name) ".ancestor"))))))

(defun overleaf--local-backup-file ()
  "Return the file path for the local overleaf backup."
  (when buffer-file-name
    (concat (file-name-directory buffer-file-name)
            "." (file-name-nondirectory buffer-file-name)
            ".overleaf-local-backup")))

(defun overleaf--save-local-backup (text)
  "Save TEXT before replacing the document and return the backup location.
For an unnamed document, retain a separate buffer even if Ediff is declined."
  (if-let* ((backup (overleaf--local-backup-file)))
      (progn (write-region text nil backup nil 'silent) backup)
    (let ((backup (generate-new-buffer "*overleaf-local-backup*")))
      (with-current-buffer backup
        (insert text)
        (setq-local buffer-offer-save t))
      (buffer-name backup))))

(defun overleaf--save-ancestor ()
  "Save the server's text of the document as the overleaf ancestor.
That is the buffer without the edits Overleaf has not acknowledged."
  (when-let* ((ancestor (overleaf--ancestor-file))
              (text (or (ignore-errors
                          (overleaf--text-before-ops
                           (append (cl-mapcan (lambda (u) (copy-sequence (overleaf--update-edits u)))
                                              overleaf--edits-in-flight)
                                   overleaf--edit-queue)
                           (overleaf--buffer-string)))
                        (overleaf--buffer-string))))
    (make-directory (file-name-directory ancestor) t)
    (let ((coding-system-for-write 'utf-8-unix))
      (write-region text nil ancestor nil 'silent))))

(defun overleaf--cleanup-backup ()
  "Ask the user if they want to delete the local backup file."
  (when-let* ((backup (overleaf--local-backup-file)))
    (when (file-exists-p backup)
      (when (y-or-n-p (format "Delete local backup file %s? " backup))
        (delete-file backup)))))

(defun overleaf--ediff-two-way (local-buffer target-buffer)
  "Start a two-way ediff between LOCAL-BUFFER and TARGET-BUFFER."
  (let ((ctl-buf (ediff-buffers local-buffer target-buffer)))
    (with-current-buffer ctl-buf
      (setq-local ediff-keep-variants t)
      (add-hook 'ediff-quit-hook
                (lambda ()
                  (setq ediff-buffer-B nil) ; Protect main buffer
                  (when (buffer-live-p ediff-buffer-A)
                    (kill-buffer ediff-buffer-A))
                  (when (and (boundp 'overleaf--window-configuration)
                             overleaf--window-configuration)
                    (set-window-configuration overleaf--window-configuration))
                  (overleaf--cleanup-backup))
                nil t))))

(defun overleaf--ediff-three-way (local-buffer target-buffer ancestor-file)
  "Start a three-way ediff between LOCAL-BUFFER and TARGET-BUFFER.
ANCESTOR-FILE holds the common ancestor."
  (let* ((ancestor-buffer (generate-new-buffer "*overleaf-ancestor*"))
         (server-buffer (generate-new-buffer "*overleaf-server*"))
         (coding (with-current-buffer target-buffer buffer-file-coding-system))
         (server-text (with-current-buffer target-buffer (buffer-string))))
    (with-current-buffer ancestor-buffer
      (insert-file-contents ancestor-file)
      (set-buffer-file-coding-system coding)
      (set-buffer-modified-p nil))
    (with-current-buffer server-buffer
      (insert server-text)
      (set-buffer-file-coding-system coding)
      (set-buffer-modified-p nil))
    (with-current-buffer local-buffer
      (set-buffer-file-coding-system coding))
    (condition-case err
        (ediff-merge-buffers-with-ancestor
         local-buffer server-buffer ancestor-buffer
         (list (lambda ()
                 (let ((res-buf ediff-buffer-C)
                       (target target-buffer)
                       (a-buf ediff-buffer-A)
                       (b-buf ediff-buffer-B)
                       (anc-buf ediff-ancestor-buffer))
                   (let ((sync-fn (lambda ()
                                    (when (and (buffer-live-p res-buf)
                                               (buffer-live-p target))
                                      (overleaf--sync-surgically res-buf target)))))
                     (add-hook 'ediff-select-hook sync-fn nil t)
                     (add-hook 'ediff-after-merge-hook sync-fn nil t)
                     (add-hook 'ediff-quit-hook
                               (lambda ()
                                 (funcall sync-fn)
                                 (with-current-buffer target
                                   (overleaf--save-ancestor))
                                 (when (buffer-live-p a-buf) (kill-buffer a-buf))
                                 (when (buffer-live-p b-buf) (kill-buffer b-buf))
                                 (when (buffer-live-p anc-buf) (kill-buffer anc-buf))
                                 (when (buffer-live-p res-buf) (kill-buffer res-buf))
                                 (when (and (boundp 'overleaf--window-configuration)
                                            overleaf--window-configuration)
                                   (set-window-configuration overleaf--window-configuration))
                                 (overleaf--cleanup-backup))
                               nil t)
                     (funcall sync-fn))))))
      (error
       (message "3-way merge failed, falling back to 2-way: %s" (error-message-string err))
       (when (buffer-live-p ancestor-buffer) (kill-buffer ancestor-buffer))
       (when (buffer-live-p server-buffer) (kill-buffer server-buffer))
       (overleaf--ediff-two-way local-buffer target-buffer)))))

(defun overleaf--resolve-conflicts (buf local-text)
  "Resolve conflicts in BUF using LOCAL-TEXT."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (when (y-or-n-p "Resolve conflicts with ediff? ")
        (let* ((local-buffer (generate-new-buffer "*overleaf-local*"))
               (ancestor-file (overleaf--ancestor-file))
               (has-ancestor (and ancestor-file (file-exists-p ancestor-file))))
          (setq overleaf--window-configuration (current-window-configuration))
          (with-current-buffer local-buffer
            (insert local-text)
            (set-buffer-modified-p nil))
          (if has-ancestor
              (overleaf--ediff-three-way local-buffer buf ancestor-file)
            (overleaf--ediff-two-way local-buffer buf)))))))

;;;###autoload
(defun overleaf-disconnect ()
  "Disconnect from Overleaf and cancel retries, retaining local edit state."
  (interactive)
  (overleaf--cancel-reconnect)
  (let ((was-connected overleaf--websocket))
    (overleaf--close-transport)
    (setq buffer-read-only nil)
    (when was-connected
      (when overleaf-auto-save (overleaf--save-buffer))
      (overleaf--save-ancestor)))
  (overleaf--update-modeline))

(defun overleaf--mode-line-item (text &rest help-lines)
  "Return a mode-line item diplaying TEXT having a tooltip with HELP-LINES.
HELP-LINES must consist of string arguments, which are appended
to the default tooltip text."
  `(:propertize
    ,text
    keymap ,overleaf--menu-map
    help-echo ,(string-join (append '("overleaf"
                                      "mouse-1: Display minor mode menu")
                                    help-lines)
                            "\n")))

(defvar overleaf-mode-line-functions nil
  "Functions returning extra mode line items for the current buffer.
Each is called without arguments and returns a string or nil.")

(defun overleaf--update-modeline ()
  "Update the modeline string to reflect the current connection status."
  (setq-local
   overleaf--mode-line
   (list
    (overleaf--mode-line-item (if overleaf-use-nerdfont "(: " "(Ovl: "))
    (if (and (boundp 'overleaf--websocket)
             overleaf--websocket
             (websocket-openp overleaf--websocket))
        (list
         (cond ((< overleaf--doc-version 0)
                (overleaf--mode-line-item (if overleaf-use-nerdfont "⟲" "...") "connecting"))
               ((zerop (length overleaf--edit-queue))
                (overleaf--mode-line-item (if overleaf-use-nerdfont "󰄭" "C") "connected\nno pending edits"))
               (t
                (overleaf--mode-line-item
                 (format "%i" (length overleaf--edit-queue))
                 "connected\nnumber of outgoing messages in the queue")))
         (if overleaf-track-changes
             (overleaf--mode-line-item " 󰑋" "track-changes: on")
           ""))
      (cond
       (overleaf--connection-token
        (overleaf--mode-line-item "..." "connecting; local edits retained"))
       (overleaf--reconnect-timer
        (overleaf--mode-line-item "retry" "offline; automatic reconnect pending"))
       (t (overleaf--mode-line-item (if overleaf-use-nerdfont "󰌸" "X") "not connected"))))
    (delq nil (mapcar #'funcall overleaf-mode-line-functions))
    (overleaf--mode-line-item ")")))
  (force-mode-line-update t))

(defun overleaf--init ()
  "Set up the `overleaf-mode'.

- Add the mode line status to the current mode line string.
- Turn off `inhibit-notification-hooks' as this prevents detecting changes
  to sync to overleaf.
- Make Emacs scroll the window the minimum amount necessary to keep
  point visible after a remote edit, instead of recentering (which is
  Emacs' default once point leaves the visible area, and looks like the
  buffer jumping around even when point itself is tracked correctly)."

  (unless global-mode-string (setq global-mode-string '("")))
  (unless (memq 'overleaf--mode-line global-mode-string)
    (setq global-mode-string (append global-mode-string
                                     '(overleaf--mode-line))))

  (overleaf--update-modeline)
  (add-hook 'kill-buffer-hook #'overleaf-disconnect nil :local)
  (setq inhibit-modification-hooks nil)
  (setq-local scroll-conservatively 101))

;;;###autoload
(make-obsolete-variable 'overleaf-keymap-prefix
                        "bind `overleaf-command-map' directly (see README)."
                        "1.1.4")

;;;; Menu

(declare-function overleaf-workspace-status-line "overleaf-workspace")
(declare-function overleaf-workspace-root "overleaf-workspace")
(declare-function overleaf-workspace--conflicts "overleaf-workspace")

(defun overleaf--dispatch-status ()
  "Describe the connection of the current buffer for `overleaf-dispatch'."
  (concat
   (propertize "Overleaf" 'face 'transient-heading)
   (propertize
    (cond ((overleaf--connected-p)
           (format "  connected, %s"
                   (if overleaf--edit-queue
                       (format "%d edit(s) to send" (length overleaf--edit-queue))
                     "up to date")))
          (overleaf--connection-token "  connecting")
          (overleaf--reconnect-timer "  offline, reconnecting")
          (overleaf-document-id "  not connected")
          (t "  this buffer is not an Overleaf document"))
    'face 'transient-inactive-value)))

(defun overleaf--in-workspace-p ()
  "Return non-nil if the current file or directory is in a workspace."
  (and (require 'overleaf-workspace nil t) (overleaf-workspace-root)))

(defun overleaf--dispatch-workspace-status ()
  "Describe the workspace of the current buffer for `overleaf-dispatch'."
  (concat (propertize "Workspace" 'face 'transient-heading)
          (when (overleaf--in-workspace-p)
            (propertize (concat "  " (overleaf-workspace-status-line))
                        'face 'transient-inactive-value))))

;;;###autoload (autoload 'overleaf-dispatch "overleaf" nil t)
(transient-define-prefix overleaf-dispatch ()
  "Show the Overleaf commands and the status of the current buffer."
  [:description overleaf--dispatch-status
   ["Connection"
    ("c" "Connect" overleaf-connect)
    ("d" "Disconnect" overleaf-disconnect :inapt-if-not overleaf--connected-p)
    ("f" "Open a project document" overleaf-find-file)
    ("b" "Browse project" overleaf-browse-project :inapt-if-not (lambda () overleaf-project-id))]
   ["Collaboration"
    ("t" overleaf-toggle-track-changes
     :description (lambda () (format "Track changes (%s)" (if overleaf-track-changes "on" "off"))))
    ("a" overleaf-toggle-auto-save
     :description (lambda () (format "Auto-save (%s)" (if overleaf-auto-save "on" "off"))))
    ("g" "Go to a cursor" overleaf-goto-cursor :inapt-if-not overleaf--other-users-p)
    ("u" "List users" overleaf-list-users :inapt-if-not overleaf--other-users-p)]
   ["Login"
    ("l" "Log in" overleaf-login)
    ("L" "Log in with a browser" overleaf-login-via-browser)]]
  [:description overleaf--dispatch-workspace-status
   [("C" "Clone a project" overleaf-workspace-clone)
    ("S" "Status" overleaf-workspace-status :inapt-if-not overleaf--in-workspace-p)
    ("F" "Pull" overleaf-workspace-pull :inapt-if-not overleaf--in-workspace-p)
    ("P" "Push local changes" overleaf-workspace-push :inapt-if-not overleaf--in-workspace-p)]
   [("U" "Upload a file" overleaf-workspace-upload :inapt-if-not overleaf--in-workspace-p)
    ("R" "Resolve a conflict" overleaf-workspace-resolve
     :inapt-if-not (lambda () (and (overleaf--in-workspace-p)
                                   (overleaf-workspace--conflicts (overleaf-workspace-root)))))
    ("W" overleaf-workspace-mode
     :description (lambda () (format "Workspace mode (%s)"
                                     (if (bound-and-true-p overleaf-workspace-mode) "on" "off"))))]])

;;;###autoload
(defvar-keymap overleaf-command-map
  "?" #'overleaf-dispatch
  "m" #'overleaf-dispatch
  "c" #'overleaf-connect
  "d" #'overleaf-disconnect
  "t" #'overleaf-toggle-track-changes
  "s" #'overleaf-toggle-auto-save
  "b" #'overleaf-browse-project
  "f" #'overleaf-find-file
  "g" #'overleaf-goto-cursor
  "l" #'overleaf-list-users)

;;;###autoload
(define-minor-mode overleaf-mode
  "Toggle Overleaf Connection mode.
Interactively with no argument, this command toggles the mode."

  :init-value nil
  :lighter nil ; Use `overleaf--mode-line' instead.

  (if overleaf-mode
      (overleaf--init)
    (setq-local overleaf--mode-line "")
    (force-mode-line-update t)
    (overleaf-disconnect)
    (remove-hook 'kill-buffer-hook #'overleaf-disconnect :local)
    (kill-local-variable 'scroll-conservatively)))



(provide 'overleaf)

;;; overleaf.el ends here
