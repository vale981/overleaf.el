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
    (oe-live-wait (lambda () (oe-live-ready-p buffer)) 30 (list 'connect name))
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

(defmacro oe-live-session (names &rest body)
  "Run BODY with a client buffer connected for each symbol in NAMES.
Fail on warnings or conflict backups, and restore the document after."
  (declare (indent 1))
  `(progn
     (skip-unless (oe-live-configured-p))
     (let ((oe-live--problems nil) (inhibit-message t) ,@(mapcar #'list names))
       (cl-letf (((symbol-function 'overleaf--get-cookies)
                  (lambda () (oe-live-env "OVERLEAF_TEST_COOKIES")))
                 ((symbol-function 'overleaf--warn)
                  (lambda (&rest args) (push (apply #'format args) oe-live--problems)))
                 ((symbol-function 'overleaf--save-local-backup)
                  (lambda (_) (push 'conflict oe-live--problems) "backup")))
         (let (original)
           (unwind-protect
               (progn
                 ,@(cl-loop for n in names
                            collect `(setq ,n (oe-live-connect ,(format " *oe-live-%s*" n))))
                 (setq original (oe-live-text ,(car names)))
                 ,@body
                 (oe-live-settle (list ,@names))
                 (should (equal (oe-live-server-text) (oe-live-text ,(car names))))
                 (should-not oe-live--problems))
             (when (and original (buffer-live-p ,(car names)))
               (with-current-buffer ,(car names)
                 (let ((inhibit-read-only t))
                   (with-temp-buffer
                     (insert original)
                     (overleaf--sync-surgically (current-buffer) ,(car names)))))
               (ignore-errors (oe-live-settle (list ,(car names)))))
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

(provide 'overleaf-live-tests)
;;; overleaf-live-tests.el ends here
