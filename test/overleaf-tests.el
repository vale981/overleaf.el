;;; overleaf-tests.el --- Overleaf regression tests -*- lexical-binding: t; -*-
;; Run with dependencies initialized and the repository on load-path.
(require 'overleaf)
(require 'ert)

(defmacro oe-buffer (text &rest body)
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,text)
     (setq-local overleaf--buffer (current-buffer))
     (setq-local overleaf--buffer-before-edit-queue ,text)
     (setq-local overleaf--doc-version 0
                 overleaf--server-version 1)
     (buffer-enable-undo)
     (setq buffer-undo-list nil)
     ,@body))

(defun oe-hooks ()
  (add-hook 'before-change-functions #'overleaf--before-change-function nil t)
  (add-hook 'after-change-functions #'overleaf--after-change-function nil t))

(ert-deftest oe-01-load-and-mode ()
  (oe-buffer ""
    (overleaf-mode 1)
    (should overleaf-mode)
    (should (commandp 'overleaf-login-via-browser))
    (should (commandp 'overleaf-find-file))
    (overleaf-mode -1)
    (should-not overleaf-mode)))

(ert-deftest oe-02-remote-chinese-insert-delete ()
  (oe-buffer "Hello 世界\n"
    (overleaf--apply-changes-internal '((:p 6 :d "世界") (:p 6 :i "你好")))
    (should (equal (buffer-string) "Hello 你好\n"))))

(ert-deftest oe-03-invalid-delete-detected ()
  (oe-buffer "abc"
    (should-error (overleaf--apply-changes-internal '((:p 1 :d "missing"))))))

(ert-deftest oe-04-local-typing-roundtrip ()
  (cl-letf (((symbol-function 'websocket-openp) (lambda (_) t)))
    (oe-buffer "\\section{Test}\n中文文本\n"
      (let ((base (buffer-string)))
        (oe-hooks)
        (goto-char (point-max))
        (insert "hello")
        (insert " world")
        (delete-char -5)
        (insert "世界")
        (goto-char (point-min))
        (insert "% comment\n")
        (overleaf-queue-pending-edit (current-buffer))
        (should (overleaf--replay-reproduces-p base overleaf--edit-queue (buffer-string)))))))

(ert-deftest oe-05-random-edit-roundtrip ()
  (let ((state (cl-make-random-state 42)))
    (cl-letf (((symbol-function 'websocket-openp) (lambda (_) t)))
      (dotimes (_ 80)
        (oe-buffer "\\section{Test}\n中文 test\n"
          (let ((base (buffer-string)))
            (oe-hooks)
            (dotimes (_ 35)
              (goto-char (1+ (cl-random (1+ (buffer-size)) state)))
              (if (or (eobp) (= (cl-random 2 state) 0))
                  (insert (nth (cl-random 5 state) '("a" "中" "\n" "{}" "XYZ")))
                (delete-char (1+ (cl-random (min 3 (- (point-max) (point))) state)))))
            (overleaf-queue-pending-edit (current-buffer))
            (should (overleaf--replay-reproduces-p base overleaf--edit-queue (buffer-string)))))))))

(ert-deftest oe-06-merge-diff-edge-cases ()
  (dolist (pair '(("" . "x\n") ("x\n" . "") ("a\nb\n" . "a\nx\nb\n")
                  ("a\nb\n" . "a\n") ("abc" . "xyz")
                  ("中文\n重复\n重复\n尾部" . "开头\n中文\n重复\n变更\n尾部\n")))
    (oe-buffer (car pair)
      (let ((target (current-buffer)))
        (with-temp-buffer
          (insert (cdr pair))
          (overleaf--sync-surgically (current-buffer) target)))
      (should (equal (buffer-string) (cdr pair))))))

(ert-deftest oe-07-remote-operation-no-new-undo ()
  (oe-buffer "abc"
    (overleaf--apply-changes-internal '((:p 1 :i "X")))
    (should-not buffer-undo-list)))

(ert-deftest oe-08-own-replayed-operation-undoable ()
  (oe-buffer "abc"
    (overleaf--apply-changes-internal '((:p 1 :i "X")) t)
    (setq buffer-undo-list (primitive-undo 1 buffer-undo-list))
    (should (equal (buffer-string) "abc"))))

(ert-deftest oe-09-concurrent-nonoverlapping-inserts ()
  (oe-buffer "abLc"
    (setq-local overleaf--buffer-before-edit-queue "abc")
    (setq-local overleaf--edit-queue '((:p 2 :i "L")))
    (let ((reconnected nil))
      (cl-letf (((symbol-function 'overleaf-connect) (lambda () (setq reconnected t))))
        (overleaf--apply-changes '((:p 0 :i "R")) 1 0 nil))
      (should-not reconnected)
      (should (equal (buffer-string) "RabLc")))))

(ert-deftest oe-10-concurrent-overlapping-delete-insert ()
  (oe-buffer "ad"
    (setq-local overleaf--buffer-before-edit-queue "abcd")
    (setq-local overleaf--edit-queue '((:p 1 :d "bc")))
    (let ((reconnected nil))
      (cl-letf (((symbol-function 'overleaf-connect) (lambda () (setq reconnected t))))
        (overleaf--apply-changes '((:p 2 :i "X")) 1 0 nil))
      (should-not reconnected)
      (should (equal (buffer-string) "aXd")))))

(ert-deftest oe-11-websocket-event-normal ()
  (oe-buffer "abc"
    (cl-letf (((symbol-function 'overleaf--send-position-update) #'ignore))
      (overleaf--parse-message nil "5:::{\"name\":\"otUpdateApplied\",\"args\":[{\"op\":[{\"p\":3,\"i\":\"中文\"}],\"v\":1,\"lastV\":0}]}"))
    (should (equal (buffer-string) "abc中文"))))

(ert-deftest oe-12-websocket-event-triple-colon ()
  (oe-buffer "abc"
    (cl-letf (((symbol-function 'overleaf--send-position-update) #'ignore))
      (overleaf--parse-message nil "5:::{\"name\":\"otUpdateApplied\",\"args\":[{\"op\":[{\"p\":3,\"i\":\"::: hello\"}],\"v\":1,\"lastV\":0}]}"))
    (should (equal (buffer-string) "abc::: hello"))))

(ert-deftest oe-13-reconnect-captures-pending-ops ()
  (oe-buffer "aLbc"
    (setq-local overleaf--edit-queue '((:p 1 :i "L"))
                overleaf--buffer-before-edit-queue "abc")
    (overleaf--capture-reconnect-state)
    (should (equal overleaf--reconnect-base-text "abc"))
    (should (overleaf--replay-reproduces-p overleaf--reconnect-base-text
                                         overleaf--reconnect-pending-ops (buffer-string)))
    (should-not (overleaf--replay-reproduces-p "Rabc" overleaf--reconnect-pending-ops (buffer-string)))))

(ert-deftest oe-14-reconnect-conflict-backed-up ()
  (oe-buffer "local edits"
    (let ((file (make-temp-file "overleaf-conflict-" nil ".tex")))
      (setq-local buffer-file-name file)
      (let ((backup (overleaf--local-backup-file)))
        (unwind-protect
            (progn
              (cl-letf (((symbol-function 'run-with-timer) (lambda (&rest _) nil))
                        ((symbol-function 'run-with-idle-timer) (lambda (&rest _) nil)))
                (overleaf--handle-initial-load nil "6:::1+[null,[\"server edits\"],1]"))
              (should (equal (buffer-string) "server edits"))
              (should (equal (with-temp-buffer
                               (insert-file-contents backup)
                               (buffer-string)) "local edits")))
          (delete-file file)
          (when (file-exists-p backup) (delete-file backup)))))))

(defun oe-await (predicate)
  (let ((deadline (+ (float-time) 3)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.01))
    (should (funcall predicate))))

(ert-deftest oe-15-real-loopback-websocket-roundtrip ()
  (let (server peer client errors (remote "abc"))
    (unwind-protect
        (oe-buffer "abc"
          (setq server
                (websocket-server
                 t :host 'local
                 :on-open (lambda (ws) (setq peer ws))
                 :on-message
                 (lambda (ws frame)
                   (let* ((wire (websocket-frame-text frame))
                          (msg (json-parse-string (substring wire (string-match "{" wire))
                                                  :object-type 'plist :array-type 'list)))
                     (when (equal (plist-get msg :name) "applyOtUpdate")
                       (let ((update (cadr (plist-get msg :args))))
                         (dolist (op (plist-get update :op))
                           (let ((p (plist-get op :p)) (i (plist-get op :i)) (d (plist-get op :d)))
                             (if i
                                 (setq remote (concat (substring remote 0 p) i (substring remote p)))
                               (should (equal d (substring remote p (+ p (length d)))))
                               (setq remote (concat (substring remote 0 p) (substring remote (+ p (length d))))))))
                         (websocket-send-text
                          ws (concat "5:::" (json-encode
                                             `(:name "otUpdateApplied" :args
                                               [(:doc "test" :v ,(plist-get update :v) :lastV 0)]))))))))
                 :on-error (lambda (&rest args) (push args errors))))
          (setq client (websocket-open
                        (format "ws://127.0.0.1:%s" (process-contact server :service))
                        :on-message #'overleaf--on-message
                        :on-error (lambda (&rest args) (push args errors))))
          (setq-local overleaf--websocket client)
          (setq-local overleaf-document-id "test")
          (puthash client (current-buffer) overleaf--ws->buffer-table)
          (oe-await (lambda () (and peer (websocket-openp client))))
          (oe-hooks)
          (goto-char (point-max))
          (insert "中文")
          (overleaf--flush-edit-queue (current-buffer))
          (oe-await (lambda () (and (equal remote "abc中文") (null overleaf--edits-in-flight))))
          (setq remote (concat "远端:" remote))
          (websocket-send-text peer
                               (concat "5:::" (json-encode
                                              '(:name "otUpdateApplied" :args
                                                [(:doc "test" :op [(:p 0 :i "远端:")] :v 2 :lastV 1)]))))
          (oe-await (lambda () (equal (buffer-string) remote)))
          (should-not errors)
          (princ (format "\nLOOPBACK RESULT: %s\n" (buffer-string))))
      (when client (remhash client overleaf--ws->buffer-table) (websocket-close client))
      (when server (websocket-server-close server)))))


(defun oe-strict-apply (text ops)
  (dolist (op ops text)
    (let ((p (plist-get op :p)) (i (plist-get op :i)) (d (plist-get op :d)))
      (should (<= 0 p (length text)))
      (setq text
            (if i (concat (substring text 0 p) i (substring text p))
              (should (equal d (substring text p (+ p (length d)))))
              (concat (substring text 0 p) (substring text (+ p (length d)))))))))
(defun oe-random-ops (text state)
  (let (ops)
    (dotimes (_ (1+ (cl-random 6 state)))
      (let* ((p (cl-random (1+ (length text)) state))
             (op (if (or (= p (length text)) (zerop (cl-random 2 state)))
                     (list :p p :i (nth (cl-random 5 state) '("a" "中" "\n" ":::" "XY")))
                   (list :p p :d (substring text p (+ p (1+ (cl-random (- (length text) p) state))))))))
        (setq text (oe-strict-apply text (list op)))
        (push op ops)))
    (nreverse ops)))
(ert-deftest oe-16-ot-convergence-random-sequential-operations ()
  (let ((state (cl-make-random-state 208)))
    (dotimes (_ 1500)
      (let* ((base "abc中文\nabc")
             (a (oe-random-ops base state)) (b (oe-random-ops base state))
             (a-copy (copy-tree a)) (b-copy (copy-tree b))
             (pair (overleaf--transform-pair a b)))
        (should (equal (oe-strict-apply (oe-strict-apply base b) (car pair))
                       (oe-strict-apply (oe-strict-apply base a) (cadr pair))))
        (should (equal a a-copy)) (should (equal b b-copy))))))
(ert-deftest oe-17-inflight-and-queued-concurrent-edits ()
  (let ((state (cl-make-random-state 800)))
    (dotimes (_ 300)
      (let* ((base "abc中文\nabc")
             (flight1 (oe-random-ops base state))
             (flight1-text (oe-strict-apply base flight1))
             (flight2 (oe-random-ops flight1-text state))
             (sent (oe-strict-apply flight1-text flight2))
             (queue (oe-random-ops sent state))
             (remote (oe-random-ops base state))
             (expected (oe-strict-apply (oe-strict-apply base remote)
                                       (overleaf--transform-edits (append flight1 flight2 queue) remote)))
             (reconnected nil))
        (oe-buffer (oe-strict-apply sent queue)
          (setq-local overleaf--buffer-before-edit-queue sent
                      overleaf--edit-queue queue
                      overleaf--edits-in-flight
                      (list (make-overleaf--update :edits flight1 :from-version 0 :to-version 1)
                            (make-overleaf--update :edits flight2 :from-version 1 :to-version 2)))
          (cl-letf (((symbol-function 'overleaf-connect) (lambda () (setq reconnected t))))
            (overleaf--apply-changes remote 1 0 nil))
          (should-not reconnected)
          (should (equal (buffer-string) expected)))))))
(ert-deftest oe-18-merge-generates-exact-replayable-queue ()
  (cl-letf (((symbol-function 'websocket-openp) (lambda (_) t)))
    (oe-buffer "中文\n重复\n重复\n尾部"
      (let ((base (buffer-string)) (target (current-buffer))
            (merged "开头\n中文\n重复\n变更\n尾部\n"))
        (oe-hooks)
        (with-temp-buffer
          (insert merged)
          (overleaf--sync-surgically (current-buffer) target))
        (overleaf-queue-pending-edit target)
        (should (equal (buffer-string) merged))
        (should (equal (oe-strict-apply base overleaf--edit-queue) merged))))))
(ert-deftest oe-19-overlapping-deletions-disagree ()
  (should-error (overleaf--transform-pair '((:p 1 :d "bc")) '((:p 2 :d "X")))))
(ert-deftest oe-20-insertion-tie-and-overlap ()
  (should (equal (overleaf--transform-pair '((:p 1 :i "L")) '((:p 1 :i "R")))
                 '(((:p 1 :i "L")) ((:p 2 :i "R")))))
  (should (equal (overleaf--transform-edits '((:p 1 :d "bc")) '((:p 2 :i "X")))
                 '((:p 1 :d "b") (:p 2 :d "c")))))


(ert-deftest oe-21-rebased-sender-hash-is-not-server-hash ()
  (oe-buffer "abYcd"
    (setq-local overleaf--doc-version 21)
    (let ((reconnected nil))
      (cl-letf (((symbol-function 'overleaf-connect) (lambda () (setq reconnected t))))
        ;; Sender based its deletion on v20 (abcd -> ad); server rebased it
        ;; over v21's insertion, yielding aYd at v22. Hash still describes ad.
        (overleaf--apply-changes '((:p 1 :d "b") (:p 2 :d "c")) 22 20
                                "hash-of-the-senders-ad"))
      (should-not reconnected)
      (should (equal (buffer-string) "aYd")))))

(ert-deftest oe-22-contiguous-hash-mismatch-still-reconnects ()
  (oe-buffer "abc"
    (let ((reconnected nil))
      (cl-letf (((symbol-function 'overleaf-connect) (lambda () (setq reconnected t))))
        (overleaf--apply-changes '((:p 3 :i "d")) 1 0 "incorrect-hash"))
      (should reconnected))))

(ert-deftest oe-23-empty-remote-op-does-not-acknowledge-own-edit ()
  (oe-buffer "aLbc"
    (setq-local overleaf--edits-in-flight
                (list (make-overleaf--update :edits '((:p 1 :i "L")))))
    (cl-letf (((symbol-function 'overleaf--send-position-update) #'ignore))
      (overleaf--handle-event nil "5"
                             "{\"name\":\"otUpdateApplied\",\"args\":[{\"op\":[],\"v\":1,\"lastV\":0}]}"))
    (should (= 1 (length overleaf--edits-in-flight)))
    (should (equal (buffer-string) "aLbc"))
    (should (= overleaf--doc-version 1))))

;;; Characters outside the BMP take two UTF-16 code units in Overleaf.

(ert-deftest oe-astral-hash-uses-utf16-length ()
  ;; Expected value from Overleaf's ShareJsUpdateManager._computeHash in Node.
  (oe-buffer "x 𝑠> 0: 𝐽(𝜔) = 𝜋𝐷(𝜔) ⎧ 中\n"
    (should (equal (overleaf--get-hash) "8eed407cabcd8891f5bcaa50830df08ba47f68a9"))))

(ert-deftest oe-astral-flush-sends-utf16-positions ()
  (cl-letf (((symbol-function 'websocket-openp) (lambda (_) t))
            ((symbol-function 'overleaf--connected-p) (lambda () t))
            ((symbol-function 'overleaf--send-position-update) #'ignore))
    (oe-buffer "𝑠a𝜔"
      (let ((sent nil))
        (cl-letf (((symbol-function 'websocket-send-text) (lambda (_ text) (setq sent text))))
          (oe-hooks)
          (goto-char (point-max))
          (insert "b")
          (goto-char 3)
          (delete-char 1)
          (overleaf--flush-edit-queue (current-buffer)))
        (should (string-match-p (regexp-quote "\"op\":[{\"p\":5,\"i\":\"b\"},{\"p\":3,\"d\":\"𝜔\"}]")
                                sent))
        (should (equal (overleaf--update-edits (car overleaf--edits-in-flight))
                       '((:p 3 :i "b") (:p 2 :d "𝜔"))))))))

(ert-deftest oe-astral-remote-ops-use-utf16-positions ()
  (oe-buffer "𝑠abc"
    (overleaf--apply-changes '((:p 3 :d "b") (:p 4 :i "X")) 1 0 nil t)
    (should (equal (buffer-string) "𝑠acX"))))

(ert-deftest oe-astral-remote-op-with-inflight-astral-insert ()
  ;; The server's text is "𝑠a"; our in-flight insert of 𝜔 is not part of it.
  (oe-buffer "𝜔𝑠a"
    (setq-local overleaf--edits-in-flight
                (list (make-overleaf--update :edits '((:p 0 :i "𝜔")))))
    (overleaf--apply-changes '((:p 3 :i "b")) 1 0 nil t)
    (should (equal (buffer-string) "𝜔𝑠ab"))))

(ert-deftest oe-astral-position-conversion-roundtrip ()
  (let ((state (cl-make-random-state 7))
        (base "a𝑠b𝜔c中\n𝐽"))
    (dotimes (_ 300)
      (let* ((ops (oe-random-ops base state))
             (final (oe-strict-apply base ops))
             (utf16 (overleaf--ops-to-utf16 ops final))
             (text base))
        (cl-loop for op in ops for u in utf16 do
                 (should (= (plist-get u :p)
                            (/ (length (encode-coding-string
                                        (substring text 0 (plist-get op :p)) 'utf-16le))
                               2)))
                 (setq text (oe-strict-apply text (list op))))
        (should (equal (overleaf--convert-op-positions utf16 base nil) ops))))))

(ert-deftest oe-astral-local-insert-replaced-like-server ()
  ;; Overleaf turns each UTF-16 surrogate of an insertion into U+FFFD.
  (cl-letf (((symbol-function 'websocket-openp) (lambda (_) t)))
    (oe-buffer "ab"
      (oe-hooks)
      (goto-char 2)
      (insert "x𝒩y")
      (should (equal (buffer-string) "ax��yb"))
      (should (= (point) 6))
      (overleaf-queue-pending-edit (current-buffer))
      (should (equal overleaf--edit-queue '((:p 1 :i "x��y")))))))

(ert-deftest oe-backspace-run-then-unrelated-deletion ()
  ;; A pending deletion must not absorb a later deletion elsewhere.
  (cl-letf (((symbol-function 'websocket-openp) (lambda (_) t)))
    (oe-buffer "abcdefgh"
      (oe-hooks)
      (goto-char 5)
      (dotimes (_ 4) (delete-char -1))
      (delete-region 2 4)
      (overleaf-queue-pending-edit (current-buffer))
      (should (equal (buffer-string) "eh"))
      (should (equal (oe-strict-apply "abcdefgh" overleaf--edit-queue) "eh")))))

(ert-deftest oe-comment-region-over-astral-text ()
  ;; `combine-change-calls' runs the change hooks without inhibiting
  ;; them, so replacing 𝑠 there must not count as a change of its own.
  (cl-letf (((symbol-function 'websocket-openp) (lambda (_) t)))
    (oe-buffer "Hello 𝑠 world\n"
      (oe-hooks)
      (dlet ((comment-start "% ") (comment-start-skip "%+ *") (comment-end ""))
        (comment-region 1 12))
      (overleaf-queue-pending-edit (current-buffer))
      (should (equal (buffer-string) "% Hello �� wor\nld\n"))
      (should (equal (oe-strict-apply "Hello 𝑠 world\n" overleaf--edit-queue)
                     (buffer-string))))))

(ert-deftest oe-revert-deletes-once ()
  ;; `insert-file-contents' with REPLACE reports an extra empty change.
  (cl-letf (((symbol-function 'websocket-openp) (lambda (_) t)))
    (oe-buffer "one two three\n"
      (oe-hooks)
      (let ((file (make-temp-file "overleaf-revert" nil nil "one three\n")))
        (unwind-protect
            (let ((coding-system-for-read 'utf-8-unix))
              (insert-file-contents file nil nil nil t))
          (delete-file file)))
      (overleaf-queue-pending-edit (current-buffer))
      (should (equal (buffer-string) "one three\n"))
      (should (equal (oe-strict-apply "one two three\n" overleaf--edit-queue)
                     (buffer-string))))))

(defmacro oe-with-sent-update (&rest body)
  "Run BODY with flushing stubbed; the sent message is in ``sent``."
  (declare (indent 0))
  `(let ((sent nil))
     (cl-letf (((symbol-function 'websocket-openp) (lambda (_) t))
               ((symbol-function 'overleaf--connected-p) (lambda () t))
               ((symbol-function 'overleaf--send-position-update) #'ignore)
               ((symbol-function 'websocket-send-text) (lambda (_ text) (setq sent text))))
       ,@body)))

(ert-deftest oe-flush-repairs-misreported-change ()
  ;; `uncomment-region' removes "% " but reports a one-character change.
  (oe-with-sent-update
    (oe-buffer "a\n% b\n"
      (oe-hooks)
      (dlet ((comment-start "% ") (comment-start-skip "%+ *") (comment-end ""))
        (uncomment-region 1 4))
      (should (equal (buffer-string) "a\nb\n"))
      (overleaf--flush-edit-queue (current-buffer))
      (should (string-match-p (regexp-quote "\"op\":[{\"p\":2,\"d\":\"% \"}]") sent)))))

(ert-deftest oe-flush-sends-unseen-changes-as-overleaf-stores-them ()
  ;; A change made with the hooks bypassed is still sent, and text that
  ;; Overleaf would alter is altered in the buffer as well.
  (oe-with-sent-update
    (oe-buffer "a\n"
      (oe-hooks)
      (let ((inhibit-modification-hooks t))
        (goto-char (point-max))
        (insert "𝑠"))
      (overleaf--flush-edit-queue (current-buffer))
      (should (equal (buffer-string) "a\n��"))
      (should (string-match-p (regexp-quote "\"op\":[{\"p\":2,\"i\":\"��\"}]") sent)))))

(ert-deftest oe-replacement-sends-only-changed-text ()
  ;; Re-sending the unchanged 𝑠 would make the server replace it with ��.
  (cl-letf (((symbol-function 'websocket-openp) (lambda (_) t)))
    (oe-buffer "1 𝑠 wo"
      (oe-hooks)
      (upcase-region (point-min) (point-max))
      (overleaf-queue-pending-edit (current-buffer))
      (should (equal (buffer-string) "1 𝑠 WO"))
      (should (equal overleaf--edit-queue '((:p 4 :d "wo") (:p 4 :i "WO")))))))

(ert-deftest oe-one-update-in-flight ()
  ;; A second update sent before the first is acknowledged would carry a
  ;; version the server rebases over our own first update.
  (cl-letf (((symbol-function 'websocket-openp) (lambda (_) t))
            ((symbol-function 'overleaf--connected-p) (lambda () t))
            ((symbol-function 'overleaf--send-position-update) #'ignore)
            ((symbol-function 'run-at-time)
             (lambda (_ _ fn &rest args) (apply fn args))))
    (oe-buffer "abc"
      (let ((sent nil))
        (cl-letf (((symbol-function 'websocket-send-text)
                   (lambda (_ text) (push text sent))))
          (oe-hooks)
          (goto-char (point-max))
          (insert "d")
          (overleaf--flush-edit-queue (current-buffer))
          (insert "e")
          (overleaf--flush-edit-queue (current-buffer))
          (should (= (length sent) 1))
          (should (string-match-p "\"v\":1," (car sent)))
          ;; The server applied it at version 1.
          (overleaf--apply-changes nil 1 nil nil)
          (should (= (length sent) 2))
          (should (string-match-p "\"v\":2," (car sent))))))))

(ert-deftest oe-join-doc-line-resembling-json ()
  ;; A line containing "]," and a digit used to end the regexp's match early.
  (with-temp-buffer
    (setq-local overleaf--buffer (current-buffer))
    (cl-letf (((symbol-function 'run-with-timer) #'ignore))
      (overleaf--handle-initial-load nil "6:::1+[null,[\"$x\\\\in[0,1],2$\",\"null,[\\\"a\\\"],3\"],7,[],{}]"))
    (should (equal (buffer-string) "$x\\in[0,1],2$\nnull,[\"a\"],3"))
    (should (= overleaf--doc-version 6))))

(ert-deftest oe-astral-flush-while-narrowed ()
  (cl-letf (((symbol-function 'websocket-openp) (lambda (_) t))
            ((symbol-function 'overleaf--connected-p) (lambda () t))
            ((symbol-function 'overleaf--send-position-update) #'ignore))
    (oe-buffer "𝑠ab"
      (let ((sent nil))
        (cl-letf (((symbol-function 'websocket-send-text) (lambda (_ text) (setq sent text))))
          (oe-hooks)
          (narrow-to-region 2 4)
          (goto-char (point-max))
          (insert "c")
          (overleaf--flush-edit-queue (current-buffer)))
        (should (string-match-p (regexp-quote "\"op\":[{\"p\":4,\"i\":\"c\"}]") sent))))))

(ert-deftest oe-reconnect-after-lost-acknowledgment ()
  ;; The server applied the in-flight "L" but the acknowledgment was lost;
  ;; only the queued "Q" must be replayed, without a conflict.
  (oe-buffer "aLbcQ"
    (setq-local overleaf--edits-in-flight (list (make-overleaf--update :edits '((:p 1 :i "L"))))
                overleaf--edit-queue '((:p 4 :i "Q"))
                overleaf--buffer-before-edit-queue "aLbc")
    (overleaf--capture-reconnect-state)
    (should (equal overleaf--reconnect-base-text "abc"))
    (let ((conflict nil))
      (cl-letf (((symbol-function 'run-with-timer) (lambda (&rest _) (setq conflict t))))
        (overleaf--handle-initial-load nil "6:::1+[null,[\"aLbc\"],9,[],{}]"))
      (should-not conflict)
      (should (equal (buffer-string) "aLbcQ"))
      (should (equal overleaf--edit-queue '((:p 4 :i "Q")))))))

(ert-deftest oe-first-download-after-capture-is-not-a-conflict ()
  ;; `overleaf--start-connection' captures reconnect state on every
  ;; attempt, including the very first one into an empty buffer.
  (with-temp-buffer
    (setq-local overleaf--buffer (current-buffer))
    (overleaf--capture-reconnect-state)
    (let ((conflict nil))
      (cl-letf (((symbol-function 'run-with-timer) (lambda (&rest _) (setq conflict t)))
                ((symbol-function 'overleaf--save-local-backup)
                 (lambda (_) (setq conflict t) "backup")))
        (overleaf--handle-initial-load nil "6:::1+[null,[\"server text\"],3,[],{}]"))
      (should-not conflict)
      (should (equal (buffer-string) "server text")))))

(ert-deftest oe-remote-edit-before-first-flush-after-download ()
  ;; The queue rewind must go back to the downloaded text, not to the
  ;; buffer's state before the download.
  (cl-letf (((symbol-function 'websocket-openp) (lambda (_) t))
            ((symbol-function 'run-with-timer) #'ignore))
    (with-temp-buffer
      (setq-local overleaf--buffer (current-buffer))
      (overleaf--capture-reconnect-state)
      (overleaf--handle-initial-load nil "6:::1+[null,[\"abc\"],3,[],{}]")
      (oe-hooks)
      (goto-char (point-max))
      (insert "L")
      (let ((reconnected nil))
        (cl-letf (((symbol-function 'overleaf-connect) (lambda () (setq reconnected t))))
          (overleaf--apply-changes '((:p 0 :i "R")) 2 1 nil t))
        (should-not reconnected)
        (should (equal (buffer-string) "RabcL"))))))

(defun oe-join-doc-lines (text)
  "TEXT as the JSON array of UTF-8 byte strings that joinDoc sends."
  (json-encode (vconcat (mapcar (lambda (line)
                                  (decode-coding-string (encode-coding-string line 'utf-8) 'latin-1))
                                (split-string text "\n")))))

(defmacro oe-joined (text version &rest body)
  "Run BODY in a buffer that joined TEXT at server VERSION."
  (declare (indent 2))
  `(cl-letf (((symbol-function 'websocket-openp) (lambda (_) t))
             ((symbol-function 'run-with-timer) #'ignore)
             ((symbol-function 'overleaf--send-position-update) #'ignore))
     (with-temp-buffer
       (setq-local overleaf--buffer (current-buffer) overleaf-document-id "doc")
       (overleaf--capture-reconnect-state)
       (setq-local overleaf--doc-version -2)
       (overleaf--handle-initial-load
        nil (format "6:::1+[null,%s,%d,[],{}]" (oe-join-doc-lines ,text) ,version))
       (oe-hooks)
       ,@body)))

(defun oe-remote-update (op v)
  (overleaf--handle-event
   nil "5" (json-encode `(:name "otUpdateApplied" :args [(:doc "doc" :op ,op :v ,v :lastV ,(1- v))]))))

(ert-deftest oe-update-while-joining-applies-after-load ()
  ;; Broadcasts can arrive between the joinDoc request and its answer.
  (cl-letf (((symbol-function 'run-with-timer) #'ignore)
            ((symbol-function 'overleaf--send-position-update) #'ignore))
    (with-temp-buffer
      (setq-local overleaf--buffer (current-buffer) overleaf-document-id "doc"
                  overleaf--doc-version -2 buffer-read-only t)
      (oe-remote-update [(:p 0 :i "old")] 4)  ; already in the snapshot
      (oe-remote-update [(:p 3 :i "!")] 5)    ; newer than the snapshot
      (overleaf--handle-initial-load nil "6:::1+[null,[\"abc\"],5,[],{}]")
      (should (equal (buffer-string) "abc!"))
      (should (= overleaf--server-version 6)))))

(ert-deftest oe-duplicate-update-is-ignored ()
  (oe-joined "abc" 5
    (oe-remote-update [(:p 0 :i "x")] 4)
    (should (equal (buffer-string) "abc"))
    (oe-remote-update [(:p 0 :i "x")] 5)
    (should (equal (buffer-string) "xabc"))))

(ert-deftest oe-rejoin-catches-up-under-pending-edits ()
  ;; Offline: our "L" was in flight (and reached the server), "Q" queued.
  ;; Meanwhile someone else inserted "R".  No reload, no conflict.
  (oe-joined "abc" 5
    (setq-local overleaf--user-id "old-connection")
    (goto-char 2) (insert "L")
    (overleaf-queue-pending-edit (current-buffer))
    (setq-local overleaf--edits-in-flight
                (list (make-overleaf--update :edits overleaf--edit-queue))
                overleaf--edit-queue nil
                overleaf--buffer-before-edit-queue (buffer-string)
                overleaf--doc-version 5)
    (goto-char (point-max)) (insert "Q")
    (overleaf--capture-reconnect-state)
    (setq-local overleaf--doc-version -2 buffer-read-only t overleaf--user-id "")
    (let ((sent nil) (conflict nil))
      (cl-letf (((symbol-function 'websocket-send-text) (lambda (_ text) (push text sent)))
                ((symbol-function 'overleaf--save-local-backup) (lambda (_) (setq conflict t) "b")))
        (overleaf--send-join-doc 'ws overleaf--reconnect-version)
        (should (string-match-p "\"doc\",5,{" (car sent)))
        (overleaf--handle-initial-load
         nil (concat "6:::1+[null,[\"RaLbc\"],7,"
                     "[{\"op\":[{\"p\":0,\"i\":\"R\"}],\"v\":5,\"meta\":{\"source\":\"other\"}},"
                     "{\"op\":[{\"p\":2,\"i\":\"L\"}],\"v\":6,\"meta\":{\"source\":\"old-connection\"}}],{}]")))
      (should-not conflict)
      (should (equal (buffer-string) "RaLbcQ"))
      (should (equal overleaf--edits-in-flight nil))
      (should (equal overleaf--server-version 7)))))

(ert-deftest oe-rejoin-falls-back-when-history-is-gone ()
  (oe-joined "abc" 5
    (goto-char (point-max)) (insert "Q")
    (overleaf--capture-reconnect-state)
    (setq-local overleaf--doc-version -2 buffer-read-only t)
    (let ((sent nil))
      (cl-letf (((symbol-function 'websocket-send-text) (lambda (_ text) (push text sent))))
        (overleaf--send-join-doc 'ws overleaf--reconnect-version)
        (overleaf--handle-initial-load 'ws "6:::1+[{\"message\":\"missing ops\"}]")
        (should (= (length sent) 2))
        (should (string-match-p "\"doc\",{" (car sent)))
        (overleaf--handle-initial-load 'ws "6:::1+[null,[\"abc\"],9,[],{}]"))
      (should (equal (buffer-string) "abcQ")))))

(ert-deftest oe-rate-limited-join-retries-with-backoff ()
  (oe-with-connection-test
    (setq-local overleaf--websocket 'test-ws)
    (puthash 'test-ws (current-buffer) overleaf--ws->buffer-table)
    (overleaf--handle-event
     'test-ws "5" (concat "{\"name\":\"connectionRejected\",\"args\":[{\"message\":"
                          "\"rate-limit hit when joining project\",\"code\":\"TooManyRequests\"}]}"))
    (should overleaf--reconnect-timer)
    (should-not overleaf--websocket)
    (should (equal overleaf--edit-queue '((:p 3 :i "L"))))))

(ert-deftest oe-failed-join-disconnects ()
  ;; A document deleted or replaced on Overleaf cannot be joined; the
  ;; buffer must not stay read-only on an open socket.
  (oe-with-connection-test
    (let ((warned nil))
      (cl-letf (((symbol-function 'websocket-send-text) #'ignore)
                ((symbol-function 'display-warning)
                 (lambda (_type message &rest _) (setq warned message))))
        (setq-local overleaf--websocket 'test-ws
                    overleaf--connection-token (list 'overleaf-connection)
                    overleaf--doc-version -2
                    buffer-read-only t)
        (overleaf--send-join-doc 'test-ws)
        (overleaf--handle-initial-load
         'test-ws "6:::1+[{\"message\":\"doc updater could not load requested ops\"}]"))
      (should (string-match-p "test-document" warned))
      (should-not buffer-read-only)
      (should-not overleaf--websocket)
      (should-not overleaf--reconnect-timer)
      (should (equal overleaf--edit-queue '((:p 3 :i "L")))))))

(defun oe-undo-after-remote (remote)
  "Type XYZ after \"abc\", receive REMOTE, undo; return (BEFORE AFTER)."
  (oe-joined "abc" 5
    (cl-letf (((symbol-function 'overleaf--connected-p) (lambda () t))
              ((symbol-function 'websocket-send-text) #'ignore)
              ((symbol-function 'run-with-idle-timer) #'ignore))
      (buffer-enable-undo)
      (setq buffer-undo-list nil)
      (goto-char (point-max))
      (undo-boundary)
      (insert "XYZ")
      (undo-boundary)
      (overleaf--flush-edit-queue (current-buffer))
      (overleaf--apply-changes nil 5 nil nil)
      (oe-remote-update remote 6)
      (let ((before (buffer-string)))
        ;; As `overleaf--rebase-undo-before-command' does for `undo'.
        (overleaf--rebase-undo-history)
        (let ((last-command nil)) (undo))
        (list before (buffer-string))))))

(ert-deftest oe-undo-after-remote-edits-removes-own-text ()
  (should (equal (oe-undo-after-remote [(:p 0 :i "RR")]) '("RRabcXYZ" "RRabc")))
  (should (equal (oe-undo-after-remote [(:p 6 :i "RR")]) '("abcXYZRR" "abcRR")))
  (should (equal (oe-undo-after-remote [(:p 0 :d "ab")]) '("cXYZ" "c")))
  ;; A collaborator typing inside our text keeps theirs.
  (should (equal (oe-undo-after-remote [(:p 4 :i "RR")]) '("abcXRRYZ" "abcRR"))))

(ert-deftest oe-undo-history-survives-remote-edit-while-queued ()
  (oe-joined "abc" 5
    (cl-letf (((symbol-function 'run-with-idle-timer) #'ignore))
      (buffer-enable-undo)
      (setq buffer-undo-list nil)
      (goto-char (point-max))
      (undo-boundary) (insert "1") (undo-boundary) (insert "2") (undo-boundary)
      ;; "12" is still queued, unsent, when the remote edit arrives.
      (oe-remote-update [(:p 0 :i "R")] 5)
      (should (equal (buffer-string) "Rabc12"))
      (overleaf--rebase-undo-history)
      (let ((last-command nil)) (undo))
      (should (equal (buffer-string) "Rabc1"))
      (let ((last-command 'undo)) (undo))
      (should (equal (buffer-string) "Rabc")))))

(defun oe-server-text ()
  "The text the server has: the buffer without our unacknowledged edits."
  (overleaf-queue-pending-edit (current-buffer))
  (overleaf--text-before-ops
   (append (cl-mapcan (lambda (u) (copy-sequence (overleaf--update-edits u)))
                      overleaf--edits-in-flight)
           overleaf--edit-queue)
   (overleaf--buffer-string)))

(ert-deftest oe-undo-randomized-keeps-remote-text ()
  ;; Undoing all of our own edits must remove exactly them: no "L" we
  ;; typed survives, every remote "R" does, and the original letters are
  ;; there except those deleted remotely.
  (let ((state (cl-make-random-state 99)) (letters "abcdefghijklmnopqrstuvwxyz"))
    (dotimes (_ 300)
      (oe-joined letters 5
        (cl-letf (((symbol-function 'overleaf--connected-p) (lambda () t))
                  ((symbol-function 'websocket-send-text) #'ignore)
                  ((symbol-function 'run-with-idle-timer) #'ignore)
                  ((symbol-function 'run-at-time) #'ignore))
          (buffer-enable-undo)
          (setq buffer-undo-list nil)
          (let ((v 5) (removed nil) (inserted 0))
            (dotimes (_ 14)
              (pcase (cl-random 5 state)
                (0 (goto-char (1+ (cl-random (1+ (buffer-size)) state)))
                   (insert (if (zerop (cl-random 2 state)) "L" "LL"))
                   (undo-boundary))
                (1 (unless (zerop (buffer-size))
                     (goto-char (1+ (cl-random (buffer-size) state)))
                     (delete-char 1)
                     (undo-boundary)))
                (2 (overleaf--flush-edit-queue (current-buffer))
                   (when overleaf--edits-in-flight
                     (overleaf--apply-changes nil v nil nil)
                     (cl-incf v)))
                (3 (let ((server (oe-server-text)))
                     (oe-remote-update `[(:p ,(cl-random (1+ (length server)) state) :i "R")] v)
                     (cl-incf v) (cl-incf inserted)))
                (4 (let* ((server (oe-server-text))
                          (mine (buffer-string))
                          (candidates (cl-loop for i below (length server)
                                               for c = (aref server i)
                                               when (and (<= ?a c ?z) (seq-contains-p mine c))
                                               collect i)))
                     (when candidates
                       (let ((i (nth (cl-random (length candidates) state) candidates)))
                         (push (aref server i) removed)
                         (oe-remote-update `[(:p ,i :d ,(string (aref server i)))] v)
                         (cl-incf v)))))))
            (overleaf--rebase-undo-history)
            (let ((last-command nil))
              (condition-case nil
                  (while t (undo) (setq last-command 'undo))
                (user-error nil)))
            (let ((text (buffer-string)))
              (should-not (seq-contains-p text ?L))
              (should (= (cl-count ?R text) inserted))
              (should (equal (remove ?R text)
                             (cl-remove-if (lambda (c) (memq c removed)) letters))))))))))

(ert-deftest oe-carriage-returns-become-newlines ()
  ;; Overleaf would store them as line breaks, desynchronising every client.
  (cl-letf (((symbol-function 'websocket-openp) (lambda (_) t)))
    (oe-buffer "xy"
      (oe-hooks)
      (goto-char 2)
      (insert "a\r\nb\rc")
      (should (equal (buffer-string) "xa\nb\ncy"))
      (should (= (point) 7))
      (overleaf-queue-pending-edit (current-buffer))
      (should (equal overleaf--edit-queue '((:p 1 :i "a\nb\nc")))))))

(ert-deftest oe-merge-result-is-sent-as-small-edits ()
  ;; `replace-buffer-contents' announces a single change of the whole
  ;; buffer, which would be sent as deleting and reinserting everything.
  (cl-letf (((symbol-function 'websocket-openp) (lambda (_) t)))
    (let ((doc (mapconcat (lambda (i) (format "line %d" i)) (number-sequence 1 200) "\n")))
      (oe-buffer doc
        (oe-hooks)
        (let ((target (current-buffer)))
          (with-temp-buffer
            ;; Two changes far apart: everything between them is unchanged.
            (insert (replace-regexp-in-string
                     "line 190$" "LINE 190" (replace-regexp-in-string "line 10$" "LINE 10" doc)))
            (overleaf--sync-surgically (current-buffer) target)))
        (overleaf-queue-pending-edit (current-buffer))
        (should (string-match-p "LINE 10\nline 11" (buffer-string)))
        (should (string-match-p "LINE 190" (buffer-string)))
        (should (< (overleaf--ops-size overleaf--edit-queue) 40))))))

(defun oe-merge-lost-history (inflight-reached)
  "Rejoin after the server lost the history; return the merged text.
Locally \"L\" was in flight and \"Q\" queued; someone else prepended
\"R\".  INFLIGHT-REACHED says whether the server applied \"L\"."
  (oe-joined "abc" 5
    (cl-letf (((symbol-function 'websocket-send-text) #'ignore))
      (goto-char 2) (insert "L")
      (overleaf-queue-pending-edit (current-buffer))
      (setq-local overleaf--edits-in-flight
                  (list (make-overleaf--update :edits overleaf--edit-queue))
                  overleaf--edit-queue nil
                  overleaf--buffer-before-edit-queue (buffer-string))
      (goto-char (point-max)) (insert "Q")
      (overleaf--capture-reconnect-state)
      (setq-local overleaf--doc-version -2 buffer-read-only t)
      (overleaf--send-join-doc 'ws overleaf--reconnect-version)
      (overleaf--handle-initial-load 'ws "6:::1+[{\"message\":\"doc updater could not load requested ops\"}]")
      (overleaf--handle-initial-load
       'ws (format "6:::1+[null,[\"%s\"],40,[],{}]" (if inflight-reached "RaLbc" "Rabc")))
      (list (buffer-string) overleaf--edit-queue))))

(ert-deftest oe-rejoin-merges-when-history-is-gone ()
  (cl-letf (((symbol-function 'overleaf--save-local-backup)
             (lambda (_) (error "Unexpected conflict"))))
    (should (equal (oe-merge-lost-history t) '("RaLbcQ" ((:p 5 :i "Q")))))
    (should (equal (oe-merge-lost-history nil) '("RaLbcQ" ((:p 2 :i "L") (:p 5 :i "Q")))))))

(ert-deftest oe-login-cookies-survive-a-restart ()
  (let* ((dir (make-temp-file "oe-cookies" t))
         (overleaf-cookie-file (expand-file-name "sub/cookies.eld" dir))
         (overleaf-cookies nil)
         (overleaf--current-cookies nil)
         (overleaf-url "https://overleaf.example.org"))
    (unwind-protect
        (progn
          (funcall overleaf-save-cookies
                   (prin1-to-string '(("example.org" "overleaf_session2=s3cr3t" nil))))
          (should (= (file-modes overleaf-cookie-file) #o600))
          ;; A new session: nothing in memory, the file remains.
          (setq overleaf-cookies nil overleaf--current-cookies nil)
          (should (equal (overleaf--get-cookies) "overleaf_session2=s3cr3t")))
      (delete-directory dir t))))

(ert-deftest oe-no-cookie-file-keeps-cookies-for-the-session-only ()
  (let ((overleaf-cookie-file nil) (overleaf-cookies nil) (overleaf--current-cookies nil))
    (funcall overleaf-save-cookies (prin1-to-string '(("example.org" "s=1" nil))))
    (should (equal overleaf-cookies '(("example.org" "s=1" nil))))))

(provide 'overleaf-tests)
;;; overleaf-tests.el ends here

(ert-deftest oe-nondocument-ack-does-not-reuse-parser-match-data ()
  (dolist (wire '("6:::3+[]" "6:::4+[null]" "6:::5+[null,{}]"))
    (oe-buffer "local text"
      (cl-letf (((symbol-function 'run-with-timer)
                 (lambda (&rest _) (ert-fail "Unexpected conflict timer")))
                ((symbol-function 'run-with-idle-timer)
                 (lambda (&rest _) (ert-fail "Unexpected initialization timer"))))
        (overleaf--parse-message nil wire))
      (should (equal (buffer-string) "local text"))
      (should (= overleaf--doc-version 0)))))

(ert-deftest oe-first-download-versus-empty-local-conflict ()
  (dolist (kind '(fresh visited reconnect pending))
    (oe-buffer ""
      (pcase kind
        ('visited (setq-local buffer-file-name "/tmp/overleaf-existing-test.tex"))
        ('reconnect (setq-local overleaf--reconnect-base-text "old text"))
        ('pending (setq-local overleaf--reconnect-pending-ops '((:p 0 :d "old")))))
      (let (backup conflicts)
        (cl-letf (((symbol-function 'overleaf--save-local-backup)
                   (lambda (text) (setq backup (list text))))
                  ((symbol-function 'run-with-timer)
                   (lambda (_seconds _repeat fn &rest args)
                     (push (cons fn args) conflicts)))
                  ((symbol-function 'run-with-idle-timer) #'ignore))
          (overleaf--parse-message nil "6:::1+[null,[\"server document\"],9]"))
        (should (equal (buffer-string) "server document"))
        (should (= overleaf--doc-version 8))
        (if (eq kind 'fresh)
            (progn (should-not backup) (should-not conflicts))
          (should (equal backup '("")))
          (should (eq (caar conflicts) 'overleaf--resolve-conflicts)))))))

(ert-deftest oe-user-cursor-xref-and-empty-user-list ()
  (oe-buffer "first\nsecond\n"
    (let ((location (xref-make-overleaf-location (current-buffer) 7))
          (overlay (make-overlay 7 8)))
      (should (= (xref-location-line location) 2))
      (should (= (marker-position (xref-location-marker location)) 7))
      (should (stringp (xref-location-group location)))
      (overlay-put overlay 'name "Test")
      (overlay-put overlay 'email "test@example.invalid")
      (should (stringp (overleaf--format-user-info "test-id" overlay)))
      (setq-local overleaf--user-positions (make-hash-table :test #'equal))
      (cl-letf (((symbol-function 'overleaf--connected-p) (lambda () t)))
        (should-error (overleaf-goto-cursor) :type 'user-error))
      (cl-letf (((symbol-function 'overleaf--connected-p) (lambda () nil)))
        (should-error (overleaf-goto-cursor) :type 'user-error))
      (puthash "test-id" overlay overleaf--user-positions)
      (cl-letf (((symbol-function 'overleaf--connected-p) (lambda () t))
                ((symbol-function 'overleaf--completing-read)
                 (lambda (&rest _) "test-id")))
        (goto-char (point-min))
        (overleaf-goto-cursor)
        (should (= (point) 7)))
      (delete-overlay overlay))))

(defmacro oe-with-connection-test (&rest body)
  (declare (indent 0))
  `(oe-buffer "abcL"
     (setq-local overleaf-url "https://overleaf.invalid"
                 overleaf-project-id "test-project"
                 overleaf-document-id "test-document"
                 overleaf--edit-queue (copy-tree '((:p 3 :i "L")))
                 overleaf--buffer-before-edit-queue "abc")
     (let ((overleaf-cookies "test-only") requests timers)
       (cl-letf (((symbol-function 'overleaf--get-cookies) (lambda () "test-only"))
                 ((symbol-function 'plz)
                  (lambda (_method url &rest options)
                    (push (cons url options) requests) nil))
                 ((symbol-function 'run-with-timer)
                  (lambda (delay repeat fn &rest args)
                    (let ((timer (timer-create)))
                      (push (append (list timer delay repeat fn) args) timers)
                      timer)))
                 ((symbol-function 'run-with-idle-timer) #'ignore)
                 ((symbol-function 'websocket-open) (lambda (&rest _) 'test-ws))
                 ((symbol-function 'websocket-openp) (lambda (ws) (eq ws 'test-ws)))
                 ((symbol-function 'websocket-close) #'ignore))
         (unwind-protect (progn ,@body)
           (overleaf-disconnect))))))

(defun oe-fire-recorded-timer (timer records)
  (let ((record (assq timer records)))
    (should record)
    (apply (nth 3 record) (nthcdr 4 record))))

(ert-deftest oe-network-errors-retry-with-backoff-and-preserve-offline-edits ()
  (oe-with-connection-test
    (oe-hooks)
    (overleaf-connect)
    (should (= (length requests) 1))
    (should (functionp (plist-get (cdar requests) :then)))
    (should buffer-read-only)
    (dolist (code '(28 16))
      (funcall (plist-get (cdar requests) :else)
               (make-plz-error :curl-error (list code)))
      (should-not buffer-read-only)
      (should (equal (buffer-string) "abcL"))
      (should (equal overleaf--edit-queue '((:p 3 :i "L"))))
      (should (= (nth 1 (assq overleaf--reconnect-timer timers))
                 (if (= code 28) 1 2)))
      (oe-fire-recorded-timer overleaf--reconnect-timer timers))
    ;; Fail the second HTTP stage too, then type while waiting for retry.
    (funcall (plist-get (cdar requests) :then) (make-plz-response :headers nil))
    (funcall (plist-get (cdar requests) :else) (make-plz-error :curl-error '(28)))
    (should (= (nth 1 (assq overleaf--reconnect-timer timers)) 4))
    (goto-char (point-max)) (insert "X")
    (oe-fire-recorded-timer overleaf--reconnect-timer timers)
    (should (overleaf--replay-reproduces-p
             overleaf--reconnect-base-text overleaf--reconnect-pending-ops "abcLX"))
    (funcall (plist-get (cdar requests) :then) (make-plz-response :headers nil))
    (let ((late-error (plist-get (cdar requests) :else)))
      (funcall (plist-get (cdar requests) :then)
               (make-plz-response :body "session:60:60:websocket"))
      (should (eq overleaf--websocket 'test-ws))
      (cl-letf (((symbol-function 'overleaf--flush-edit-queue) #'ignore))
        (overleaf--parse-message 'test-ws "6:::1+[null,[\"abc\"],5]"))
      (should (equal (buffer-string) "abcLX"))
      (should-not buffer-read-only)
      (should (= overleaf--reconnect-delay 1))
      (should-not overleaf--connection-timeout)
      (should-not overleaf--connection-token)
      (funcall late-error (make-plz-error :curl-error '(16)))
      (should-not overleaf--reconnect-timer)
      (should (eq overleaf--websocket 'test-ws)))))

(ert-deftest oe-close-callback-only-schedules-and-ignores-stale-socket ()
  (oe-with-connection-test
    (setq overleaf--websocket 'test-ws)
    (puthash 'stale (current-buffer) overleaf--ws->buffer-table)
    (overleaf--on-close 'stale)
    (should (eq overleaf--websocket 'test-ws))
    (should-not overleaf--reconnect-timer)
    (puthash 'test-ws (current-buffer) overleaf--ws->buffer-table)
    (overleaf--on-close 'test-ws)
    (should-not requests)
    (should-not overleaf--websocket)
    (should overleaf--reconnect-timer)
    (let ((timer overleaf--reconnect-timer))
      (overleaf--on-close 'test-ws)
      (should (eq timer overleaf--reconnect-timer))
      (overleaf-disconnect)
      (oe-fire-recorded-timer timer timers)
      (should-not requests)
      (should-not buffer-read-only)
      (should (equal overleaf--edit-queue '((:p 3 :i "L")))))))

(ert-deftest oe-cancel-in-progress-ignores-late-http-and-watchdog ()
  (oe-with-connection-test
    (overleaf-connect)
    (let ((request (car requests)) (watchdog overleaf--connection-timeout))
      (overleaf-disconnect)
      (funcall (plist-get (cdr request) :then) (make-plz-response))
      (funcall (plist-get (cdr request) :else) (make-plz-error :curl-error '(28)))
      (oe-fire-recorded-timer watchdog timers)
      (should (= (length requests) 1))
      (should-not overleaf--reconnect-timer)
      (should-not overleaf--websocket)
      (should-not buffer-read-only))))

(ert-deftest oe-watchdog-retries-incomplete-websocket-handshake ()
  (oe-with-connection-test
    (overleaf-connect)
    (funcall (plist-get (cdar requests) :then) (make-plz-response))
    (funcall (plist-get (cdar requests) :then)
             (make-plz-response :body "session:60:60:websocket"))
    (oe-fire-recorded-timer overleaf--connection-timeout timers)
    (should-not overleaf--websocket)
    (should-not (gethash 'test-ws overleaf--ws->buffer-table))
    (should overleaf--reconnect-timer)
    (should-not buffer-read-only)
    (should (equal overleaf--edit-queue '((:p 3 :i "L"))))))

(ert-deftest oe-authentication-failure-stops-retrying ()
  (oe-with-connection-test
    (overleaf-connect)
    (funcall (plist-get (cdar requests) :else)
             (make-plz-error :response (make-plz-response :status 403)))
    (should-not overleaf--reconnect-timer)
    (should-not overleaf--connection-token)
    (should-not buffer-read-only)))

(ert-deftest oe-retry-backoff-capped-and-killed-buffer-does-not-reconnect ()
  (oe-with-connection-test
    (let ((buffer (generate-new-buffer " *overleaf-kill-test*")))
      (with-current-buffer buffer
        (overleaf-mode 1)
        (setq overleaf--reconnect-delay 60)
        (overleaf--schedule-reconnect)
        (should (= overleaf--reconnect-delay 60))
        (let ((timer overleaf--reconnect-timer))
          (kill-buffer buffer)
          (oe-fire-recorded-timer timer timers))))
    (should-not requests)))

(ert-deftest oe-unnamed-conflict-keeps-local-backup-even-without-ediff ()
  (oe-buffer "offline edits"
    (let (backup)
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'run-with-timer) #'ignore)
                      ((symbol-function 'run-with-idle-timer) #'ignore))
              (let ((real-backup (symbol-function 'overleaf--save-local-backup)))
                (cl-letf (((symbol-function 'overleaf--save-local-backup)
                           (lambda (text) (setq backup (funcall real-backup text)))))
                  (overleaf--handle-initial-load nil "6:::1+[null,[\"server changed\"],5]"))))
            (should (equal (buffer-string) "server changed"))
            (should (equal (with-current-buffer backup (buffer-string)) "offline edits")))
        (when (get-buffer backup)
          (with-current-buffer backup (set-buffer-modified-p nil))
          (kill-buffer backup))))))

(ert-deftest oe-websocket-open-failure-preserves-inflight-and-queued-edits ()
  (oe-with-connection-test
    (erase-buffer) (insert "abcFL")
    (setq overleaf--edit-queue (list (list :p 4 :i "L"))
          overleaf--buffer-before-edit-queue "abcF"
          overleaf--edits-in-flight
          (list (make-overleaf--update :edits (list (list :p 3 :i "F")))))
    (overleaf-connect)
    (funcall (plist-get (cdar requests) :then) (make-plz-response))
    (cl-letf (((symbol-function 'websocket-open)
               (lambda (&rest _) (signal 'file-error '("Network unreachable")))))
      (funcall (plist-get (cdar requests) :then)
               (make-plz-response :body "session:60:60:websocket")))
    (should overleaf--reconnect-timer)
    (should (equal (buffer-string) "abcFL"))
    (should (= (length overleaf--edits-in-flight) 1))
    (should (= (length overleaf--edit-queue) 1))
    (oe-fire-recorded-timer overleaf--reconnect-timer timers)
    (should (overleaf--replay-reproduces-p
             overleaf--reconnect-base-text overleaf--reconnect-pending-ops "abcFL"))))

(ert-deftest oe-real-http-negotiation-is-asynchronous-and-cancellable ()
  (let (server clients curl tick)
    (unwind-protect
        (oe-buffer "abc"
          ;; Accept TCP but never reply to HTTP, as with a sleeping network.
          (setq server (make-network-process
                        :name "overleaf-http-blackhole" :server t :service t
                        :host "127.0.0.1" :family 'ipv4 :noquery t
                        :filter #'ignore
                        :log (lambda (_server client _message) (push client clients))))
          (setq-local overleaf-url (format "http://127.0.0.1:%s"
                                           (process-contact server :service))
                      overleaf-project-id "test-project"
                      overleaf-document-id "test-document")
          (let ((overleaf-cookies "test-only"))
            (cl-letf (((symbol-function 'overleaf--get-cookies) (lambda () "test-only")))
              (overleaf-connect)))
          (setq curl overleaf--http-process)
          (should (process-live-p curl))
          (run-with-timer 0.01 nil (lambda () (setq tick t)))
          (oe-await (lambda () tick))
          (should (process-live-p curl))
          (overleaf-disconnect)
          (should-not (process-live-p curl))
          (should-not overleaf--connection-token)
          (should-not overleaf--connection-timeout)
          (should-not overleaf--reconnect-timer)
          (should-not buffer-read-only)
          (should (equal (buffer-string) "abc")))
      (dolist (process (cons server clients))
        (when (process-live-p process) (delete-process process))))))

(ert-deftest oe-file-selection-pauses-watchdog-and-rejects-cancelled-connection ()
  (dolist (cancel '(nil t))
    (oe-with-connection-test
      (overleaf-connect)
      (setq overleaf-document-id nil overleaf--websocket 'test-ws)
      (let (sent)
        (cl-letf (((symbol-function 'overleaf--get-files) #'ignore)
                  ((symbol-function 'overleaf--completing-read)
                   (lambda (&rest _)
                     (should-not overleaf--connection-timeout)
                     (when cancel (overleaf-disconnect))
                     "chosen-document"))
                  ((symbol-function 'websocket-send-text)
                   (lambda (_ws message) (setq sent message))))
          (overleaf--handle-event 'test-ws "5" "{\"name\":\"joinProjectResponse\",\"args\":[{}]}"))
        (if cancel
            (progn (should-not sent) (should-not overleaf--connection-timeout))
          (should (string-match-p "joinDoc" sent))
          (should overleaf--connection-timeout))))))
