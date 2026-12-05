;;; gptel-agent-test-compact.el --- Compaction tests -*- lexical-binding: t -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Offline tests for transcript projection and summary replacement.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'gptel-agent)
(require 'gptel-openai)

(defmacro gptel-agent-test-compact--with-copy (&rest body)
  "Run BODY in a transcript copy, then kill it."
  (declare (indent 0) (debug t))
  `(let ((copy (gptel-agent-compact--buffer-copy)))
     (unwind-protect (with-current-buffer copy ,@body)
       (when (buffer-live-p copy) (kill-buffer copy)))))

(ert-deftest gptel-agent-test-compact-transcript ()
  "Preserve conversational roles without native tool protocol."
  (with-temp-buffer
    (setq-local gptel-mode t)
    (insert "Question\n" (propertize "Secret" 'gptel 'ignore)
            (propertize "Answer\n" 'gptel 'response)
            (propertize "(:name \"Read\" :args (:file \"a.txt\"))\ncontents"
                        'gptel '(tool . "id")))
    (let ((original (buffer-substring (point-min) (point-max)))
          (backend (gptel-make-openai "compact-test" :key "unused")))
      (gptel-agent-test-compact--with-copy
        (let ((messages (gptel--parse-buffer backend)))
          (should (member "assistant" (mapcar (lambda (m) (plist-get m :role)) messages)))
          (should (member "user" (mapcar (lambda (m) (plist-get m :role)) messages)))
          (dolist (msg messages)
            (should (member (plist-get msg :role) '("user" "assistant")))
            (should-not (plist-get msg :tool_calls)))
          (should-not (string-search "Secret" (buffer-string)))
          (should (string-search "Name: Read" (buffer-string)))
          (should (string-search "contents" (buffer-string)))))
      (should (equal-including-properties
               original (buffer-substring (point-min) (point-max)))))))

(ert-deftest gptel-agent-test-compact-clipping ()
  "Clip only long results, accounting for trailing whitespace."
  (let ((gptel-agent-compact--max-tool-result-length 10))
    (dolist (result '("short" "1234567890abcdef   \n"))
      (with-temp-buffer
        (insert "Earlier turn\n"
                (propertize (concat "(:name \"Read\" :args nil)\n" result)
                            'gptel '(tool . "id")))
        (gptel-agent-test-compact--with-copy
          (let ((text (buffer-string)))
            (should (string-search "Earlier turn" text))
            (should (string-search "Name: Read" text))
            (if (equal result "short")
                (progn (should (string-search "Result:\nshort" text))
                       (should-not (string-search "omitted" text)))
              (should (string-search
                       "12345\n\n[... 6 characters omitted ...]\n\nbcdef" text)))))))))

(ert-deftest gptel-agent-test-compact-bounds ()
  "Respect narrowing, both region orientations, and a prefix ending at point."
  (with-temp-buffer
    (insert "outside before selected after outside")
    (narrow-to-region 9 31)
    (dolist (reversed '(nil t))
      (let ((transient-mark-mode t))
        (goto-char (if reversed 24 16))
        (set-mark (if reversed 16 24))
        (activate-mark)
        (gptel-agent-test-compact--with-copy
          (should (equal (buffer-string)
                         "<START OF TRANSCRIPT>\nselected\n<END OF TRANSCRIPT>")))))
    (deactivate-mark)
    (goto-char 16)
    (gptel-agent-test-compact--with-copy
      (should (equal (buffer-string)
                     "<START OF TRANSCRIPT>\nbefore \n<END OF TRANSCRIPT>")))))

(ert-deftest gptel-agent-test-compact-replacement ()
  "Dispatch in the copy and replace only the selected source region."
  (with-temp-buffer
    (insert "before selected after")
    (goto-char 8)
    (set-mark 16)
    (let ((transient-mark-mode t) (mark-active t) fsm copy observed)
      (unwind-protect
          (cl-letf (((symbol-function 'gptel--update-status) #'ignore)
                    ((symbol-function 'gptel-request)
                     (lambda (prompt &rest args)
                       (should-not prompt)
                       (should-not (plist-member args :callback))
                       (setq copy (current-buffer)
                             fsm (gptel-make-fsm
                                  :info (list :buffer copy :position (point-marker)
                                              :context (plist-get args :context)
                                              :post nil)))
                       fsm)))
            (gptel-agent-compact
             nil (lambda (_info) (setq observed (buffer-string))))
            ;; Simulate the text and markers produced by default insertion.
            (with-current-buffer copy
              (let ((start (point)))
                (insert (propertize "Summary" 'gptel 'response))
                (put-text-property start (point) 'gptel 'response)
                (plist-put (gptel-fsm-info fsm) :tracking-marker (point-marker))))
            (gptel--fsm-transition fsm 'DONE)
            (should (equal (buffer-string) "before Summary\n after"))
            (should (equal observed (buffer-string)))
            (should (eq (get-text-property 8 'gptel) 'response))
            (should-not (buffer-live-p copy)))
        (when (buffer-live-p copy) (kill-buffer copy))))))

(ert-deftest gptel-agent-test-compact-partial-output ()
  "An error after output starts must not replace the source."
  (with-temp-buffer
    (insert "Original")
    (let ((copy (generate-new-buffer " *compact-test*")) fsm)
      (unwind-protect
          (let ((info (list :buffer copy :position 1
                            :context (cons (current-buffer) '(1 9))
                            :post (list #'gptel-agent-compact--post)
                            :error "Stream failed")))
            (with-current-buffer copy
              (insert "Partial")
              (plist-put info :tracking-marker (point-marker)))
            (setq fsm (gptel-make-fsm :info info))
            (cl-letf (((symbol-function 'gptel--update-status) #'ignore))
              (gptel--fsm-transition fsm 'ERRS))
            (should-not (buffer-live-p copy))
            (should (equal (buffer-string) "Original")))
        (when (buffer-live-p copy) (kill-buffer copy))))))

(provide 'gptel-agent-test-compact)
;;; gptel-agent-test-compact.el ends here
