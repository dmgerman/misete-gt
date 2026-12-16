;;; misete-gt-process-test.el --- Tests for misete-gt-process  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Running programs in the background, with sh as the program.

;;; Code:

(require 'misete-gt-test-helpers)

(defun misete-gt-test--run (command &optional directory)
  "Run COMMAND with `misete-gt-process-run'; return (STATUS OUT ERR)."
  (let ((result nil))
    (misete-gt-process-run "test" command
                           (lambda (status out err) (setq result (list status out err)))
                           directory)
    (misete-gt-test-wait (lambda () result))
    result))

(ert-deftest misete-gt-test-process-output ()
  "Standard output and standard error are returned separately."
  (should (equal (misete-gt-test--run '("sh" "-c" "echo out; echo err >&2"))
                 '(0 "out\n" "err\n"))))

(ert-deftest misete-gt-test-process-failure ()
  "A failing program gives its exit status, and the failure is logged."
  (let ((result (misete-gt-test--run '("sh" "-c" "echo broken >&2; exit 3"))))
    (should (equal (car result) 3))
    (should (equal (nth 2 result) "broken\n"))
    (with-current-buffer misete-gt-process-log-buffer
      (should (string-match-p "failed with status 3\nbroken" (buffer-string))))))

(ert-deftest misete-gt-test-process-directory ()
  "The program runs in the directory given."
  (let ((dir (file-truename (make-temp-file "misete-gt-proc-" t))))
    (unwind-protect
        (should (equal (string-trim (nth 1 (misete-gt-test--run '("pwd") dir)))
                       (directory-file-name dir)))
      (delete-directory dir t))))

(ert-deftest misete-gt-test-process-utf-8 ()
  "Japanese output is decoded as UTF-8."
  (should (equal (nth 1 (misete-gt-test--run '("printf" "日本語")))
                 "日本語")))

(ert-deftest misete-gt-test-process-missing ()
  "Programs not installed are reported; installed ones are not."
  (should (equal (misete-gt-process-missing '("sh" "misete-gt-no-such-program"))
                 '("misete-gt-no-such-program"))))

(ert-deftest misete-gt-test-process-tail ()
  "The last lines of a text are returned."
  (should (equal (misete-gt-process-tail "a\nb\nc\n" 2) "b\nc"))
  (should (equal (misete-gt-process-tail "only" 3) "only")))

(provide 'misete-gt-process-test)

;;; misete-gt-process-test.el ends here
