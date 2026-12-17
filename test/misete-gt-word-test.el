;;; misete-gt-word-test.el --- Tests for playing single words  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Words in the transcript buffer.  The unit tests put yomikun-gt's
;; text properties on the text by hand.  The integration test runs the
;; real yomikun-gt and MeCab; it is opt-in, because both are configured
;; outside this package:
;;
;;   MISETE_GT_YOMIKUN_LOAD_PATH  directories to add to `load-path',
;;                                separated by colons: yomikun-gt and
;;                                its dependencies (emacsql, pos-tip)
;;   MISETE_GT_MECAB_DICT_DIR     MeCab's UniDic dictionary directory
;;   MISETE_GT_MECAB_BINARY       the mecab program (default "mecab")
;;
;; Without them the integration test is skipped.  It uses a temporary
;; word-status database, never the user's.

;;; Code:

(require 'misete-gt-test-helpers)

(defmacro misete-gt-test-with-text (text runs &rest body)
  "Run BODY in a reader buffer whose transcript is TEXT timed by RUNS.
RUNS is a list of (RUN-TEXT FROM TO).  yomikun-gt is not used."
  (declare (indent 2) (debug t))
  `(misete-gt-test-with-library
    (let ((misete-gt-use-yomikun nil))
      (make-directory (expand-file-name "cohere" (misete-gt-video-directory "v1")) t)
      (misete-gt-write-json
       (misete-gt-transcript-file "v1")
       `((transcription
          . [((text . ,,text)
              (words . ,(vconcat (mapcar (lambda (run)
                                           `((text . ,(nth 0 run))
                                             (offsets (from . ,(nth 1 run))
                                                      (to . ,(nth 2 run)))))
                                         ,runs))))])))
      (misete-gt-write-source "v1" '((id . "v1") (video . "v1.mp4")))
      (let ((buffer (misete-gt-open "v1")))
        (unwind-protect (with-current-buffer buffer ,@body)
          (kill-buffer buffer))))))

(ert-deftest misete-gt-test-word-range-from-yomikun ()
  "The word at point is yomikun-gt's morph, from its begin to its end."
  (misete-gt-test-with-text "皆さんこんにちは。" '(("皆さん" 0 300) ("こんにちは。" 400 1000))
                            (let ((inhibit-read-only t))
                              ;; What yomikun-gt puts on the morph 皆 (positions 1-2).
                              (add-text-properties 1 2 '(yomikun-gt-morph t begin 1 end 2))
                              (add-text-properties 2 4 '(yomikun-gt-morph t begin 2 end 4)))
                            (should (equal (misete-gt-reader-word-range 1) '(1 . 2)))
                            (should (equal (misete-gt-reader-word-range 3) '(2 . 4)))
                            (should (equal (misete-gt-reader-range-time (misete-gt-reader-word-range 1)) '(0 . 100)))
                            (should (equal (misete-gt-reader-range-time (misete-gt-reader-word-range 3)) '(100 . 300)))))

(ert-deftest misete-gt-test-word-range-latin ()
  "A word yomikun-gt leaves alone is the word around point."
  (misete-gt-test-with-text "iPad Proです。" '(("iPad" 0 400) ("Proです。" 600 1400))
                            (goto-char (point-min))
                            (should (equal (misete-gt-reader-word-range) (cons (point-min) (+ (point-min) 4))))
                            (should (equal (misete-gt-reader-range-time (misete-gt-reader-word-range)) '(0 . 400)))))

(ert-deftest misete-gt-test-play-time-padding ()
  "Padding widens the time played; negative padding narrows it."
  (let ((misete-gt-play-padding-before 50) (misete-gt-play-padding-after 0))
    (should (equal (misete-gt-reader-play-time '(1000 . 1300)) '(950 . 1300)))
    (should (equal (misete-gt-reader-play-time '(20 . 300)) '(0 . 300))))
  (let ((misete-gt-play-padding-before 50) (misete-gt-play-padding-after -10))
    (should (equal (misete-gt-reader-play-time '(1000 . 1300)) '(950 . 1290))))
  (let ((misete-gt-play-padding-before -100) (misete-gt-play-padding-after -100))
    ;; Never shorter than 10 ms.
    (should (equal (misete-gt-reader-play-time '(1000 . 1150)) '(1100 . 1110)))))

(ert-deftest misete-gt-test-define-and-translate ()
  "RET, t and c call the configured commands, and report missing ones."
  (misete-gt-test-with-text "はい。いいえ。" '(("はい。" 0 300) ("いいえ。" 500 900))
    (let* ((called nil)
           (misete-gt-define-command (lambda () (interactive) (push 'define called)))
           (misete-gt-translate-command (lambda () (interactive) (push 'translate called)))
           (misete-gt-translate-clear-command (lambda () (interactive) (push 'clear called))))
      (should (eq (keymap-lookup misete-gt-reader-mode-map "d") #'misete-gt-define))
      (should (eq (keymap-lookup misete-gt-reader-mode-map "t") #'misete-gt-translate))
      (should (eq (keymap-lookup misete-gt-reader-mode-map "c") #'misete-gt-translate-clear))
      (should (eq (keymap-lookup misete-gt-reader-mode-map ".") #'misete-gt-play-phrase))
      (misete-gt-define)
      (misete-gt-translate)
      (misete-gt-translate-clear)
      (should (equal called '(clear translate define))))
    (let ((misete-gt-define-command 'misete-gt-no-such-command))
      (should-error (misete-gt-define) :type 'user-error))))

(ert-deftest misete-gt-test-reader-key-layout ()
  "The reader moves and plays; RET defines; S-RET plays the sentence; s and g do nothing."
  (should (eq (keymap-lookup misete-gt-reader-mode-map "RET") #'misete-gt-define))
  (should (eq (keymap-lookup misete-gt-reader-mode-map "S-<return>") #'misete-gt-play-sentence))
  (should (eq (keymap-lookup misete-gt-reader-mode-map "n") #'misete-gt-next-sentence))
  (should (eq (keymap-lookup misete-gt-reader-mode-map "p") #'misete-gt-previous-sentence))
  (should-not (keymap-lookup misete-gt-reader-mode-map "s"))
  (should (eq (keymap-lookup misete-gt-reader-mode-map "g") #'undefined)))

(defvar yomikun-gt-minor-map)

(ert-deftest misete-gt-test-keys-do-not-overlap-yomikun ()
  "No key means one thing in the reader and another in yomikun-gt's mode.
Keys bound in both must call the same command, or the reader's command
that calls it (definition and translation)."
  (misete-gt-test--yomikun-setup)
  (let ((same '((misete-gt-define . yomikun-gt-dict-define-at-point)
                (misete-gt-translate . immersive-translate-paragraph)
                (misete-gt-translate-clear . immersive-translate-clear)))
        (clashes nil))
    (map-keymap
     (lambda (event yomikun-command)
       (let* ((key (key-description (vector event)))
              (reader-command (keymap-lookup misete-gt-reader-mode-map key)))
         (when (and reader-command (commandp reader-command)
                    (not (eq reader-command yomikun-command))
                    (not (eq (alist-get reader-command same) yomikun-command)))
           (push (list key reader-command yomikun-command) clashes))))
     yomikun-gt-minor-map)
    (should-not clashes)))

(ert-deftest misete-gt-test-word-range-none ()
  "On an empty line there is no word."
  (misete-gt-test-with-text "はい。いいえ。" '(("はい。" 0 300) ("いいえ。" 500 900))
                            (goto-char (point-min))
                            (end-of-line)
                            (forward-char 1)
                            (should-not (misete-gt-reader-word-range))
                            (should-error (misete-gt-play-word) :type 'user-error)))

;;;; With the real yomikun-gt

(defun misete-gt-test--yomikun-setup ()
  "Make yomikun-gt available from the environment, or skip the test."
  (let ((path (getenv "MISETE_GT_YOMIKUN_LOAD_PATH"))
        (dict (getenv "MISETE_GT_MECAB_DICT_DIR")))
    (unless (and path dict)
      (ert-skip "Set MISETE_GT_YOMIKUN_LOAD_PATH and MISETE_GT_MECAB_DICT_DIR"))
    (dolist (dir (split-string path ":" t))
      (add-to-list 'load-path dir))
    (unless (require 'yomikun-gt nil t)
      (ert-skip "yomikun-gt cannot be loaded from MISETE_GT_YOMIKUN_LOAD_PATH"))
    (misete-gt-test-skip-unless-programs (or (getenv "MISETE_GT_MECAB_BINARY") "mecab"))
    (message "test-env: yomikun-gt from %s" (locate-library "yomikun-gt"))))

(defvar yomikun-gt-mecab-binary)
(defvar yomikun-gt-mecab-dict-dir)
(defvar yomikun-gt-mecab-dict-type)
(defvar yomikun-gt-db-status-file)
(defvar yomikun-gt-db-dict-file)
(defvar yomikun-gt-minor-mode)
(defvar yomikun-gt-auto-help)
(defvar yomikun-gt-db-status)
(declare-function yomikun-gt-db-status-create "ext:yomikun-gt-db")
(declare-function emacsql-close "ext:emacsql")

(ert-deftest misete-gt-test-word-yomikun ()
  "yomikun-gt splits the transcript into words without changing it."
  (misete-gt-test--yomikun-setup)
  (let* ((db-dir (make-temp-file "misete-gt-yomikun-" t))
         (yomikun-gt-mecab-binary (or (getenv "MISETE_GT_MECAB_BINARY") "mecab"))
         (yomikun-gt-mecab-dict-dir (getenv "MISETE_GT_MECAB_DICT_DIR"))
         (yomikun-gt-mecab-dict-type 'unidic)
         (yomikun-gt-db-status-file (expand-file-name "status.db" db-dir))
         (yomikun-gt-db-status nil)
         ;; No dictionary database: compound detection is skipped.
         (yomikun-gt-db-dict-file nil))
    (unwind-protect
        (progn
          (yomikun-gt-db-status-create)
          (misete-gt-test-with-library
           (make-directory (expand-file-name "cohere" (misete-gt-video-directory "v1")) t)
           (copy-file (misete-gt-test-fixture "plain-40s.json") (misete-gt-transcript-file "v1"))
           (misete-gt-write-source "v1" '((id . "v1") (video . "v1.mp4")))
           (let ((plain (let ((misete-gt-use-yomikun nil))
                          (with-current-buffer (misete-gt-open "v1")
                            (prog1 (buffer-string) (kill-buffer)))))
                 (buffer (misete-gt-open "v1")))
             (unwind-protect
                 (with-current-buffer buffer
                   ;; yomikun-gt's mode is on, with its keys.
                   (should yomikun-gt-minor-mode)
                   (should (eq (key-binding "k") 'yomikun-gt-mark-at-point-as-known))
                   (should (eq (key-binding "n") #'misete-gt-next-sentence))
                   ;; Its auto-help is off here: point follows the audio.
                   (should-not yomikun-gt-auto-help)
                   ;; Words are indexed for following, こんにちは at its own time.
                   (should (< 50 (length misete-gt-reader--word-times)))
                   (let ((entry (seq-find (lambda (e) (equal (buffer-substring-no-properties (car (cddr e)) (cdr (cddr e))) "こんにちは"))
                                          misete-gt-reader--word-times)))
                     (should entry)
                     (should (equal (misete-gt-reader-word-at-time (car entry)) (cddr entry))))
                   ;; The text is unchanged, and so are the times.
                   (should (equal (buffer-substring-no-properties (point-min) (point-max))
                                  (substring-no-properties plain)))
                   (should (seq-every-p
                            (lambda (pos)
                              (or (eq (char-after pos) ?\n)
                                  (get-text-property pos 'misete-gt-start)))
                            (number-sequence (point-min) (1- (point-max)))))
                   ;; こんにちは is one word, inside the first sentence.
                   (goto-char (point-min))
                   (search-forward "こんにちは")
                   (let ((word (misete-gt-reader-word-range (- (point) 2))))
                     (should (equal (buffer-substring-no-properties (car word) (cdr word))
                                    "こんにちは"))
                     (let ((time (misete-gt-reader-range-time word))
                           (sentence (misete-gt-reader-range-time
                                      (misete-gt-reader-range 'misete-gt-sentence (car word)))))
                       (should (< (car time) (cdr time)))
                       (should (<= (car sentence) (car time)))
                       (should (<= (cdr time) (cdr sentence)))))
                   (should (< 50 (seq-count (lambda (pos) (eq (get-text-property pos 'begin) pos))
                                            (number-sequence (point-min) (1- (point-max)))))))
               (kill-buffer buffer)))))
      (when yomikun-gt-db-status (emacsql-close yomikun-gt-db-status))
      (delete-directory db-dir t))))

(provide 'misete-gt-word-test)

;;; misete-gt-word-test.el ends here
