;;; misete-gt-subtitles-test.el --- Tests for misete-gt-subtitles  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Subtitle files read into cues and transcripts, on synthetic fixtures
;; (no real subtitles): the TTML one copies the structure of Netflix's
;; (ticks, ruby, line breaks, a speaker label, music, a sound).

;;; Code:

(require 'misete-gt-test-helpers)

(defun misete-gt-test--cue-texts (cues)
  "Return the texts of CUES."
  (mapcar (lambda (c) (plist-get c :text)) cues))

(ert-deftest misete-gt-test-subtitles-srt ()
  "SRT cues: times in milliseconds, lines kept."
  (let ((cues (misete-gt-subtitles-read (misete-gt-test-fixture "subtitles.srt"))))
    (should (equal (misete-gt-test--cue-texts cues)
                   '("♪～" "山田さん　おはよう" "今日は\nいい天気ですね")))
    (should (equal (mapcar (lambda (c) (list (plist-get c :start) (plist-get c :end))) cues)
                   '((1000 2500) (3000 5250) (6000 8125))))))

(ert-deftest misete-gt-test-subtitles-vtt ()
  "WebVTT cues: header, notes, settings, short times and tags are handled."
  (let ((cues (misete-gt-subtitles-read (misete-gt-test-fixture "subtitles.vtt"))))
    (should (equal (misete-gt-test--cue-texts cues)
                   '("♪～" "山田さん　おはよう" "今日は\nいい天気ですね")))
    (should (equal (plist-get (nth 1 cues) :start) 3000))))

(ert-deftest misete-gt-test-subtitles-ttml ()
  "TTML cues: ticks, line breaks, and furigana left out of the text."
  (let ((cues (misete-gt-subtitles-read (misete-gt-test-fixture "subtitles.ttml"))))
    (should (equal (misete-gt-test--cue-texts cues)
                   '("♪～" "（先生）山田さん　おはよう" "今日は\nいい天気ですね" "（犬の鳴き声）")))
    (should (equal (mapcar (lambda (c) (list (plist-get c :start) (plist-get c :end))) cues)
                   '((1000 2500) (3000 5250) (6000 8125) (9000 10000))))
    ;; The reading やまだ is not in the text.
    (should-not (seq-some (lambda (c) (string-match-p "やまだ" (plist-get c :text))) cues))))

(ert-deftest misete-gt-test-subtitles-descriptions ()
  "Sound and music cues are recognised, and hidden on request."
  (let ((cues (misete-gt-subtitles-read (misete-gt-test-fixture "subtitles.ttml"))))
    (should (equal (mapcar (lambda (c) (and (misete-gt-subtitles-description-p c) t)) cues)
                   '(t nil nil t)))
    (let ((misete-gt-subtitles-hide-descriptions t))
      (should (equal (length (misete-gt-transcript-units (misete-gt-subtitles-transcript cues))) 2)))))

(ert-deftest misete-gt-test-subtitles-transcript ()
  "Each cue is a sentence; its characters have its times; phrases are whole cues."
  (let* ((tr (misete-gt-subtitles-transcript
              (misete-gt-subtitles-read (misete-gt-test-fixture "subtitles.srt"))))
         (sentences (misete-gt-transcript-sentences tr)))
    (should (misete-gt-transcript-cue-timed tr))
    (should (equal (mapcar (lambda (s) (substring (misete-gt-transcript-text tr) (car s) (cdr s)))
                           sentences)
                   '("♪～" "山田さん　おはよう" "今日は いい天気ですね")))
    (should (equal (misete-gt-transcript-range-time tr (nth 2 sentences)) '(6000 . 8125)))
    (should (equal (misete-gt-transcript-phrases tr (nth 2 sentences)) (list (nth 2 sentences))))))

(defmacro misete-gt-test-with-subtitled (transcribed &rest body)
  "Run BODY in the reader of a video with subtitles (and a transcript if TRANSCRIBED)."
  (declare (indent 1) (debug t))
  `(misete-gt-test-with-library
     (let ((misete-gt-use-yomikun nil)
           (dir (misete-gt-video-directory "v1")))
       (make-directory dir t)
       (copy-file (misete-gt-test-fixture "subtitles.srt") (expand-file-name "v1.ja.srt" dir))
       (when ,transcribed
         (make-directory (expand-file-name "cohere" dir) t)
         (copy-file (misete-gt-test-fixture "plain-40s.json") (misete-gt-transcript-file "v1")))
       (misete-gt-write-source "v1" '((id . "v1") (video . "v1.mp4")
                                      (subtitles . (((file . "v1.ja.srt") (language . "ja"))))))
       (let ((buffer (misete-gt-open "v1")))
         (unwind-protect (with-current-buffer buffer ,@body)
           (kill-buffer buffer))))))

(ert-deftest misete-gt-test-subtitles-reader ()
  "A video with only subtitles opens from them, followed by cue, no word play."
  (misete-gt-test-with-subtitled nil
    (should misete-gt-reader--cue-timed)
    (should (equal (car (split-string (buffer-string) "\n")) "♪～"))
    (should (equal (length misete-gt-reader--sentence-times) 3))
    (should (equal misete-gt-reader--word-times []))
    (misete-gt-reader--follow 7.0)
    (should (equal (buffer-substring-no-properties (overlay-start misete-gt-reader--current)
                                                   (overlay-end misete-gt-reader--current))
                   "今日は いい天気ですね"))
    (should-error (misete-gt-play-word) :type 'user-error)))

(ert-deftest misete-gt-test-subtitles-prefer-transcript ()
  "A transcribed video is read from its transcript unless subtitles are preferred."
  (misete-gt-test-with-subtitled t
    (should-not misete-gt-reader--cue-timed)
    (should (equal (car (split-string (buffer-string) "\n")) "はい、皆さんこんにちは。")))
  (let ((misete-gt-prefer-subtitles t))
    (misete-gt-test-with-subtitled t
      (should misete-gt-reader--cue-timed))))

;;;; Subtitles the user provides

(defun misete-gt-test--subtitle-file (coding &optional text name)
  "Return a temporary subtitle file holding TEXT, written in CODING.
TEXT defaults to the SRT fixture's contents; NAME's extension (\".srt\")
is the file's."
  (let ((file (make-temp-file "misete-gt-subs-" nil (or name ".srt")))
        (coding-system-for-write coding))
    (with-temp-file file
      (insert (or text (with-temp-buffer
                         (insert-file-contents (misete-gt-test-fixture "subtitles.srt"))
                         (buffer-string)))))
    file))

(defmacro misete-gt-test-with-entry (&rest body)
  "Run BODY with a library holding the video v1, with captured subtitles."
  (declare (indent 0) (debug t))
  `(misete-gt-test-with-library
     (let ((dir (misete-gt-video-directory "v1")))
       (make-directory dir t)
       (copy-file (misete-gt-test-fixture "subtitles.vtt") (expand-file-name "v1.ja.vtt" dir))
       (misete-gt-write-source "v1" '((id . "v1") (title . "テスト")
                                      (subtitles . (((file . "v1.ja.vtt") (language . "ja")
                                                     (origin . "uploader"))))))
       ,@body)))

(ert-deftest misete-gt-test-add-subtitles ()
  "A user's subtitle file is copied, listed first, and used before the others."
  (misete-gt-test-with-entry
    (let* ((file (misete-gt-test--subtitle-file 'utf-8))
           (before (with-temp-buffer (insert-file-contents file) (buffer-string)))
           (entry (misete-gt-add-subtitles "v1" file "ja")))
      (should (equal (alist-get 'file entry) "v1.user.ja.srt"))
      (should (equal (alist-get 'origin entry) "user"))
      (should (equal (alist-get 'cues entry) 3))
      (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string)) before))
      (let ((subtitles (alist-get 'subtitles (misete-gt-read-source "v1"))))
        (should (equal (mapcar (lambda (s) (alist-get 'file s)) subtitles)
                       '("v1.user.ja.srt" "v1.ja.vtt"))))
      (should (string-suffix-p "v1.user.ja.srt" (misete-gt-video-subtitle-file "v1")))
      (delete-file file))))

(ert-deftest misete-gt-test-add-subtitles-encodings ()
  "Shift_JIS, EUC-JP and UTF-16 files are copied as UTF-8; the encoding is recorded."
  (dolist (coding '(japanese-shift-jis euc-jp utf-16le-with-signature utf-8-with-signature))
    (misete-gt-test-with-entry
      (let* ((file (misete-gt-test--subtitle-file coding))
             (entry (misete-gt-add-subtitles "v1" file "ja"))
             (copy (misete-gt-video-subtitle-file "v1")))
        (should (equal (alist-get 'cues entry) 3))
        ;; Not the first cue: Shift_JIS cannot write its ～.
        (should (equal (cdr (mapcar (lambda (c) (plist-get c :text)) (misete-gt-subtitles-read copy)))
                       '("山田さん　おはよう" "今日は\nいい天気ですね")))
        (should (eq (coding-system-base (intern (alist-get 'encoding entry)))
                    ;; Read with the byte order mark removed.
                    (coding-system-base (alist-get coding '((utf-16le-with-signature . utf-16)
                                                            (utf-8-with-signature . utf-8))
                                                   coding))))
        (delete-file file)))))

(ert-deftest misete-gt-test-add-subtitles-ttml-language ()
  "A TTML file's language is read from it; jp is taken as ja."
  (misete-gt-test-with-entry
    (let* ((text (string-replace "xml:lang=\"ja\"" "xml:lang=\"jp\""
                                 (with-temp-buffer
                                   (insert-file-contents (misete-gt-test-fixture "subtitles.ttml"))
                                   (buffer-string))))
           (file (misete-gt-test--subtitle-file 'utf-8 text ".ttml2")))
      (should (equal (misete-gt-subtitles--file-language
                      (car (misete-gt-subtitles--read-any file)))
                     "ja"))
      (should (equal (alist-get 'file (misete-gt-add-subtitles "v1" file "ja")) "v1.user.ja.ttml"))
      (delete-file file))))

(ert-deftest misete-gt-test-add-subtitles-refused ()
  "A file that is not subtitles, or a video not in the library, is refused."
  (misete-gt-test-with-entry
    (let ((file (misete-gt-test--subtitle-file 'utf-8 "これは字幕ではない。\n" ".txt")))
      (should-error (misete-gt-add-subtitles "v1" file "ja") :type 'user-error)
      (should-error (misete-gt-add-subtitles "not-there" (misete-gt-test-fixture "subtitles.srt") "ja")
                    :type 'user-error)
      (should (= (length (alist-get 'subtitles (misete-gt-read-source "v1"))) 1))
      (delete-file file))))

(ert-deftest misete-gt-test-add-subtitles-replace ()
  "Adding subtitles again asks before replacing them."
  (misete-gt-test-with-entry
    (misete-gt-add-subtitles "v1" (misete-gt-test-fixture "subtitles.srt") "ja")
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) nil)))
      (should-error (misete-gt-add-subtitles "v1" (misete-gt-test-fixture "subtitles.srt") "ja")
                    :type 'user-error))
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
      (misete-gt-add-subtitles "v1" (misete-gt-test-fixture "subtitles.srt") "ja"))
    (should (= (length (alist-get 'subtitles (misete-gt-read-source "v1"))) 2))))

(provide 'misete-gt-subtitles-test)

;;; misete-gt-subtitles-test.el ends here
