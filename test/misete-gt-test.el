;;; misete-gt-test.el --- Tests for the misete-gt commands  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Adding videos to the library.  The YouTube tests run
;; fixtures/fake-yt-dlp in place of yt-dlp, so they need no network.
;; The local-file tests make a small video with ffmpeg and skip when
;; ffmpeg, ffprobe or shasum is missing.

;;; Code:

(require 'misete-gt-test-helpers)

(defmacro misete-gt-test-with-fake-yt-dlp (&rest body)
  "Run BODY with fixtures/fake-yt-dlp as yt-dlp, in a temporary library."
  (declare (indent 0) (debug t))
  `(misete-gt-test-with-library
    (let ((misete-gt-yt-dlp-program (misete-gt-test-fixture "fake-yt-dlp"))
          (misete-gt-ffmpeg-program "sh"))
      ,@body)))

;;;; YouTube

(ert-deftest misete-gt-test-yt-dlp-arguments ()
  "yt-dlp is asked for the uploader's subtitles only, never automatic ones."
  (let ((args (misete-gt-yt-dlp-arguments "bbV9AnA6muA" "https://youtu.be/bbV9AnA6muA")))
    (should (member "--write-subs" args))
    (should (member "--write-info-json" args))
    (should-not (seq-find (lambda (a) (string-match-p "auto" a)) args))
    (should (equal (cadr (member "--sub-langs" args)) "ja(-.*)?,jpn(-.*)?"))
    (should (equal (cadr (member "-o" args)) "bbV9AnA6muA.%(ext)s"))
    (should (equal (last args 2) '("--" "https://youtu.be/bbV9AnA6muA")))))

(ert-deftest misete-gt-test-add-youtube ()
  "A YouTube video is downloaded into its directory with a source record."
  (misete-gt-test-with-fake-yt-dlp
   (let* ((url "https://www.youtube.com/watch?v=bbV9AnA6muA")
          (result (misete-gt-test-run (misete-gt-add-youtube url)))
          (record (cdr result))
          (dir (misete-gt-video-directory "bbV9AnA6muA")))
     (should (eq (car result) 'done))
     (should (equal (alist-get 'id record) "bbV9AnA6muA"))
     (should (equal (alist-get 'kind record) "youtube"))
     (should (equal (alist-get 'url record) url))
     (should (equal (alist-get 'title record) "偽のタイトル"))
     (should (equal (alist-get 'duration record) 12))
     (should (equal (alist-get 'video record) "bbV9AnA6muA.mp4"))
     (should (equal (alist-get 'subtitles record)
                    '(((file . "bbV9AnA6muA.ja.vtt") (language . "ja") (origin . "uploader")))))
     (should (file-exists-p (expand-file-name "bbV9AnA6muA.info.json" dir)))
     (should (misete-gt-in-library-p "bbV9AnA6muA")))))

(ert-deftest misete-gt-test-add-youtube-already-in-library ()
  "A video already in the library is not downloaded again."
  (misete-gt-test-with-fake-yt-dlp
   (let ((url "https://youtu.be/bbV9AnA6muA"))
     (misete-gt-test-run (misete-gt-add-youtube url))
     (let* ((args-file (make-temp-file "misete-gt-args-"))
            (process-environment (cons (concat "FAKE_YT_DLP_ARGS=" args-file)
                                       process-environment)))
       (delete-file args-file)
       (should (eq (car (misete-gt-test-run (misete-gt-add-youtube url))) 'done))
       ;; The fake yt-dlp writes its arguments when it runs: it did not.
       (should-not (file-exists-p args-file))))))

(ert-deftest misete-gt-test-add-youtube-other-site ()
  "A URL that is not YouTube gets its id from yt-dlp: site and id."
  (misete-gt-test-with-fake-yt-dlp
   (let ((result (misete-gt-test-run (misete-gt-add-youtube "https://example.com/v/1"))))
     (should (eq (car result) 'done))
     (should (equal (alist-get 'id (cdr result)) "fakesite-abc123")))))

(ert-deftest misete-gt-test-add-youtube-403 ()
  "A 403 from yt-dlp is reported with the advice to upgrade it."
  (misete-gt-test-with-fake-yt-dlp
   (let* ((process-environment (cons "FAKE_YT_DLP_FAIL=1" process-environment))
          (result (misete-gt-test-run (misete-gt-add-youtube "https://youtu.be/bbV9AnA6muA"))))
     (should (eq (car result) 'error))
     (should (string-match-p "HTTP Error 403" (cdr result)))
     (should (string-match-p "upgrade" (cdr result)))
     (should-not (misete-gt-in-library-p "bbV9AnA6muA")))))

(ert-deftest misete-gt-test-add-youtube-missing-program ()
  "A missing yt-dlp is reported before anything starts."
  (misete-gt-test-with-library
   (let ((misete-gt-yt-dlp-program "misete-gt-no-such-yt-dlp"))
     (should-error (misete-gt-add-youtube "https://youtu.be/bbV9AnA6muA")
                   :type 'user-error))))

;;;; Local files

(ert-deftest misete-gt-test-add-file ()
  "A local video is copied with its metadata, sidecar and embedded subtitles."
  (misete-gt-test-skip-unless-programs "ffmpeg" "ffprobe" "shasum")
  (let ((src (make-temp-file "misete-gt-src-" t)))
    (unwind-protect
        (misete-gt-test-with-library
         (let* ((srt (misete-gt-test-write (expand-file-name "s.srt" src)
                                           "1\n00:00:00,000 --> 00:00:00,900\nこんにちは\n"))
                (video (misete-gt-test-make-video (expand-file-name "My Clip.mkv" src)
                                                  (cons srt "jpn") (cons srt "eng")
                                                  (cons srt nil))))
           (misete-gt-test-write (expand-file-name "My Clip.ja.srt" src) "1\n")
           (let* ((result (misete-gt-test-run (misete-gt-add-file video "my clip" "クリップ")))
                  (record (cdr result))
                  (id (alist-get 'id record))
                  (dir (and id (misete-gt-video-directory id))))
             (should (eq (car result) 'done))
             (should (string-match-p "\\`my-clip-[0-9a-f]\\{6\\}\\'" id))
             (should (equal (alist-get 'kind record) "local"))
             (should (equal (alist-get 'path record) video))
             (should (equal (alist-get 'title record) "クリップ"))
             (should (< 0.5 (alist-get 'duration record) 1.5))
             (should (equal (alist-get 'video record) (concat id ".mkv")))
             (should (file-exists-p (expand-file-name (concat id ".mkv") dir)))
             (should (file-exists-p (expand-file-name "ffprobe.json" dir)))
             ;; The sidecar file, then the Japanese and the untagged streams;
             ;; the English stream is left out.
             (should (equal (mapcar (lambda (s) (alist-get 'origin s))
                                    (alist-get 'subtitles record))
                            '("sidecar" "embedded" "embedded")))
             (dolist (s (alist-get 'subtitles record))
               (should (file-exists-p (expand-file-name (alist-get 'file s) dir))))
             (should (string-match-p "こんにちは"
                                     (with-temp-buffer
                                       (insert-file-contents
                                        (expand-file-name (concat id ".track2.jpn.srt") dir))
                                       (buffer-string))))
             (should (null (alist-get 'image_subtitles record))))))
      (delete-directory src t))))

(ert-deftest misete-gt-test-add-file-twice ()
  "The same file added again under another name is found in the library."
  (misete-gt-test-skip-unless-programs "ffmpeg" "ffprobe" "shasum")
  (let ((src (make-temp-file "misete-gt-src-" t)))
    (unwind-protect
        (misete-gt-test-with-library
         (let* ((video (misete-gt-test-make-video (expand-file-name "clip.mp4" src)))
                (first (cdr (misete-gt-test-run (misete-gt-add-file video "first" nil))))
                (second (misete-gt-test-run (misete-gt-add-file video "second" nil))))
           (should (eq (car second) 'done))
           (should (equal (alist-get 'id (cdr second)) (alist-get 'id first)))
           (should (equal (directory-files misete-gt-media-directory nil "\\`[^.]")
                          (list (alist-get 'id first))))
           (should (null (alist-get 'subtitles first)))))
      (delete-directory src t))))

(ert-deftest misete-gt-test-add-file-bad-name ()
  "A name with no usable characters is refused before anything starts."
  (misete-gt-test-skip-unless-programs "ffprobe" "ffmpeg" "shasum")
  (let ((file (make-temp-file "misete-gt-video-")))
    (unwind-protect
        (should-error (misete-gt-add-file file "!!!" nil))
      (delete-file file))))

(provide 'misete-gt-test)

;;; misete-gt-test.el ends here
