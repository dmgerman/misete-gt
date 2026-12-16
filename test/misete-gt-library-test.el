;;; misete-gt-library-test.el --- Tests for misete-gt-library  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Ids, directories, the source record and the subtitle rules.  No
;; external program is run.

;;; Code:

(require 'misete-gt-test-helpers)

;;;; YouTube ids

(ert-deftest misete-gt-test-youtube-id-forms ()
  "Every usual form of a YouTube video URL gives its id."
  (dolist (url '("https://www.youtube.com/watch?v=bbV9AnA6muA"
                 "https://youtube.com/watch?v=bbV9AnA6muA&t=42s"
                 "https://www.youtube.com/watch?feature=share&v=bbV9AnA6muA"
                 "http://m.youtube.com/watch?v=bbV9AnA6muA"
                 "https://youtu.be/bbV9AnA6muA?si=xyz"
                 "https://www.youtube.com/shorts/bbV9AnA6muA"
                 "https://www.youtube.com/embed/bbV9AnA6muA"
                 "https://www.youtube.com/live/bbV9AnA6muA"
                 "youtube.com/watch?v=bbV9AnA6muA"
                 "  https://www.youtube.com/watch?v=bbV9AnA6muA  "))
    (should (equal (misete-gt-youtube-id url) "bbV9AnA6muA"))))

(ert-deftest misete-gt-test-youtube-id-not-a-video ()
  "URLs that are not a YouTube video give nil."
  (dolist (url '("https://www.youtube.com/@CBCNews/videos"
                 "https://www.youtube.com/watch?xv=bbV9AnA6muA"
                 "https://www.youtube.com/watch?v=short"
                 "https://vimeo.com/123456789"
                 "not a url"))
    (should-not (misete-gt-youtube-id url))))

;;;; Local ids

(ert-deftest misete-gt-test-slug ()
  "A name keeps letters, digits, _ and -; other runs become one -."
  (should (equal (misete-gt-slug "tabemono-podcast") "tabemono-podcast"))
  (should (equal (misete-gt-slug "  My Video (2026)!  ") "My-Video-2026"))
  (should (equal (misete-gt-slug "食べ物 の 話") "食べ物-の-話"))
  (should (equal (misete-gt-slug "a/b\\c..d") "a-b-c-d"))
  (should-error (misete-gt-slug "  !!  ")))

(ert-deftest misete-gt-test-local-id ()
  "The id is the slug, a hyphen and the first digits of the hash."
  (should (equal (misete-gt-local-id "Tabemono podcast" "3F9A2C77aa")
                 "Tabemono-podcast-3f9a2c"))
  (let ((misete-gt-hash-length 8))
    (should (equal (misete-gt-local-id "x" "0123456789") "x-01234567"))))

;;;; Library

(ert-deftest misete-gt-test-source-record-round-trip ()
  "A source record written is read back the same, lists as lists."
  (misete-gt-test-with-library
   (make-directory (misete-gt-video-directory "abc") t)
   (should-not (misete-gt-in-library-p "abc"))
   (misete-gt-write-source "abc" '((id . "abc") (title . "日本語") (duration . 12.5)
                                   (language . nil)
                                   (subtitles . (((file . "abc.ja.vtt") (language . "ja"))))))
   (should (misete-gt-in-library-p "abc"))
   (let ((record (misete-gt-read-source "abc")))
     (should (equal (alist-get 'title record) "日本語"))
     (should (equal (alist-get 'duration record) 12.5))
     (should (null (alist-get 'language record)))
     (should (equal (alist-get 'file (car (alist-get 'subtitles record))) "abc.ja.vtt")))))

(ert-deftest misete-gt-test-source-record-empty-array ()
  "A vector is written as a JSON array, an empty one as [], nil as null."
  (misete-gt-test-with-library
   (make-directory (misete-gt-video-directory "abc") t)
   (let ((file (misete-gt-write-source "abc" '((subtitles . []) (title . nil)
                                               (streams . [1 2])))))
     (should (equal (json-parse-string
                     (with-temp-buffer (insert-file-contents file) (buffer-string))
                     :object-type 'alist :array-type 'array :null-object 'null)
                    '((subtitles . []) (title . null) (streams . [1 2])))))))

(ert-deftest misete-gt-test-find-by-hash ()
  "A local video is found by its hash, whatever its name."
  (misete-gt-test-with-library
   (let ((id (misete-gt-local-id "first name" "3f9a2c00")))
     (make-directory (misete-gt-video-directory id) t)
     ;; Not found until its source record is written.
     (should-not (misete-gt-find-by-hash "3f9a2cff"))
     (misete-gt-write-source id `((id . ,id)))
     (should (equal (misete-gt-find-by-hash "3F9A2Cff") id))
     (should-not (misete-gt-find-by-hash "000000")))))

(ert-deftest misete-gt-test-find-by-hash-no-library ()
  "Without a library directory nothing is found."
  (let ((misete-gt-media-directory "/nonexistent/misete-gt"))
    (should-not (misete-gt-find-by-hash "3f9a2c"))))

;;;; Subtitles

(ert-deftest misete-gt-test-subtitle-language ()
  "The language is the part between the id and the extension."
  (should (equal (misete-gt-subtitle-language "bbV9AnA6muA.ja.vtt" "bbV9AnA6muA") "ja"))
  (should (equal (misete-gt-subtitle-language "/x/v-1.ja-JP.srt" "v-1") "ja-JP"))
  (should-not (misete-gt-subtitle-language "v-1.srt" "v-1")))

(ert-deftest misete-gt-test-sidecar-subtitles ()
  "Subtitle files named after the video are found and renamed after the id."
  (let ((dir (make-temp-file "misete-gt-sidecar-" t)))
    (unwind-protect
        (let ((video (expand-file-name "My Show 01.mkv" dir)))
          (dolist (name '("My Show 01.mkv" "My Show 01.srt" "My Show 01.ja.vtt"
                          "My Show 01.en.ass" "My Show 01.txt" "My Show 02.srt"
                          "Other.srt"))
            (misete-gt-test-write (expand-file-name name dir) ""))
          (should (equal (sort (mapcar #'file-name-nondirectory
                                       (misete-gt-sidecar-subtitles video))
                               #'string<)
                         '("My Show 01.en.ass" "My Show 01.ja.vtt" "My Show 01.srt")))
          (should (equal (misete-gt-sidecar-target
                          (expand-file-name "My Show 01.ja.vtt" dir) video "show-3f9a2c")
                         "show-3f9a2c.ja.vtt"))
          (should (equal (misete-gt-sidecar-target
                          (expand-file-name "My Show 01.srt" dir) video "show-3f9a2c")
                         "show-3f9a2c.srt")))
      (delete-directory dir t))))

(ert-deftest misete-gt-test-subtitle-streams ()
  "Japanese and untagged streams are kept; text and image are told apart."
  (let* ((ffprobe (with-temp-buffer
                    (insert-file-contents (misete-gt-test-fixture "ffprobe-subtitles.json"))
                    (json-parse-buffer :object-type 'alist :array-type 'list)))
         (streams (misete-gt-subtitle-streams ffprobe)))
    (should (equal (mapcar (lambda (s) (alist-get 'index s)) streams) '(2 4 5)))
    (should (equal (mapcar (lambda (s) (alist-get 'kind s)) streams) '(text text image)))
    (should (equal (mapcar (lambda (s) (alist-get 'language s)) streams) '("jpn" nil "jpn")))
    (should (equal (misete-gt-extracted-subtitle-name "v-1" (nth 0 streams)) "v-1.track2.jpn.srt"))
    (should (equal (misete-gt-extracted-subtitle-name "v-1" (nth 1 streams)) "v-1.track4.und.srt"))))

(ert-deftest misete-gt-test-wanted-language ()
  "Languages in `misete-gt-subtitle-languages' and untagged ones are kept."
  (should (misete-gt-wanted-language-p "ja"))
  (should (misete-gt-wanted-language-p "jpn"))
  (should (misete-gt-wanted-language-p nil))
  (should (misete-gt-wanted-language-p "und"))
  (should-not (misete-gt-wanted-language-p "eng"))
  (let ((misete-gt-subtitle-languages '("en")))
    (should (misete-gt-wanted-language-p "en"))
    (should-not (misete-gt-wanted-language-p "ja"))))

(provide 'misete-gt-library-test)

;;; misete-gt-library-test.el ends here
