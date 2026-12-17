;;; misete-gt-transcribe-test.el --- Tests for misete-gt-transcribe  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Transcription runs fixtures/fake-crispasr in place of CrispASR.  The
;; audio is extracted by the real ffmpeg from a 1-second video, so
;; these tests skip when ffmpeg is missing.

;;; Code:

(require 'misete-gt-test-helpers)

(defmacro misete-gt-test-with-video (id &rest body)
  "Run BODY with a temporary library holding a 1-second video named ID.
The fake CrispASR is the transcriber and a dummy file is its model."
  (declare (indent 1) (debug t))
  `(misete-gt-test-with-library
    (let* ((dir (misete-gt-video-directory ,id))
           (model (make-temp-file "misete-gt-model-" nil ".gguf"))
           (misete-gt-crispasr-program (misete-gt-test-fixture "fake-crispasr"))
           (misete-gt-crispasr-model model))
      (unwind-protect
          (progn
            (make-directory dir t)
            (misete-gt-test-make-video (expand-file-name (concat ,id ".mp4") dir))
            (misete-gt-write-source ,id `((id . ,,id) (video . ,(concat ,id ".mp4"))))
            ,@body)
        (delete-file model)))))

(ert-deftest misete-gt-test-crispasr-arguments ()
  "CrispASR is asked for Cohere's full JSON, verbatim, from the 16 kHz audio."
  (let* ((misete-gt-crispasr-model "/m/cohere.gguf")
         (args (misete-gt-crispasr-arguments "audio-16k.wav" "/v/cohere/plain.partial")))
    (should (equal (cadr (member "--backend" args)) "cohere_v2"))
    (should (equal (cadr (member "-m" args)) "/m/cohere.gguf"))
    (should (equal (cadr (member "--transcript-mode" args)) "verbatim"))
    (should (equal (cadr (member "-f" args)) "audio-16k.wav"))
    (should (member "-ojf" args))
    (should (equal (cadr (member "-of" args)) "/v/cohere/plain.partial"))))

(ert-deftest misete-gt-test-crispasr-environment ()
  "Cohere transcribes at most 15 seconds at once by default."
  (should (equal (misete-gt-crispasr-environment) '("CRISPASR_COHERE_V2_CHUNK_SECONDS=15")))
  (let ((misete-gt-crispasr-chunk-seconds 25))
    (should (equal (misete-gt-crispasr-environment) '("CRISPASR_COHERE_V2_CHUNK_SECONDS=25")))))

(ert-deftest misete-gt-test-library-ids ()
  "The library lists the directories with a source record, sorted."
  (misete-gt-test-with-library
   (dolist (id '("b" "a" "partial"))
     (make-directory (misete-gt-video-directory id) t))
   (misete-gt-write-source "b" '((id . "b")))
   (misete-gt-write-source "a" '((id . "a")))
   (should (equal (misete-gt-library-ids) '("a" "b")))))

(ert-deftest misete-gt-test-transcribe ()
  "The audio is extracted and transcribed with 15 s chunks; the run is recorded."
  (misete-gt-test-skip-unless-programs "ffmpeg")
  (misete-gt-test-with-video "v1"
                             (should-not (misete-gt-transcribed-p "v1"))
                             (let ((result (misete-gt-test-run (misete-gt-transcribe "v1" nil))))
                               (should (eq (car result) 'done))
                               (should (equal (cdr result) (misete-gt-transcript-file "v1")))
                               (should (misete-gt-transcribed-p "v1"))
                               (should (file-exists-p (expand-file-name "audio-16k.wav" dir)))
                               (let ((json (misete-gt-read-json-file (misete-gt-transcript-file "v1"))))
                                 (should (equal (alist-get 'chunk_seconds (alist-get 'crispasr json)) "15"))
                                 (should (equal (alist-get 'text (car (alist-get 'transcription json))) "はい。")))
                               (let ((run (misete-gt-read-json-file (expand-file-name "cohere/run.json" dir))))
                                 (should (equal (alist-get 'environment run) '("CRISPASR_COHERE_V2_CHUNK_SECONDS=15")))
                                 (should (member "-ojf" (alist-get 'command run))))
                               (should (string-match-p "transcribed"
                                                       (with-temp-buffer
                                                         (insert-file-contents (expand-file-name "cohere/crispasr.log" dir))
                                                         (buffer-string))))
                               (should-not (directory-files (expand-file-name "cohere" dir) nil "partial")))))

(ert-deftest misete-gt-test-transcribe-skips-transcribed ()
  "A video already transcribed is not transcribed again."
  (misete-gt-test-skip-unless-programs "ffmpeg")
  (misete-gt-test-with-video "v1"
                             (misete-gt-test-run (misete-gt-transcribe "v1" nil))
                             (let* ((args-file (make-temp-file "misete-gt-args-"))
                                    (process-environment (cons (concat "FAKE_CRISPASR_ARGS=" args-file)
                                                               process-environment)))
                               (delete-file args-file)
                               (should (eq (car (misete-gt-test-run (misete-gt-transcribe "v1" nil))) 'done))
                               (should-not (file-exists-p args-file)))))

(ert-deftest misete-gt-test-transcribe-again-keeps-previous ()
  "Transcribing again keeps the previous transcript as plain.previous.json."
  (misete-gt-test-skip-unless-programs "ffmpeg")
  (misete-gt-test-with-video "v1"
                             (misete-gt-test-run (misete-gt-transcribe "v1" nil))
                             (let ((misete-gt-crispasr-chunk-seconds 20))
                               (should (eq (car (misete-gt-test-run (misete-gt-transcribe "v1" t))) 'done)))
                             (let ((cohere (expand-file-name "cohere" dir)))
                               (should (equal (alist-get 'chunk_seconds
                                                         (alist-get 'crispasr (misete-gt-read-json-file
                                                                               (expand-file-name "plain.previous.json" cohere))))
                                              "15"))
                               (should (equal (alist-get 'chunk_seconds
                                                         (alist-get 'crispasr (misete-gt-read-json-file
                                                                               (misete-gt-transcript-file "v1"))))
                                              "20")))))

(ert-deftest misete-gt-test-transcribe-failure ()
  "A failing CrispASR leaves no transcript and reports its last line."
  (misete-gt-test-skip-unless-programs "ffmpeg")
  (misete-gt-test-with-video "v1"
                             (let* ((process-environment (cons "FAKE_CRISPASR_FAIL=1" process-environment))
                                    (result (misete-gt-test-run (misete-gt-transcribe "v1" nil))))
                               (should (eq (car result) 'error))
                               (should (string-match-p "cannot read audio" (cdr result)))
                               (should-not (misete-gt-transcribed-p "v1"))
                               (should-not (directory-files (expand-file-name "cohere" dir) nil "partial")))))

(ert-deftest misete-gt-test-transcribe-requirements ()
  "Missing model, model file or program, or an unknown id, stop before starting.
No video is made: every check comes before the video is read, so the
test needs no ffmpeg."
  (misete-gt-test-with-library
    (let ((model (make-temp-file "misete-gt-model-" nil ".gguf")))
      (unwind-protect
          (let ((misete-gt-crispasr-program (misete-gt-test-fixture "fake-crispasr"))
                (misete-gt-crispasr-model model))
            (make-directory (misete-gt-video-directory "v1") t)
            (misete-gt-write-source "v1" '((id . "v1") (video . "v1.mp4")))
            (let ((misete-gt-crispasr-model nil))
              (should-error (misete-gt-transcribe "v1") :type 'user-error))
            (let ((misete-gt-crispasr-model "/nonexistent/model.gguf"))
              (should-error (misete-gt-transcribe "v1") :type 'user-error))
            (let ((misete-gt-crispasr-program "misete-gt-no-such-crispasr"))
              (should-error (misete-gt-transcribe "v1") :type 'user-error))
            (should-error (misete-gt-transcribe "not-there") :type 'user-error))
        (delete-file model)))))

(provide 'misete-gt-transcribe-test)

;;; misete-gt-transcribe-test.el ends here
