;;; misete-gt-transcribe.el --- Transcribe videos in the library  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel M. German

;; Author: Daniel M. German <dmg@uvic.ca>
;; URL: https://github.com/dmgerman/misete-gt
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A video in the library is transcribed by CrispASR with the Cohere
;; Transcribe 2 model, which gives a start and an end time for every
;; character of the text.  The audio is first extracted with ffmpeg as
;; 16 kHz mono WAV, the input the model expects.
;;
;; CrispASR is run with chunks of at most 15 seconds
;; (CRISPASR_COHERE_V2_CHUNK_SECONDS): with its default of 35 seconds
;; Cohere stopped punctuating for minutes at a time on a fast speaker,
;; and 15 seconds fixed that at the same speed and accuracy.  The
;; transcript is verbatim: fillers are kept, so the text matches what
;; is heard.
;;
;; The transcript is VIDEO-DIR/cohere/plain.json, CrispASR's full
;; JSON output.  CrispASR writes to a temporary name that is renamed
;; only when it succeeds, so a video is transcribed if and only if
;; plain.json exists.

;;; Code:

(require 'misete-gt-library)
(require 'misete-gt-process)

(defcustom misete-gt-crispasr-program "crispasr"
  "The CrispASR program."
  :type 'string
  :group 'misete-gt)

(defcustom misete-gt-crispasr-model nil
  "The Cohere Transcribe 2 model file (GGUF) CrispASR loads.
For example ~/.local/share/crispasr/models/cohere-transcribe-2-nano-q8_0.gguf."
  :type '(choice (const :tag "Not set" nil) file)
  :group 'misete-gt)

(defcustom misete-gt-crispasr-chunk-seconds 15
  "Longest piece of audio, in seconds, Cohere transcribes at once.
Longer pieces lose punctuation on fast speech."
  :type 'natnum
  :group 'misete-gt)

(defcustom misete-gt-transcript-mode "verbatim"
  "Cohere's transcript mode: \"verbatim\" keeps fillers, \"clean\" removes them."
  :type '(choice (const "verbatim") (const "clean"))
  :group 'misete-gt)

(defconst misete-gt-audio-file "audio-16k.wav"
  "Name of the extracted audio in a video's directory.")

(defconst misete-gt-transcript-directory "cohere"
  "Subdirectory of a video's directory holding its transcript.")

(defun misete-gt-transcript-file (id)
  "Return the transcript file of the video ID."
  (expand-file-name "plain.json" (expand-file-name misete-gt-transcript-directory
                                                   (misete-gt-video-directory id))))

(defun misete-gt-transcribed-p (id)
  "Return non-nil if the video ID has a transcript."
  (file-exists-p (misete-gt-transcript-file id)))

(defun misete-gt-crispasr-arguments (audio output-base)
  "Return the CrispASR arguments that transcribe AUDIO into OUTPUT-BASE.json."
  (list "--backend" "cohere_v2"
        "-m" (expand-file-name misete-gt-crispasr-model)
        "--transcript-mode" misete-gt-transcript-mode
        "-f" audio
        "-ojf"
        "-of" output-base))

(defun misete-gt-crispasr-environment ()
  "Return the environment variables CrispASR is run with, as strings."
  (list (format "CRISPASR_COHERE_V2_CHUNK_SECONDS=%d" misete-gt-crispasr-chunk-seconds)))

(defun misete-gt-read-library-id (prompt)
  "Read the id of a video in the library with PROMPT, completing on titles."
  (let* ((choices (mapcar (lambda (id)
                            (cons (format "%s  %s%s" id
                                          (or (alist-get 'title (misete-gt-read-source id)) "")
                                          (if (misete-gt-transcribed-p id) "  [transcribed]" ""))
                                  id))
                          (misete-gt-library-ids)))
         (choice (completing-read prompt choices nil t)))
    (cdr (assoc choice choices))))

;;;###autoload
(defun misete-gt-transcribe (id &optional again on-done on-error)
  "Transcribe the video ID of the library, in the background.
A video already transcribed is skipped, unless AGAIN is non-nil
\(interactively, a prefix argument); its previous transcript is then
kept as plain.previous.json.  ON-DONE, if non-nil, is called with the
transcript file when it is written; ON-ERROR, if non-nil, with the
message if something fails."
  (interactive (list (misete-gt-read-library-id "Transcribe: ") current-prefix-arg))
  (unless (misete-gt-in-library-p id)
    (user-error "Not in the library: %s" id))
  (unless (alist-get 'video (misete-gt-read-source id))
    (user-error "%s has no video file: it plays in the browser" id))
  (unless misete-gt-crispasr-model
    (user-error "Set `misete-gt-crispasr-model' to the Cohere Transcribe 2 model file"))
  (unless (file-exists-p (expand-file-name misete-gt-crispasr-model))
    (user-error "No such model file: %s" misete-gt-crispasr-model))
  (misete-gt-process-check (list misete-gt-crispasr-program misete-gt-ffmpeg-program))
  (if (and (misete-gt-transcribed-p id) (not again))
      (progn (message "misete-gt: %s is already transcribed" id)
             (when on-done (funcall on-done (misete-gt-transcript-file id))))
    (misete-gt--transcribe-audio (list :id id :on-done on-done :on-error on-error))))

(defun misete-gt--transcribe-audio (job)
  "Extract the audio of the video of JOB, unless it is already extracted.
JOB is a plist with :id, :on-done and :on-error."
  (let* ((id (plist-get job :id))
         (dir (misete-gt-video-directory id))
         (video (alist-get 'video (misete-gt-read-source id))))
    (if (file-exists-p (expand-file-name misete-gt-audio-file dir))
        (misete-gt--transcribe-run job)
      (message "misete-gt: extracting the audio of %s..." id)
      (misete-gt-process-run
       "ffmpeg" (list misete-gt-ffmpeg-program "-nostdin" "-v" "error" "-y"
                      "-i" video "-vn" "-ac" "1" "-ar" "16000" misete-gt-audio-file)
       (lambda (status _out err)
         (if (zerop status)
             (misete-gt--transcribe-run job)
           (ignore-errors (delete-file (expand-file-name misete-gt-audio-file dir)))
           (misete-gt-process-fail (plist-get job :on-error) "ffmpeg cannot extract the audio of %s: %s"
                                   id (misete-gt-process-tail err 1))))
       dir))))

(defun misete-gt--transcribe-run (job)
  "Run CrispASR on the audio of the video of JOB."
  (let* ((id (plist-get job :id))
         (dir (misete-gt-video-directory id))
         (out-dir (expand-file-name misete-gt-transcript-directory dir))
         (base (expand-file-name "plain.partial" out-dir))
         (command (cons misete-gt-crispasr-program
                        (misete-gt-crispasr-arguments misete-gt-audio-file base)))
         (environment (misete-gt-crispasr-environment))
         (started (float-time)))
    (make-directory out-dir t)
    (message "misete-gt: transcribing %s..." id)
    (let ((process-environment (append environment process-environment)))
      (misete-gt-process-run
       "crispasr" command
       (lambda (status _out err)
         (with-temp-file (expand-file-name "crispasr.log" out-dir)
           (setq buffer-file-coding-system 'utf-8-unix)
           (insert err))
         (if (and (zerop status) (file-exists-p (concat base ".json")))
             (misete-gt--transcribe-finish
              (append (list :partial (concat base ".json") :command command
                            :environment environment
                            :seconds (- (float-time) started))
                      job))
           (ignore-errors (delete-file (concat base ".json")))
           (misete-gt-process-fail (plist-get job :on-error) "CrispASR cannot transcribe %s: %s"
                                   id (misete-gt-process-tail err 1))))
       dir))))

(defun misete-gt--transcribe-finish (job)
  "Put the transcript of JOB in place and record how it was made."
  (let* ((id (plist-get job :id))
         (file (misete-gt-transcript-file id))
         (out-dir (file-name-directory file)))
    (when (file-exists-p file)
      (rename-file file (expand-file-name "plain.previous.json" out-dir) t))
    (rename-file (plist-get job :partial) file)
    (misete-gt-write-json (expand-file-name "run.json" out-dir)
                          `((date . ,(format-time-string "%FT%T%z"))
                            (command . ,(plist-get job :command))
                            (environment . ,(plist-get job :environment))
                            (seconds . ,(plist-get job :seconds))))
    (message "misete-gt: %s is transcribed (%.0f s)" id (plist-get job :seconds))
    (when-let* ((on-done (plist-get job :on-done)))
      (funcall on-done file))))

(provide 'misete-gt-transcribe)

;;; misete-gt-transcribe.el ends here
