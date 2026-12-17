;;; misete-gt-browser.el --- Videos that play in a Web browser  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel M. German

;; Author: Daniel M. German <dmg@uvic.ca>
;; URL: https://github.com/dmgerman/misete-gt
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Some videos can only be watched in a Web browser (Netflix's are
;; protected and cannot be downloaded).  Such a video gets a library
;; entry of kind "browser": its site, its URL, its title and its
;; subtitles, and no video file.
;;
;; `misete-gt-add-netflix-browser-tab' adds the Netflix video playing in
;; the active tab of the browser, through browser-gt.  The subtitles are the file the
;; page fetches when the video starts: browser-gt reports the requests
;; the page makes that match the site's filter (only their metadata),
;; and misete-gt fetches the reported URL itself and keeps it if it is
;; in a language of `misete-gt-subtitle-languages'.
;;
;; What misete-gt knows about each site is in `misete-gt-browser-sites';
;; browser-gt knows nothing about any site.  browser-gt is needed only
;; by the commands of this file.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'url)
(require 'misete-gt-library)
(require 'misete-gt-subtitles)

(declare-function browser-gt-request "ext:browser-gt" (name &optional payload client))
(declare-function browser-gt-observe-requests "ext:browser-gt" (filter callback &optional client))
(declare-function browser-gt-unobserve-requests "ext:browser-gt" (id &optional client))

(defcustom misete-gt-browser-reload t
  "Non-nil means reload the page of a video added from the browser.
The page fetches its subtitles when the video starts; reloading it
makes it fetch them again, now that misete-gt is watching.  The page
is not reloaded when its player has no subtitles in a language of
`misete-gt-subtitle-languages' selected."
  :type 'boolean
  :group 'misete-gt)

(defcustom misete-gt-browser-pause-seconds 30
  "Seconds to wait, after reloading a page, for its video to start and pause it.
The page plays the video when it is loaded again; misete-gt pauses it."
  :type 'number
  :group 'misete-gt)

(defcustom misete-gt-browser-capture-minutes 10
  "Minutes to wait for a browser video's subtitles before giving up."
  :type 'number
  :group 'misete-gt)

(defconst misete-gt-browser--netflix-metadata-js
  "(function (id) {
  // Read-only.  Every object read is checked, so that a change in
  // Netflix's page is reported with the part that is missing.
  var need = function (value, what) {
    if (value === undefined || value === null) throw new Error(what + ' not found');
    return value;
  };
  try {
    var app = need(window.netflix && netflix.appContext && netflix.appContext.state
                   && netflix.appContext.state.playerApp, 'netflix.appContext.state.playerApp');
    var state = need(app.getState && app.getState(), 'playerApp.getState()');
    var all = need(state.videoPlayer && state.videoPlayer.videoMetadata, 'videoPlayer.videoMetadata');
    var entry = need(all[id], 'videoMetadata[' + id + ']');
    var video = need(entry._metadataObject && entry._metadataObject.video, '_metadataObject.video');
    var out = { show: need(video.title, 'video.title'), type: video.type || null };
    if (video.type === 'show') {
      var current = need(video.currentEpisode, 'video.currentEpisode');
      (video.seasons || []).forEach(function (season) {
        (season.episodes || []).forEach(function (episode) {
          if (episode.id === current || episode.episodeId === current) {
            out.season = season.seq;
            out.episode = episode.seq;
            out.episodeTitle = episode.title;
            out.duration = episode.runtime;
          }
        });
      });
      need(out.episode, 'the current episode in video.seasons');
    } else {
      out.duration = video.runtime || null;
    }
    return JSON.stringify(out);
  } catch (e) {
    return JSON.stringify({ error: e.message });
  }
})(%S)"
  "JavaScript reading a Netflix video's titles in its page (world MAIN).
%S is replaced by the video's id on Netflix, as a string.")

(defconst misete-gt-browser--netflix-track-js
  "(function () {
  // Read-only: the subtitle track selected in Netflix's player.
  var need = function (value, what) {
    if (value === undefined || value === null) throw new Error(what + ' not found');
    return value;
  };
  try {
    var app = need(window.netflix && netflix.appContext && netflix.appContext.state
                   && netflix.appContext.state.playerApp, 'netflix.appContext.state.playerApp');
    var players = need(app.getAPI && app.getAPI().videoPlayer, 'playerApp.getAPI().videoPlayer');
    var ids = need(players.getAllPlayerSessionIds && players.getAllPlayerSessionIds(),
                   'videoPlayer.getAllPlayerSessionIds()');
    if (ids.length === 0) throw new Error('no player session (is the video open?)');
    var player = need(players.getVideoPlayerBySessionId(ids[ids.length - 1]), 'the player');
    var track = need(player.getTimedTextTrack && player.getTimedTextTrack(),
                     'player.getTimedTextTrack()');
    return JSON.stringify({ none: !!track.isNoneTrack, language: track.bcp47 || null,
                            name: track.displayName || null });
  } catch (e) {
    return JSON.stringify({ error: e.message });
  }
})()"
  "JavaScript reading the subtitle track selected in Netflix's player.")

(defun misete-gt-browser--eval-json (tab-id code)
  "Run CODE in the page of the tab TAB-ID (world MAIN); return its JSON answer.
The answer is an alist.  Signal an error if the page does not answer,
or if it answers with an error."
  (let* ((response (browser-gt-request "EVAL_IN_ACTIVE_TAB"
                                       (list :tabId tab-id :world "MAIN" :code code)))
         (result (plist-get (car (plist-get response :result)) :result))
         (data (if (stringp result)
                   (json-parse-string result :object-type 'alist :null-object nil
                                      :false-object nil)
                 (error "The page did not answer: %S" response))))
    (when (alist-get 'error data)
      (error "%s" (alist-get 'error data)))
    data))

(defun misete-gt-browser-netflix-track (tab-id)
  "Return the subtitle track selected in the Netflix player of the tab TAB-ID.
An alist: none (non-nil when subtitles are off), language and name."
  (misete-gt-browser--eval-json tab-id misete-gt-browser--netflix-track-js))

(defconst misete-gt-browser--netflix-pause-js
  "(function () {
  // Pause Netflix's player if it is playing; report its state.
  var need = function (value, what) {
    if (value === undefined || value === null) throw new Error(what + ' not found');
    return value;
  };
  try {
    var app = need(window.netflix && netflix.appContext && netflix.appContext.state
                   && netflix.appContext.state.playerApp, 'netflix.appContext.state.playerApp');
    var players = need(app.getAPI && app.getAPI().videoPlayer, 'playerApp.getAPI().videoPlayer');
    var ids = need(players.getAllPlayerSessionIds && players.getAllPlayerSessionIds(),
                   'videoPlayer.getAllPlayerSessionIds()');
    if (ids.length === 0) return JSON.stringify({ state: 'loading' });
    var player = need(players.getVideoPlayerBySessionId(ids[ids.length - 1]), 'the player');
    ['isReady', 'isPlaying', 'pause'].forEach(function (name) {
      if (typeof player[name] !== 'function') throw new Error('player.' + name + '() not found');
    });
    if (!player.isReady()) return JSON.stringify({ state: 'loading' });
    if (player.isPlaying()) { player.pause(); return JSON.stringify({ state: 'paused' }); }
    return JSON.stringify({ state: 'waiting' });
  } catch (e) {
    return JSON.stringify({ error: e.message });
  }
})()"
  "JavaScript pausing Netflix's player if it plays.
It answers the state: loading (no player ready yet), waiting (ready,
not playing) or paused (it was playing and is now paused).")

(defun misete-gt-browser-netflix-pause (tab-id)
  "Pause the Netflix player of the tab TAB-ID if it plays; return its state.
One of the symbols `loading', `waiting' and `paused', as described in
`misete-gt-browser--netflix-pause-js'."
  (intern (or (alist-get 'state (misete-gt-browser--eval-json
                                 tab-id misete-gt-browser--netflix-pause-js))
              (error "The page answered no state"))))

(defun misete-gt-browser-netflix-metadata (tab-id video-id)
  "Return the titles of the Netflix video VIDEO-ID playing in the tab TAB-ID.
An alist: show, type, and for an episode season, episode,
episode-title; duration in seconds.  Signal an error naming what was
not found in the page."
  (let ((data (misete-gt-browser--eval-json
               tab-id (format misete-gt-browser--netflix-metadata-js video-id))))
    `((show . ,(alist-get 'show data))
      (type . ,(alist-get 'type data))
      (season . ,(alist-get 'season data))
      (episode . ,(alist-get 'episode data))
      (episode-title . ,(alist-get 'episodeTitle data))
      (duration . ,(alist-get 'duration data)))))

(defvar misete-gt-browser-sites
  (list (list :name "netflix"
              :match (rx "netflix.com/" (? (+ alpha) "/") "watch/" (group (+ digit)))
              :url "https://www.netflix.com/watch/%s"
              ;; The page fetches TTML (text/xml) from Netflix's video
              ;; hosts; the video and audio segments come from the same
              ;; hosts with other content types.
              :subtitles '(:urls ("https://*.nflxvideo.net/*")
                           :initiator "netflix\\.com"
                           :contentType "xml")
              :extension "ttml"
              :metadata #'misete-gt-browser-netflix-metadata
              :subtitle-track #'misete-gt-browser-netflix-track
              :pause #'misete-gt-browser-netflix-pause))
  "The sites whose videos can be added from the browser.
Each is a plist:

  :name       the site's name, the first part of its videos' ids
  :match      regexp matching the URL of a video; group 1 is its id
              on the site
  :url        format of the video's URL, from its id on the site
  :subtitles  the filter of the subtitle requests, for
              `browser-gt-observe-requests'
  :extension  the extension of the subtitle files
  :metadata   function of the tab id and the video's id on the site,
              returning an alist of the video's titles (show, season,
              episode, episode-title, duration), or signalling an
              error; optional
  :subtitle-track  function of the tab id returning the subtitle track
              selected in the player, an alist with none (non-nil when
              subtitles are off) and language; optional
  :pause      function of the tab id that pauses the player if it
              plays, returning `loading', `waiting' or `paused';
              optional")

;;;; Sites and ids

(defun misete-gt-browser-site (url)
  "Return the site of the video at URL, from `misete-gt-browser-sites', or nil."
  (seq-find (lambda (site) (string-match-p (plist-get site :match) url))
            misete-gt-browser-sites))

(defun misete-gt-browser-site-named (name)
  "Return the site named NAME, from `misete-gt-browser-sites', or nil."
  (seq-find (lambda (site) (equal (plist-get site :name) name))
            misete-gt-browser-sites))

(defun misete-gt-browser-video-id (site url)
  "Return the id on SITE of the video at URL."
  (when (string-match (plist-get site :match) url)
    (match-string 1 url)))

(defun misete-gt-browser-id (site url)
  "Return the library id of the video at URL on SITE."
  (format "%s-%s" (plist-get site :name) (misete-gt-browser-video-id site url)))

(defun misete-gt-browser-video-p (id)
  "Return non-nil if the video ID of the library plays in the browser."
  (equal (alist-get 'kind (misete-gt-read-source id)) "browser"))

;;;; The library entry

(defun misete-gt-browser-title (metadata)
  "Return a title made from METADATA, or nil if it has none.
For an episode: the show, S<season>E<episode> and the episode's title."
  (when-let* ((show (alist-get 'show metadata)))
    (string-join (delq nil (list show
                                 (and (alist-get 'episode metadata)
                                      (format "S%sE%s" (or (alist-get 'season metadata) 1)
                                              (alist-get 'episode metadata)))
                                 (alist-get 'episode-title metadata)))
                 " ")))

(defun misete-gt-browser-record (site url title metadata old)
  "Return the source record of the video at URL on SITE, titled TITLE.
METADATA is the alist of its titles from the page, or nil.  OLD is
the video's previous record, or nil: its date and subtitles are kept,
and its metadata when METADATA is nil."
  (let ((video-id (misete-gt-browser-video-id site url)))
    `((id . ,(misete-gt-browser-id site url))
      (kind . "browser")
      (site . ,(plist-get site :name))
      (site-id . ,video-id)
      (url . ,(format (plist-get site :url) video-id))
      (added . ,(or (alist-get 'added old)
                    (format-time-string "%Y-%m-%dT%H:%M:%S%z")))
      (title . ,title)
      (metadata . ,(or metadata (alist-get 'metadata old)))
      (subtitles . ,(vconcat (alist-get 'subtitles old))))))

(defun misete-gt-browser-add-subtitles (id entry)
  "Add the subtitle ENTRY to the record of the video ID.
An entry for the same file is replaced."
  (let* ((record (misete-gt-read-source id))
         (others (seq-remove (lambda (s) (equal (alist-get 'file s) (alist-get 'file entry)))
                             (alist-get 'subtitles record))))
    (misete-gt-write-source
     id (cons (cons 'subtitles (vconcat others (list entry)))
              (seq-remove (lambda (pair) (eq (car pair) 'subtitles)) record)))))

;;;; Capturing the subtitles

(defun misete-gt-browser-subtitle-file-name (id language extension)
  "Return the name of the subtitle file of ID in LANGUAGE, with EXTENSION."
  (format "%s.%s.%s" id (or language "und") extension))

(defun misete-gt-browser-check-subtitles (text site)
  "Return what TEXT, a file fetched for a video on SITE, is.
One of:

  (ok LANGUAGE CUES)    subtitles in a language of
                        `misete-gt-subtitle-languages', with CUES cues
  (language LANGUAGE)   subtitles in another language
  (unreadable MESSAGE)  not subtitles misete-gt can read"
  (condition-case err
      (let ((cues (misete-gt-subtitles-parse text (concat "x." (plist-get site :extension))))
            (language (misete-gt-subtitles-language text)))
        (cond ((null cues) (list 'unreadable "no cues in it"))
              ((misete-gt-wanted-language-p language) (list 'ok language (length cues)))
              (t (list 'language language))))
    (error (list 'unreadable (error-message-string err)))))

(defun misete-gt-browser-save-subtitles (id site language text url)
  "Keep TEXT, subtitles in LANGUAGE fetched from URL, for the video ID on SITE."
  (let ((file (misete-gt-browser-subtitle-file-name id language (plist-get site :extension))))
    (with-temp-file (expand-file-name file (misete-gt-video-directory id))
      (set-buffer-file-coding-system 'utf-8)
      (insert text))
    (misete-gt-browser-add-subtitles
     id `((file . ,file)
          (language . ,language)
          (origin . ,(format "%s, fetched by the page" (plist-get site :name)))
          (fetched . ,(format-time-string "%Y-%m-%dT%H:%M:%S%z"))
          (source-host . ,(url-host (url-generic-parse-url url)))))))

(defun misete-gt-browser--warn (format-string &rest args)
  "Show a warning made from FORMAT-STRING and ARGS, in the *Warnings* buffer.
A failure to capture subtitles must be seen: the site may have changed
how it serves them."
  (display-warning 'misete-gt (apply #'format format-string args)))

(defun misete-gt-browser-capture-log-file (id)
  "Return the file listing the requests observed for the video ID."
  (expand-file-name "capture.log" (misete-gt-video-directory id)))

(defun misete-gt-browser--log (id event)
  "Add the request in EVENT to the capture log of the video ID.
The URL's query (a signature that expires) is left out."
  (let ((url (url-generic-parse-url (plist-get event :url))))
    (write-region (format "%s %s %s %s %s://%s%s\n"
                          (format-time-string "%FT%T%z")
                          (plist-get event :statusCode)
                          (or (plist-get event :contentType) "-")
                          (let ((length (plist-get event :contentLength)))
                            (if (member length '(nil "")) "-" length))
                          (url-type url) (url-host url)
                          (car (url-path-and-query url)))
                  nil (misete-gt-browser-capture-log-file id) t 'silent)))

(defun misete-gt-browser--fetched (status id site url observer)
  "Handle the file fetched from URL for ID on SITE, with STATUS.
The current buffer holds the response.  Subtitles in a wanted language
are kept and OBSERVER is removed; anything else is reported."
  (let* ((failure (plist-get status :error))
         (text (and (not failure)
                    (progn (goto-char (point-min))
                           (re-search-forward "\r?\n\r?\n" nil t))
                    (decode-coding-string
                     (buffer-substring-no-properties (point) (point-max)) 'utf-8)))
         (check (and text (misete-gt-browser-check-subtitles text site))))
    (kill-buffer)
    (pcase check
      ('nil
       (misete-gt-browser--warn "%s: could not fetch the file the page fetched (%s): %S"
                                id (url-host (url-generic-parse-url url)) failure))
      (`(ok ,language ,cues)
       (misete-gt-browser-save-subtitles id site language text url)
       (browser-gt-unobserve-requests observer)
       (message "misete-gt: saved the %s subtitles of %s (%d cues); M-x misete-gt-open to read them"
                language id cues))
      (`(language ,language)
       (misete-gt-browser--warn "%s: the page fetched subtitles in %s, not in %s: \
choose %s subtitles in the player"
                                id (or language "an unknown language")
                                (string-join misete-gt-subtitle-languages "/")
                                (car misete-gt-subtitle-languages)))
      (`(unreadable ,why)
       (misete-gt-browser--warn "%s: a file the page fetched from %s is not subtitles \
misete-gt can read (%s); if no subtitles are saved, %s may have changed its format \
(see `misete-gt-browser-sites')"
                                id (url-host (url-generic-parse-url url)) why
                                (plist-get site :name))))))

(defun misete-gt-browser--observed (id site event)
  "Fetch the subtitle file reported in EVENT, for the video ID on SITE."
  (let ((url (plist-get event :url))
        (observer (plist-get event :observer)))
    (misete-gt-browser--log id event)
    (if (not (equal (plist-get event :statusCode) 200))
        (misete-gt-browser--warn "%s: a subtitle request of the page failed (HTTP %s)"
                                 id (plist-get event :statusCode))
      ;; Called while browser-gt handles the extension's message: the
      ;; fetch and its callback run later.
      (url-retrieve url (lambda (status)
                          (misete-gt-browser--fetched status id site url observer))
                    nil t t))))

(defun misete-gt-browser--give-up (id site observer)
  "Stop waiting for the subtitles of ID on SITE (OBSERVER) unless they arrived."
  (unless (misete-gt-video-subtitle-file id)
    (condition-case err
        (browser-gt-unobserve-requests observer)
      (error (misete-gt-browser--warn "%s: could not stop observing the page: %s"
                                      id (error-message-string err))))
    (if (file-exists-p (misete-gt-browser-capture-log-file id))
        (misete-gt-browser--warn "%s: no subtitles kept after %s minutes; the requests \
seen are in %s"
                                 id misete-gt-browser-capture-minutes
                                 (misete-gt-browser-capture-log-file id))
      (misete-gt-browser--warn "%s: the page made no request matching %s's subtitle \
filter in %s minutes.  If the video was started (or the page reloaded) with subtitles on, \
%s may have changed where it fetches them: see `misete-gt-browser-sites'"
                               id (plist-get site :name) misete-gt-browser-capture-minutes
                               (plist-get site :name)))))

(defun misete-gt-browser-capture-subtitles (id site tab-id)
  "Wait for the page in the tab TAB-ID to fetch the subtitles of ID on SITE.
Return the observer's id."
  (let ((observer (browser-gt-observe-requests
                   (append (plist-get site :subtitles) (list :tabId tab-id))
                   (lambda (event) (misete-gt-browser--observed id site event)))))
    (run-at-time (* 60 misete-gt-browser-capture-minutes) nil
                 #'misete-gt-browser--give-up id site observer)
    observer))

;;;; Commands

(defun misete-gt-browser-active-tab ()
  "Return the active tab of the browser, a plist with :id, :url and :title."
  (unless (or (fboundp 'browser-gt-request) (require 'browser-gt nil t))
    (user-error "Videos in the browser need browser-gt"))
  (or (car (browser-gt-request "GET_ACTIVE_TAB"))
      (user-error "The browser has no active tab")))

(defun misete-gt-browser-metadata (site tab url)
  "Return the titles of the video at URL on SITE, read from its TAB.
nil if SITE has no metadata function, or if it fails; a failure is
shown as a warning, because the site may have changed its page."
  (when-let* ((function (plist-get site :metadata)))
    (condition-case err
        (funcall function (plist-get tab :id) (misete-gt-browser-video-id site url))
      (error
       (misete-gt-browser--warn "Could not read the title of %s from the page: %s.  \
If this persists, %s may have changed its page: see `%s'"
                                url (error-message-string err)
                                (plist-get site :name) function)
       nil))))

(defun misete-gt-browser-subtitle-track (site tab)
  "Return the subtitle track selected in the player of TAB, on SITE.
An alist with none and language, or nil if SITE cannot tell or the
reading failed; a failure is shown as a warning."
  (when-let* ((function (plist-get site :subtitle-track)))
    (condition-case err
        (funcall function (plist-get tab :id))
      (error
       (misete-gt-browser--warn "Could not read the subtitle track selected in the player \
of %s: %s.  If this persists, %s may have changed its player: see `%s'"
                                (plist-get tab :url) (error-message-string err)
                                (plist-get site :name) function)
       nil))))

(defun misete-gt-browser--reload (tab)
  "Reload the page of TAB; a failure is shown as a warning.
Return non-nil if the browser reloaded it."
  (let ((response (condition-case err
                      (browser-gt-request "RELOAD_TAB" (list :id (plist-get tab :id)))
                    (error (list :status "error" :message (error-message-string err))))))
    (if (equal (plist-get response :status) "error")
        (progn (misete-gt-browser--warn "Could not reload %s: %s; reload it yourself"
                                        (plist-get tab :url) (plist-get response :message))
               nil)
      t)))

(defun misete-gt-browser--pause-after-reload (site tab seconds-left &optional last-error)
  "Pause the video of TAB, on SITE, once it plays after the reload.
Check once a second while SECONDS-LEFT is positive.  Errors are
expected while the page loads; LAST-ERROR is the last one.  When the
time is up, a player that never became ready, an error or a video
still playing is shown as a warning."
  (let* ((result (condition-case err
                     (funcall (plist-get site :pause) (plist-get tab :id))
                   (error (cons 'error (error-message-string err)))))
         (state (if (consp result) nil result))
         (last-error (if (consp result) (cdr result) last-error)))
    (cond ((eq state 'paused)
           (message "misete-gt: paused the video in the browser"))
          ((> seconds-left 0)
           (run-at-time 1 nil #'misete-gt-browser--pause-after-reload
                        site tab (1- seconds-left) last-error))
          ((eq state 'waiting) nil)
          (t
           (misete-gt-browser--warn "Could not pause the video of %s after reloading it \
(%s).  If this persists, %s may have changed its player: see `%s'"
                                    (plist-get tab :url)
                                    (or last-error "the player was never ready")
                                    (plist-get site :name) (plist-get site :pause))))))

(defun misete-gt-browser--start (id site tab)
  "Make the page of TAB, the video ID on SITE, fetch its subtitles.
Reload it if its player has subtitles in a wanted language (or cannot
tell); otherwise ask the user to choose them, which makes the page
fetch them."
  (let* ((track (misete-gt-browser-subtitle-track site tab))
         (wanted (string-join misete-gt-subtitle-languages "/")))
    (cond ((and track (or (alist-get 'none track)
                          (not (member (alist-get 'language track)
                                       misete-gt-subtitle-languages))))
           (message "misete-gt: added %s; now choose %s subtitles in the player \
(they are %s), and misete-gt saves them"
                    id wanted (if (alist-get 'none track) "off"
                                (or (alist-get 'name track) (alist-get 'language track)))))
          ((and misete-gt-browser-reload (misete-gt-browser--reload tab))
           (when (plist-get site :pause)
             (run-at-time 1 nil #'misete-gt-browser--pause-after-reload
                          site tab misete-gt-browser-pause-seconds))
           (message "misete-gt: added %s; reloading the page so that it fetches its \
subtitles again" id))
          (t
           (message "misete-gt: added %s; now start the video (or reload the page) \
with %s subtitles on" id wanted)))))

(defun misete-gt-browser-add-tab (site-name &optional title)
  "Add the video of the site SITE-NAME playing in the browser's active tab.
SITE-NAME names a site of `misete-gt-browser-sites'.  TITLE is the
video's title; if nil it is read, with the title read from the page
\(see `misete-gt-browser-sites') as the default, or else the tab's title.
If the video is in the library already, the user confirms first, and
its title is the default.  The subtitles are saved when the page
fetches them.  Return the video's id, or nil if the user declined."
  (let* ((site (or (misete-gt-browser-site-named site-name)
                   (error "No site named %s in `misete-gt-browser-sites'" site-name)))
         (tab (misete-gt-browser-active-tab))
         (url (plist-get tab :url))
         (url (if (string-match-p (plist-get site :match) (or url ""))
                  url
                (user-error "The active tab is not a %s video: %s" site-name url)))
         (id (misete-gt-browser-id site url))
         (old (misete-gt-read-source id)))
    (if (and old (not (y-or-n-p (format "%s (%s) is in the library; add it again, \
fetching its subtitles again? "
                                        id (or (alist-get 'title old) "no title")))))
        (progn (message "misete-gt: %s left as it was" id)
               nil)
      (misete-gt-browser--add id site tab url old title))))

(defun misete-gt-browser--add (id site tab url old title)
  "Add the video ID at URL on SITE, playing in TAB; OLD is its previous record.
TITLE is its title, or nil to read it: the default is its previous
title, else the title read from the page, else the tab's title."
  (let* ((metadata (misete-gt-browser-metadata site tab url))
         (title (or title
                    (read-string "Title: " (or (alist-get 'title old)
                                               (misete-gt-browser-title metadata)
                                               (plist-get tab :title))))))
    (make-directory (misete-gt-video-directory id) t)
    (misete-gt-write-source id (misete-gt-browser-record site url title metadata old))
    ;; The log of this capture only: `misete-gt-browser--give-up' reads it.
    (when (file-exists-p (misete-gt-browser-capture-log-file id))
      (delete-file (misete-gt-browser-capture-log-file id)))
    (misete-gt-browser-capture-subtitles id site (plist-get tab :id))
    (misete-gt-browser--start id site tab)
    id))

;;;###autoload
(defun misete-gt-add-netflix-browser-tab (&optional title)
  "Add the Netflix video playing in the browser's active tab to the library.
TITLE is its title; interactively it is read, with the show, season,
episode and episode title read from the page as the default.  The
subtitles are saved when the page fetches them: if the player has
subtitles in a language of `misete-gt-subtitle-languages' selected,
the page is reloaded (see `misete-gt-browser-reload'); otherwise
choose them in the player.  A video already in the library is added
again only after confirmation.  Return the video's id, or nil."
  (interactive)
  (misete-gt-browser-add-tab "netflix" title))

(provide 'misete-gt-browser)

;;; misete-gt-browser.el ends here
