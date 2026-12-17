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
(require 'misete-gt-player)

(declare-function browser-gt-request "ext:browser-gt" (name &optional payload client))
(declare-function browser-gt-observe-requests "ext:browser-gt" (filter callback &optional client))
(declare-function browser-gt-unobserve-requests "ext:browser-gt" (id &optional client))
(declare-function browser-gt-request-async "ext:browser-gt" (name payload callback &optional client))
(declare-function browser-gt-browser-tabs "ext:browser-gt" (&optional browsers))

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

(defconst misete-gt-browser--prime-metadata-js
  "(function () {
  // Read-only: the title from the player (shown while its controls
  // are) or from the page's title, the episode line if the player shows
  // one, and the length of the video with media loaded.
  try {
    var prefix = 'Prime Video: ';
    var text = function (selector) {
      var element = document.querySelector(selector);
      return element && element.innerText.trim() || null;
    };
    var page = document.title || '';
    var show = text('[class*=\"atvwebplayersdk-title-text\"]')
               || (page.indexOf(prefix) === 0 ? page.slice(prefix.length).trim() : null);
    if (!show)
      throw new Error('no title: the page title (' + JSON.stringify(page.slice(0, 60))
                      + ') does not start with ' + JSON.stringify(prefix)
                      + ', and the player shows none');
    var video = Array.prototype.filter.call(document.querySelectorAll('video'), function (v) {
      return v.readyState > 0 && isFinite(v.duration);
    })[0];
    return JSON.stringify({ show: show,
                            episodeTitle: text('[class*=\"atvwebplayersdk-subtitle-text\"]'),
                            duration: video ? Math.round(video.duration) : null });
  } catch (e) {
    return JSON.stringify({ error: e.message });
  }
})()"
  "JavaScript reading a Prime Video video's titles in its page.")

(defun misete-gt-browser-prime-metadata (tab-id _video-id)
  "Return the titles of the Prime Video video playing in the tab TAB-ID.
An alist: show, episode-title (the player's episode line, if it shows
one), duration in seconds.  Signal an error naming what was not found."
  (let ((data (misete-gt-browser--eval-json tab-id misete-gt-browser--prime-metadata-js)))
    `((show . ,(alist-get 'show data))
      (episode-title . ,(alist-get 'episodeTitle data))
      (duration . ,(alist-get 'duration data)))))

(defconst misete-gt-browser--html5-provider-js
  "function () {
    // The element with media loaded: a page can have others, empty
    // (Prime Video's first <video> is).
    var video = Array.prototype.filter.call(document.querySelectorAll('video'), function (v) {
      return v.readyState > 0 && isFinite(v.duration);
    })[0];
    need(video, 'a <video> element with media loaded (is the video open?)');
    var play = function (fail) {
      var promise = video.play();
      if (promise && promise.catch) promise.catch(function (e) {
        // A page's own pause during a seek interrupts play(); expected.
        if (e.name !== 'AbortError')
          fail('the browser refused to play (' + e.name + ': ' + e.message + ')');
      });
    };
    return {
      // Play from MS.  A playing video is seeked; its player resumes.
      // A paused one is played first, muted, and seeked once it plays:
      // some players (Prime Video's) finish a seek only while playing,
      // and pause during a seek made while paused.
      start: function (ms, fail) {
        if (!video.paused) { video.currentTime = ms / 1000; return; }
        var muted = video.muted;
        var restore = function () { video.muted = muted; };
        var seek = function () {
          video.removeEventListener('playing', seek);
          video.addEventListener('seeked', function done() {
            video.removeEventListener('seeked', done);
            restore();
          });
          video.currentTime = ms / 1000;
        };
        video.muted = true;
        setTimeout(restore, 3000);
        video.addEventListener('playing', seek);
        play(fail);
      },
      play: function (fail) { play(fail); },
      pause: function () { video.pause(); },
      time: function () { return video.currentTime * 1000; },
      paused: function () { return video.paused; } };
  }"
  "JavaScript provider for a page with a <video> element.
It controls the first one with media loaded.")

(defconst misete-gt-browser--netflix-provider-js
  "function () {
    var app = need(window.netflix && netflix.appContext && netflix.appContext.state
                   && netflix.appContext.state.playerApp, 'netflix.appContext.state.playerApp');
    var players = need(app.getAPI && app.getAPI().videoPlayer, 'playerApp.getAPI().videoPlayer');
    var ids = need(players.getAllPlayerSessionIds && players.getAllPlayerSessionIds(),
                   'videoPlayer.getAllPlayerSessionIds()');
    if (ids.length === 0) throw new Error('no player session (is the video open?)');
    var player = need(players.getVideoPlayerBySessionId(ids[ids.length - 1]), 'the player');
    ['seek', 'play', 'pause', 'getCurrentTime', 'isPaused'].forEach(function (name) {
      if (typeof player[name] !== 'function') throw new Error('player.' + name + '() not found');
    });
    return { start: function (ms) { player.seek(ms); player.play(); },
             play: function () { player.play(); },
             pause: function () { player.pause(); },
             time: function () { return player.getCurrentTime(); },
             paused: function () { return player.isPaused(); } };
  }"
  "JavaScript provider for Netflix's player, through its player API.")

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
              :reload t
              :metadata #'misete-gt-browser-netflix-metadata
              :subtitle-track #'misete-gt-browser-netflix-track
              :pause #'misete-gt-browser-netflix-pause
              :player misete-gt-browser--netflix-provider-js)
        (list :name "prime"
              :match (rx (or "primevideo.com/" (seq "amazon." (+ (any "a-z" ".")) "/"))
                         (* (not (any "?#"))) "detail/" (group (+ (any "A-Z" "a-z" "0-9"))))
              :url "https://www.primevideo.com/detail/%s"
              ;; TTML2 files, served as application/octet-stream, from
              ;; Amazon's subtitle host; the URLs are not signed.
              :subtitles '(:urls ("https://cf-timedtext.aux.pv-cdn.net/*")
                           :url "\\.(ttml2?|dfxp)(\\?|$)")
              :extension "ttml"
              ;; Prime Video's Japanese files say xml:lang="jp".
              :languages '(("jp" . "ja"))
              :metadata #'misete-gt-browser-prime-metadata))
  "The sites whose videos can be added from the browser.
Each is a plist:

  :name       the site's name, the first part of its videos' ids
  :match      regexp matching the URL of a video; group 1 is its id
              on the site
  :url        format of the video's URL, from its id on the site
  :subtitles  the filter of the subtitle requests, for
              `browser-gt-observe-requests'
  :extension  the extension of the subtitle files
  :languages  alist mapping the site's language codes to standard ones,
              as ((\"jp\" . \"ja\")); optional
  :reload     non-nil if reloading a video's page makes it fetch the
              subtitles again (see `misete-gt-browser-reload'); a site
              without it asks the user to start the video or choose its
              subtitles
  :metadata   function of the tab id and the video's id on the site,
              returning an alist of the video's titles (show, season,
              episode, episode-title, duration), or signalling an
              error; optional
  :subtitle-track  function of the tab id returning the subtitle track
              selected in the player, an alist with none (non-nil when
              subtitles are off) and language; optional
  :pause      function of the tab id that pauses the player if it
              plays, returning `loading', `waiting' or `paused';
              optional
  :player     JavaScript function returning the provider that controls
              the page's player (see `misete-gt-browser--player-js');
              optional, the page's <video> element by default")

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

(defun misete-gt-browser-language (site language)
  "Return LANGUAGE, a code from SITE, as a standard code (see :languages)."
  (or (cdr (assoc language (plist-get site :languages))) language))

(defun misete-gt-browser-check-subtitles (text site)
  "Return what TEXT, a file fetched for a video on SITE, is.
One of:

  (ok LANGUAGE CUES)    subtitles in a language of
                        `misete-gt-subtitle-languages', with CUES cues
  (language LANGUAGE)   subtitles in another language
  (unreadable MESSAGE)  not subtitles misete-gt can read"
  (condition-case err
      (let ((cues (misete-gt-subtitles-parse text (concat "x." (plist-get site :extension))))
            (language (misete-gt-browser-language site (misete-gt-subtitles-language text))))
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
If SITE's pages fetch them again when reloaded (:reload), reload it
when its player has subtitles in a wanted language (or cannot tell);
otherwise ask the user to choose them, or to start the video, which
makes the page fetch them."
  (let* ((track (misete-gt-browser-subtitle-track site tab))
         (wanted (string-join misete-gt-subtitle-languages "/")))
    (cond ((and track (or (alist-get 'none track)
                          (not (member (alist-get 'language track)
                                       misete-gt-subtitle-languages))))
           (message "misete-gt: added %s; now choose %s subtitles in the player \
(they are %s), and misete-gt saves them"
                    id wanted (if (alist-get 'none track) "off"
                                (or (alist-get 'name track) (alist-get 'language track)))))
          ((and (plist-get site :reload) misete-gt-browser-reload
                (misete-gt-browser--reload tab))
           (when (plist-get site :pause)
             (run-at-time 1 nil #'misete-gt-browser--pause-after-reload
                          site tab misete-gt-browser-pause-seconds))
           (message "misete-gt: added %s; reloading the page so that it fetches its \
subtitles again" id))
          ((plist-get site :reload)
           (message "misete-gt: added %s; now start the video (or reload the page) \
with %s subtitles on" id wanted))
          (t
           (message "misete-gt: added %s; now start the video with %s subtitles on, \
or turn them off and on again in the player, so that the page fetches them"
                    id wanted)))))

(defun misete-gt-browser-add-tab (site-name &optional title no-subtitles)
  "Add the video of the site SITE-NAME playing in the browser's active tab.
SITE-NAME names a site of `misete-gt-browser-sites'.  TITLE is the
video's title; if nil it is read, with the title read from the page
\(see `misete-gt-browser-sites') as the default, or else the tab's title.
If the video is in the library already, the user confirms first, and
its title is the default.  The subtitles are saved when the page
fetches them, unless NO-SUBTITLES is non-nil (a video without
subtitles on the site, for which the user provides a file, see
`misete-gt-add-subtitles').  Return the video's id, or nil if the user
declined."
  (let* ((site (or (misete-gt-browser-site-named site-name)
                   (error "No site named %s in `misete-gt-browser-sites'" site-name)))
         (tab (misete-gt-browser-active-tab))
         (url (plist-get tab :url))
         (url (if (string-match-p (plist-get site :match) (or url ""))
                  url
                (user-error "The active tab is not a %s video: %s" site-name url)))
         (id (misete-gt-browser-id site url))
         (old (misete-gt-read-source id)))
    (if (and old (not (y-or-n-p (format "%s (%s) is in the library; add it again%s? "
                                        id (or (alist-get 'title old) "no title")
                                        (if no-subtitles "" ", fetching its subtitles again")))))
        (progn (message "misete-gt: %s left as it was" id)
               nil)
      (misete-gt-browser--add id site tab url old title no-subtitles))))

(defun misete-gt-browser--add (id site tab url old title &optional no-subtitles)
  "Add the video ID at URL on SITE, playing in TAB; OLD is its previous record.
TITLE is its title, or nil to read it: the default is its previous
title, else the title read from the page, else the tab's title.
Unless NO-SUBTITLES, wait for the page to fetch the subtitles."
  (let* ((metadata (misete-gt-browser-metadata site tab url))
         (title (or title
                    (read-string "Title: " (or (alist-get 'title old)
                                               (misete-gt-browser-title metadata)
                                               (plist-get tab :title))))))
    (make-directory (misete-gt-video-directory id) t)
    (misete-gt-write-source id (misete-gt-browser-record site url title metadata old))
    (if no-subtitles
        (message "misete-gt: added %s, without waiting for its subtitles; \
M-x misete-gt-add-subtitles adds a subtitle file" id)
      ;; The log of this capture only: `misete-gt-browser--give-up' reads it.
      (when (file-exists-p (misete-gt-browser-capture-log-file id))
        (delete-file (misete-gt-browser-capture-log-file id)))
      (misete-gt-browser-capture-subtitles id site (plist-get tab :id))
      (misete-gt-browser--start id site tab))
    id))

;;;###autoload
(defun misete-gt-add-netflix-browser-tab (&optional title no-subtitles)
  "Add the Netflix video playing in the browser's active tab to the library.
TITLE is its title; interactively it is read, with the show, season,
episode and episode title read from the page as the default.  The
subtitles are saved when the page fetches them: if the player has
subtitles in a language of `misete-gt-subtitle-languages' selected,
the page is reloaded (see `misete-gt-browser-reload'); otherwise
choose them in the player.  With a prefix argument (NO-SUBTITLES), the
subtitles are not waited for: add a subtitle file with
`misete-gt-add-subtitles'.  A video already in the library is added
again only after confirmation.  Return the video's id, or nil."
  (interactive (list nil current-prefix-arg))
  (misete-gt-browser-add-tab "netflix" title no-subtitles))

;;;###autoload
(defun misete-gt-add-prime-browser-tab (&optional title no-subtitles)
  "Add the Prime Video video playing in the browser's active tab to the library.
TITLE is its title; interactively it is read, with the title shown in
the page as the default.  The subtitles are saved when the page
fetches them: start the video with subtitles in a language of
`misete-gt-subtitle-languages' on, or turn them off and on again in the
player.  With a prefix argument (NO-SUBTITLES), the subtitles are not
waited for: add a subtitle file with `misete-gt-add-subtitles' (some
Prime Video videos have none).  A video already in the library is
added again only after confirmation.  Return the video's id, or nil."
  (interactive (list nil current-prefix-arg))
  (misete-gt-browser-add-tab "prime" title no-subtitles))

;;;; The browser tab as the player

;; The reader plays a browser video through its tab: a script in the
;; page (world MAIN) controls the site's player through a "provider",
;; an object with start(ms) (play from there), play(), pause(), time()
;; (ms) and paused().
;; Netflix's provider uses its player API, because setting the
;; <video>'s currentTime freezes Netflix's playback; other sites use
;; the <video> element.  A range is stopped by the page itself, which
;; checks the time every 10 ms; Emacs asks the page for the time and
;; the state a few times a second, to follow the cue being heard.

(defcustom misete-gt-browser-poll-seconds 0.25
  "Seconds between two readings of a browser video's position while it plays.
While it is paused, it is read four times less often."
  :type 'number
  :group 'misete-gt)

(defconst misete-gt-browser--player-js
  "(function (op, args) {
  var need = function (value, what) {
    if (value === undefined || value === null) throw new Error(what + ' not found');
    return value;
  };
  try {
    var api = (PROVIDER)();
    var s = window.__miseteGt || (window.__miseteGt = {});
    var clear = function () {
      if (s.timer) { clearInterval(s.timer); s.timer = null; }
      s.range = null;
    };
    var fail = function (message) { s.failed = message; };
    if (op === 'play-range') {
      clear();
      s.range = { start: args.start, end: args.end, since: Date.now(),
                  landed: false, played: false };
      api.start(args.start, fail);
      s.timer = setInterval(function () {
        try {
          var range = s.range, now = api.time();
          if (!range) { clear(); return; }
          var elapsed = Date.now() - range.since;
          // Until the seek lands, the old position is not the range's.
          if (!range.landed) {
            if (now >= range.start - 1000 && now < range.end + 1000) {
              range.landed = true;
            } else {
              if (elapsed > 3000) {
                api.pause();
                fail('the seek to ' + range.start + ' ms did not land (at ' + Math.round(now) + ' ms)');
                clear();
              }
              return;
            }
          }
          if (!api.paused()) range.played = true;
          if (now >= range.end) {
            api.pause();
            clear();
          } else if (elapsed > 3000 && !range.played) {
            fail('the video did not start playing at ' + range.start + ' ms');
            clear();
          }
        } catch (e) { fail(e.message); clear(); }
      }, 10);
    } else if (op === 'play-from') {
      clear(); api.start(args.start, fail);
    } else if (op === 'resume') {
      clear(); api.play(fail);
    } else if (op === 'pause') {
      clear(); api.pause();
    } else if (op !== 'state') {
      throw new Error('unknown operation ' + op);
    }
    var failed = s.failed || null;
    s.failed = null;
    // Right after a seek the player still reports the old position.
    var seeked = op === 'play-range' || op === 'play-from';
    return JSON.stringify({ time: seeked ? null : api.time(), paused: !!api.paused(),
                            ranging: !!s.range, failed: failed });
  } catch (e) {
    return JSON.stringify({ error: e.message });
  }
})"
  "JavaScript running an operation of the browser player in the page.
PROVIDER is replaced by the site's provider: an object with
start(ms, fail) (play from MS; FAIL reports a failure), play(fail),
pause(), time() (ms) and paused().  The function is called
with the operation (state, play-range, play-from, resume, pause) and
its arguments, and answers the time (ms; null after a seek, which the
player has not finished), whether the player is paused,
whether a range is playing, and a failure of the last range, if any.")

(cl-defstruct (misete-gt-browser-player (:constructor misete-gt-browser-player--make))
  "A player: the browser TAB showing the video ID, on SITE.
STATE is a mutable plist (as the mpv player's): :live, :position
\(seconds), :paused, :on-position, :on-stop (the range's function),
:generation (counts the commands, so that a reading sent before the
last command is not taken for its result), :polling (a reading is on
its way), :failures (readings failed in a row), :tick and :timer."
  tab site id (state (list :live t :paused t :generation 0 :failures 0 :tick 0)))

(defun misete-gt-browser-player--get (player key)
  "Return KEY of the state of PLAYER."
  (plist-get (misete-gt-browser-player-state player) key))

(defun misete-gt-browser-player--put (player key value)
  "Set KEY of the state of PLAYER to VALUE."
  (setf (misete-gt-browser-player-state player)
        (plist-put (misete-gt-browser-player-state player) key value)))

(defun misete-gt-browser-player--code (player op &optional args)
  "Return the script running OP with ARGS (an alist) in PLAYER's page."
  (concat (string-replace "PROVIDER"
                          (or (plist-get (misete-gt-browser-player-site player) :player)
                              misete-gt-browser--html5-provider-js)
                          misete-gt-browser--player-js)
          "(" (json-serialize op) ", " (json-serialize (or args '((none . :null)))) ")"))

(defun misete-gt-browser-player--payload (player op &optional args)
  "Return the browser-gt request payload running OP with ARGS in PLAYER's tab."
  (list :tabId (plist-get (misete-gt-browser-player-tab player) :id)
        :world "MAIN"
        :code (misete-gt-browser-player--code player op args)))

(defun misete-gt-browser-player--parse (response)
  "Return the page's answer in the browser-gt RESPONSE, as an alist.
Signal an error if the page did not answer, or answered an error."
  (let* ((result (plist-get (car (plist-get response :result)) :result))
         (data (if (stringp result)
                   (json-parse-string result :object-type 'alist :null-object nil
                                      :false-object nil)
                 (error "The page did not answer: %S" response))))
    (when (alist-get 'error data)
      (error "%s" (alist-get 'error data)))
    data))

(defun misete-gt-browser-player--hint (player)
  "Return the sentence telling what may have changed, for PLAYER's site."
  (format "if this persists, %s may have changed its player (see `misete-gt-browser-sites')"
          (plist-get (misete-gt-browser-player-site player) :name)))

(defun misete-gt-browser-player--take (player data generation)
  "Record in PLAYER the page's answer DATA, sent after command GENERATION.
Report a failed range.  If no command was given since, also update the
pause, call the range's :on-stop when the page has stopped it, and
record the position and pass it on, if the answer has one; an older
answer describes the page before the last command, and is not used
for that."
  (let ((position (and (alist-get 'time data) (/ (alist-get 'time data) 1000.0))))
    (when-let* ((failed (alist-get 'failed data)))
      (misete-gt-browser--warn "%s: %s; %s" (misete-gt-browser-player-id player) failed
                               (misete-gt-browser-player--hint player)))
    (when (= generation (misete-gt-browser-player--get player :generation))
      (misete-gt-browser-player--put player :paused (alist-get 'paused data))
      (unless (alist-get 'ranging data)
        (misete-gt-browser-player--end-range player))
      ;; No position right after a seek: the next reading has it.
      (when position
        (misete-gt-browser-player--put player :position position)
        (when-let* ((on-position (misete-gt-browser-player--get player :on-position)))
          (funcall on-position position))))))

(defun misete-gt-browser-player--end-range (player)
  "Forget PLAYER's range and call its :on-stop, if any."
  (when-let* ((on-stop (misete-gt-browser-player--get player :on-stop)))
    (misete-gt-browser-player--put player :on-stop nil)
    (funcall on-stop)))

(defun misete-gt-browser-player--run (player op &optional args)
  "Run OP with ARGS in PLAYER's page now, and record its answer.
A failure is a `user-error' naming what failed."
  (let ((generation (1+ (misete-gt-browser-player--get player :generation))))
    (misete-gt-browser-player--put player :generation generation)
    (let ((data (condition-case err
                    (misete-gt-browser-player--parse
                     (browser-gt-request "EVAL_IN_ACTIVE_TAB"
                                         (misete-gt-browser-player--payload player op args)
                                         (plist-get (misete-gt-browser-player-tab player)
                                                    :browser-gt-browser)))
                  (error
                   (user-error "%s: the player in the browser failed: %s; %s"
                               (misete-gt-browser-player-id player)
                               (error-message-string err)
                               (misete-gt-browser-player--hint player))))))
      (misete-gt-browser-player--take player data generation))))

(defun misete-gt-browser-player--poll (player)
  "Read the position and the state of PLAYER's page, without waiting.
After three failed readings in a row the player stops, with a warning."
  (let ((tick (1+ (misete-gt-browser-player--get player :tick))))
    (misete-gt-browser-player--put player :tick tick)
    (when (and (misete-gt-browser-player--get player :live)
               (not (misete-gt-browser-player--get player :polling))
               (or (not (misete-gt-browser-player--get player :paused))
                   (zerop (% tick 4))))
      (let ((generation (misete-gt-browser-player--get player :generation)))
        (misete-gt-browser-player--put player :polling t)
        (browser-gt-request-async
         "EVAL_IN_ACTIVE_TAB" (misete-gt-browser-player--payload player "state")
         (lambda (response)
           (misete-gt-browser-player--put player :polling nil)
           (condition-case err
               (progn
                 (misete-gt-browser-player--take
                  player (misete-gt-browser-player--parse response) generation)
                 (misete-gt-browser-player--put player :failures 0))
             (error
              (let ((failures (1+ (misete-gt-browser-player--get player :failures))))
                (misete-gt-browser-player--put player :failures failures)
                (when (>= failures 3)
                  (misete-gt-browser--warn "%s: lost the player in the browser (%s); \
it is stopped, and the next play key looks for the tab again; %s"
                                           (misete-gt-browser-player-id player)
                                           (error-message-string err)
                                           (misete-gt-browser-player--hint player))
                  (misete-gt-browser-player--stop-polling player))))))
         (plist-get (misete-gt-browser-player-tab player) :browser-gt-browser))))))

(defun misete-gt-browser-player--stop-polling (player)
  "Stop reading PLAYER's page, and mark it as not live."
  (when-let* ((timer (misete-gt-browser-player--get player :timer)))
    (cancel-timer timer))
  (misete-gt-browser-player--put player :timer nil)
  (misete-gt-browser-player--put player :live nil))

(defun misete-gt-browser-video-tab (id)
  "Return the browser tab showing the browser video ID, or nil.
The tab of the active window first, if several show it."
  (let* ((record (misete-gt-read-source id))
         (site (misete-gt-browser-site-named (alist-get 'site record)))
         (tabs (seq-filter (lambda (tab)
                             (let ((url (or (plist-get tab :url) "")))
                               (and (string-match-p (plist-get site :match) url)
                                    (equal (misete-gt-browser-video-id site url)
                                           (alist-get 'site-id record)))))
                           (browser-gt-browser-tabs))))
    (or (seq-find (lambda (tab) (plist-get tab :active)) tabs)
        (car tabs))))

(defun misete-gt-browser-player-start (id)
  "Return a player for the browser video ID, in the tab showing it.
The open tabs are searched for its page; if none shows it, the user is
asked whether to open it, and the command must be given again once it
has loaded."
  (unless (or (fboundp 'browser-gt-request) (require 'browser-gt nil t))
    (user-error "Videos in the browser need browser-gt"))
  (let* ((record (misete-gt-read-source id))
         (site (or (misete-gt-browser-site-named (alist-get 'site record))
                   (user-error "%s: misete-gt has no site named %s"
                               id (alist-get 'site record))))
         (tab (or (misete-gt-browser-video-tab id)
                  (let ((url (alist-get 'url record)))
                    (if (y-or-n-p (format "%s is not open in the browser; open %s? " id url))
                        (progn (browser-gt-request "OPEN_TAB" (list :url url))
                               (user-error "Opened %s; play again once the video has loaded"
                                           url))
                      (user-error "Open %s in the browser to play %s" url id)))))
         (player (misete-gt-browser-player--make :tab tab :site site :id id)))
    (misete-gt-browser-player--run player "state")
    (misete-gt-browser-player--put
     player :timer (run-at-time misete-gt-browser-poll-seconds misete-gt-browser-poll-seconds
                                #'misete-gt-browser-player--poll player))
    player))

(defun misete-gt-browser-player--ms (seconds)
  "Return SECONDS as whole milliseconds."
  (round (* 1000 seconds)))

(cl-defmethod misete-gt-player-live-p ((player misete-gt-browser-player))
  "Return non-nil if PLAYER's tab still answers."
  (misete-gt-browser-player--get player :live))

(cl-defmethod misete-gt-player-quit ((player misete-gt-browser-player))
  "Pause PLAYER's video and stop reading its page."
  (when (misete-gt-browser-player--get player :live)
    (ignore-errors (misete-gt-browser-player--run player "pause")))
  (misete-gt-browser-player--stop-polling player))

(cl-defmethod misete-gt-player-play ((player misete-gt-browser-player) start end
                                     &optional on-stop)
  "Play PLAYER's video from START to END; the page stops it at END.
ON-STOP is as in `misete-gt-player-play'."
  (misete-gt-browser-player--end-range player)
  (misete-gt-browser-player--put player :on-stop on-stop)
  (misete-gt-browser-player--run player "play-range"
                                 `((start . ,(misete-gt-browser-player--ms start))
                                   (end . ,(misete-gt-browser-player--ms end)))))

(cl-defmethod misete-gt-player-stop ((player misete-gt-browser-player))
  "Pause PLAYER's video, and end its range."
  (misete-gt-browser-player--run player "pause")
  (misete-gt-browser-player--end-range player))

(cl-defmethod misete-gt-player-play-from ((player misete-gt-browser-player) start)
  "Play PLAYER's video from START."
  (misete-gt-browser-player--end-range player)
  (misete-gt-browser-player--run player "play-from"
                                 `((start . ,(misete-gt-browser-player--ms start)))))

(cl-defmethod misete-gt-player-resume ((player misete-gt-browser-player))
  "Resume PLAYER's video."
  (misete-gt-browser-player--end-range player)
  (misete-gt-browser-player--run player "resume"))

(cl-defmethod misete-gt-player-paused-p ((player misete-gt-browser-player))
  "Return non-nil if PLAYER's video is paused, as last read."
  (misete-gt-browser-player--get player :paused))

(cl-defmethod misete-gt-player-position ((player misete-gt-browser-player))
  "Return the position of PLAYER's video, read from its page now."
  (misete-gt-browser-player--run player "state")
  (misete-gt-browser-player--get player :position))

(cl-defmethod misete-gt-player-set-on-position ((player misete-gt-browser-player) function)
  "Call FUNCTION with each position read from PLAYER's page."
  (misete-gt-browser-player--put player :on-position function))

(provide 'misete-gt-browser)

;;; misete-gt-browser.el ends here
