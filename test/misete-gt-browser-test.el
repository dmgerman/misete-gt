;;; misete-gt-browser-test.el --- Tests for misete-gt-browser  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Videos added from the browser.  browser-gt and the network are
;; stubbed: the active tab is a literal plist, the observer's callback
;; is called by the test, and `url-retrieve' answers with a fixture.

;;; Code:

(require 'misete-gt-test-helpers)

(defconst misete-gt-test-netflix-url
  "https://www.netflix.com/watch/70171896?trackId=14277281&tctx=0"
  "The URL of a Netflix episode, as the tab shows it.")

(defconst misete-gt-test-prime-url
  "https://www.primevideo.com/region/na/detail/0K2F2PZZT2DB06222E8GRS9LZI?ref_=atv_br_def"
  "The URL of a Prime Video movie, as the tab shows it while it plays.")

(defvar misete-gt-test-tab-url misete-gt-test-netflix-url
  "The URL of the stubbed browser's active tab.")

(defvar misete-gt-test-prime-page
  "{\"show\":\"テスト映画\",\"episodeTitle\":null,\"duration\":6269}"
  "What Prime Video's metadata script answers in the stubbed page.")

(defvar misete-gt-test-netflix-page
  "{\"show\":\"テスト番組\",\"type\":\"show\",\"season\":2,\"episode\":3,\
\"episodeTitle\":\"第3話「始まり」\",\"duration\":1367}"
  "What the metadata script answers in the stubbed page.")

(defvar misete-gt-test-netflix-track
  "{\"none\":false,\"language\":\"ja\",\"name\":\"日本語\"}"
  "What the track script answers in the stubbed page.")

(defvar misete-gt-test-reload-reply nil
  "What the stubbed browser answers to RELOAD_TAB.")

(defun misete-gt-test--observer-callback (events)
  "Return the callback of the observer in EVENTS."
  (nth 2 (seq-find (lambda (e) (eq (car e) 'observe)) events)))

(defun misete-gt-test--http-response (file)
  "Return an HTTP response whose body is the contents of the fixture FILE."
  (concat "HTTP/1.1 200 OK\r\nContent-Type: text/xml\r\n\r\n"
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents-literally (misete-gt-test-fixture file))
            (buffer-string))))

(defmacro misete-gt-test-with-browser (events &rest body)
  "Run BODY with browser-gt and `url-retrieve' stubbed.
The variable EVENTS collects (FUNCTION ARGS...) for every observe and
unobserve call; the observer's callback is kept as `callback' in it."
  (declare (indent 1) (debug t))
  `(cl-letf (((symbol-function 'browser-gt-request)
              (lambda (name &optional payload &rest _)
                (pcase name
                  ("GET_ACTIVE_TAB"
                   (list (list :id 42 :url misete-gt-test-tab-url :title "Netflix")))
                  ("EVAL_IN_ACTIVE_TAB"
                   (should (equal (plist-get payload :world) "MAIN"))
                   (list :result
                         (list (list :result
                                     (cond
                                      ((string-search "Prime Video: " (plist-get payload :code))
                                       misete-gt-test-prime-page)
                                      ((string-search "getTimedTextTrack" (plist-get payload :code))
                                       misete-gt-test-netflix-track)
                                      (t
                                       (should (string-search "(\"70171896\")"
                                                              (plist-get payload :code)))
                                       misete-gt-test-netflix-page))))))
                  ("RELOAD_TAB"
                   (push (list 'reload (plist-get payload :id)) ,events)
                   misete-gt-test-reload-reply))))
             ((symbol-function 'browser-gt-observe-requests)
              (lambda (filter callback &rest _)
                (push (list 'observe filter callback) ,events)
                "observer-1"))
             ((symbol-function 'browser-gt-unobserve-requests)
              (lambda (id &rest _) (push (list 'unobserve id) ,events)))
             ;; A prompt nobody answers would wait for input forever.
             ((symbol-function 'y-or-n-p)
              (lambda (prompt) (error "Unexpected prompt: %s" prompt)))
             ((symbol-function 'run-at-time)
              (lambda (_time _repeat function &rest args)
                (push (list 'timer function args) ,events)
                nil))
             ((symbol-function 'url-retrieve)
              (lambda (url callback &optional cbargs &rest _)
                (with-current-buffer (generate-new-buffer " *http*")
                  (set-buffer-multibyte nil)
                  (insert (cond
                           ((string-search "garbage" url)
                            "HTTP/1.1 200 OK\r\n\r\n<manifest/>")
                           ;; Prime Video's files say xml:lang="jp".
                           ((string-search ".ttml2" url)
                            (string-replace "xml:lang=\"ja\"" "xml:lang=\"jp\""
                                            (misete-gt-test--http-response "subtitles.ttml")))
                           (t
                            (misete-gt-test--http-response "subtitles.ttml"))))
                  (apply callback nil cbargs)))))
     ,@body))

(defmacro misete-gt-test-with-warnings (warnings &rest body)
  "Run BODY collecting the texts of `display-warning' in the variable WARNINGS."
  (declare (indent 1) (debug t))
  `(cl-letf (((symbol-function 'display-warning)
              (lambda (_type text &rest _) (push text ,warnings))))
     ,@body))

(ert-deftest misete-gt-test-browser-sites ()
  "A Netflix episode URL has a site and an id; other URLs have none."
  (let ((site (misete-gt-browser-site misete-gt-test-netflix-url)))
    (should (equal (plist-get site :name) "netflix"))
    (should (equal (misete-gt-browser-id site misete-gt-test-netflix-url) "netflix-70171896"))
    (should (misete-gt-browser-site "https://www.netflix.com/jp/watch/123"))
    (should-not (misete-gt-browser-site "https://www.netflix.com/browse"))
    (should-not (misete-gt-browser-site "https://example.com/watch/123"))))

(ert-deftest misete-gt-test-browser-add ()
  "Adding the tab writes a browser entry and observes the tab's subtitle requests."
  (misete-gt-test-with-library
    (let ((events nil))
      (misete-gt-test-with-browser events
        (should (equal (misete-gt-add-netflix-browser-tab "デスノート 1") "netflix-70171896"))
        (let ((record (misete-gt-read-source "netflix-70171896"))
              (filter (nth 1 (seq-find (lambda (e) (eq (car e) 'observe)) events))))
          (should (equal (alist-get 'kind record) "browser"))
          (should (equal (alist-get 'site record) "netflix"))
          (should (equal (alist-get 'url record) "https://www.netflix.com/watch/70171896"))
          (should (equal (alist-get 'title record) "デスノート 1"))
          (should-not (alist-get 'video record))
          (should (misete-gt-browser-video-p "netflix-70171896"))
          (should (equal (plist-get filter :tabId) 42))
          (should (equal (plist-get filter :urls) '("https://*.nflxvideo.net/*"))))))))

(ert-deftest misete-gt-test-browser-capture ()
  "Japanese subtitles reported by the observer are fetched, kept and read."
  (misete-gt-test-with-library
    (let ((events nil))
      (misete-gt-test-with-browser events
        (misete-gt-add-netflix-browser-tab "テスト")
        (funcall (misete-gt-test--observer-callback events)
                 '(:observer "observer-1" :statusCode 200
                   :url "https://ipv4-c001.oca.nflxvideo.net/?o=1&v=5&e=1"))
        (should (equal (car events) '(unobserve "observer-1")))
        (let ((entry (car (alist-get 'subtitles (misete-gt-read-source "netflix-70171896")))))
          (should (equal (alist-get 'file entry) "netflix-70171896.ja.ttml"))
          (should (equal (alist-get 'language entry) "ja")))
        (should (equal (misete-gt-video-subtitle-file "netflix-70171896")
                       (expand-file-name "netflix-70171896.ja.ttml"
                                         (misete-gt-video-directory "netflix-70171896"))))
        ;; The entry opens in the reader, from its subtitles.
        (let ((misete-gt-use-yomikun nil)
              (buffer (misete-gt-open "netflix-70171896")))
          (unwind-protect
              (with-current-buffer buffer
                (should misete-gt-reader--cue-timed)
                (should (string-search "（先生）山田さん" (buffer-string))))
            (kill-buffer buffer)))))))

(ert-deftest misete-gt-test-browser-capture-other-language ()
  "Subtitles in another language are reported, not kept; observing goes on."
  (misete-gt-test-with-library
    (let ((events nil) (warnings nil)
          (misete-gt-subtitle-languages '("en")))
      (misete-gt-test-with-browser events
        (misete-gt-test-with-warnings warnings
          (misete-gt-add-netflix-browser-tab "テスト")
          (funcall (misete-gt-test--observer-callback events)
                   '(:observer "observer-1" :statusCode 200 :url "https://x.nflxvideo.net/?a=1"))
          (should-not (assq 'unobserve events))
          (should (string-match-p "subtitles in ja, not in en" (car warnings)))
          (should-not (alist-get 'subtitles (misete-gt-read-source "netflix-70171896"))))))))

(ert-deftest misete-gt-test-browser-capture-unreadable ()
  "A file that is not readable subtitles is reported as a possible site change."
  (misete-gt-test-with-library
    (let ((events nil) (warnings nil))
      (misete-gt-test-with-browser events
        (misete-gt-test-with-warnings warnings
          (misete-gt-add-netflix-browser-tab "テスト")
          (funcall (misete-gt-test--observer-callback events)
                   '(:observer "observer-1" :statusCode 200
                     :url "https://x.nflxvideo.net/garbage?a=1"))
          (should (string-match-p "not subtitles misete-gt can read.*netflix may have changed"
                                  (car warnings)))
          (should-not (alist-get 'subtitles (misete-gt-read-source "netflix-70171896"))))))))

(ert-deftest misete-gt-test-browser-capture-http-error ()
  "A failed subtitle request is reported and logged, without its signature."
  (misete-gt-test-with-library
    (let ((events nil) (warnings nil))
      (misete-gt-test-with-browser events
        (misete-gt-test-with-warnings warnings
          (misete-gt-add-netflix-browser-tab "テスト")
          (funcall (misete-gt-test--observer-callback events)
                   '(:observer "observer-1" :statusCode 403 :contentType "text/xml"
                     :url "https://x.nflxvideo.net/s?sig=SECRET"))
          (should (string-match-p "failed (HTTP 403)" (car warnings)))
          (let ((log (with-temp-buffer
                       (insert-file-contents (misete-gt-browser-capture-log-file "netflix-70171896"))
                       (buffer-string))))
            (should (string-match-p " 403 text/xml - https://x.nflxvideo.net/s$" (string-trim log)))
            (should-not (string-search "SECRET" log))))))))

(ert-deftest misete-gt-test-browser-give-up ()
  "Without subtitles in time, observing stops and the warning says why."
  (misete-gt-test-with-library
    (let ((events nil) (warnings nil)
          (site (misete-gt-browser-site-named "netflix")))
      (misete-gt-test-with-browser events
        (misete-gt-test-with-warnings warnings
          (misete-gt-add-netflix-browser-tab "テスト")
          ;; No request seen: the filter may be out of date.
          (misete-gt-browser--give-up "netflix-70171896" site "observer-1")
          (should (equal (car events) '(unobserve "observer-1")))
          (should (string-match-p "no request matching netflix's subtitle filter" (car warnings)))
          ;; Requests seen but nothing kept: the log is named.
          (misete-gt-browser--log "netflix-70171896"
                                  '(:statusCode 200 :url "https://x.nflxvideo.net/a"))
          (misete-gt-browser--give-up "netflix-70171896" site "observer-1")
          (should (string-match-p "capture.log" (car warnings)))
          ;; Subtitles kept: nothing to do.
          (funcall (misete-gt-test--observer-callback events)
                   '(:observer "observer-1" :statusCode 200 :url "https://x.nflxvideo.net/?a=1"))
          (let ((count (length warnings)))
            (misete-gt-browser--give-up "netflix-70171896" site "observer-1")
            (should (= (length warnings) count))))))))

(ert-deftest misete-gt-test-browser-add-again ()
  "Adding the same video again keeps its subtitles and its date."
  (misete-gt-test-with-library
    (let ((events nil))
      (misete-gt-test-with-browser events
        (misete-gt-add-netflix-browser-tab "テスト")
        (funcall (misete-gt-test--observer-callback events)
                 '(:observer "observer-1" :statusCode 200 :url "https://x.nflxvideo.net/?a=1"))
        (let ((added (alist-get 'added (misete-gt-read-source "netflix-70171896"))))
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
            (misete-gt-add-netflix-browser-tab "新しい題"))
          (let ((record (misete-gt-read-source "netflix-70171896")))
            (should (equal (alist-get 'title record) "新しい題"))
            (should (equal (alist-get 'added record) added))
            (should (equal (length (alist-get 'subtitles record)) 1))))))))

(ert-deftest misete-gt-test-browser-title-from-page ()
  "The default title is read from the page; its titles are kept in the record."
  (misete-gt-test-with-library
    (let ((events nil) (prompted nil))
      (misete-gt-test-with-browser events
        (cl-letf (((symbol-function 'read-string)
                   (lambda (_prompt default &rest _) (setq prompted default) default)))
          (misete-gt-add-netflix-browser-tab)
          (should (equal prompted "テスト番組 S2E3 第3話「始まり」"))
          (let ((record (misete-gt-read-source "netflix-70171896")))
            (should (equal (alist-get 'title record) "テスト番組 S2E3 第3話「始まり」"))
            (should (equal (alist-get 'duration (alist-get 'metadata record)) 1367))
            (should (equal (alist-get 'episode-title (alist-get 'metadata record))
                           "第3話「始まり」"))))))))

(ert-deftest misete-gt-test-browser-title-formats ()
  "A movie's title is its title; an episode's adds S<season>E<episode> and its title."
  (should (equal (misete-gt-browser-title '((show . "映画") (type . "movie"))) "映画"))
  (should (equal (misete-gt-browser-title '((show . "番組") (season . 1) (episode . 2)
                                            (episode-title . "第2話")))
                 "番組 S1E2 第2話"))
  (should-not (misete-gt-browser-title nil)))

(ert-deftest misete-gt-test-browser-title-page-changed ()
  "When the page lacks what the script reads, a warning names it; the tab title is used."
  (misete-gt-test-with-library
    (let ((events nil) (warnings nil) (prompted nil)
          (misete-gt-test-netflix-page "{\"error\":\"videoPlayer.videoMetadata not found\"}"))
      (misete-gt-test-with-browser events
        (misete-gt-test-with-warnings warnings
          (cl-letf (((symbol-function 'read-string)
                     (lambda (_prompt default &rest _) (setq prompted default) default)))
            (misete-gt-add-netflix-browser-tab)
            (should (equal prompted "Netflix"))
            (should (string-match-p "videoMetadata not found.*netflix may have changed its page"
                                    (car warnings)))
            ;; The subtitles are still captured.
            (should (assq 'observe events))))))))

(ert-deftest misete-gt-test-browser-title-page-silent ()
  "A page that answers nothing is reported too."
  (misete-gt-test-with-library
    (let ((events nil) (warnings nil)
          (misete-gt-test-netflix-page nil))
      (misete-gt-test-with-browser events
        (misete-gt-test-with-warnings warnings
          (misete-gt-add-netflix-browser-tab "題")
          (should (string-match-p "did not answer" (car warnings))))))))

(ert-deftest misete-gt-test-browser-open-before-subtitles ()
  "Opening a browser video before its subtitles arrive says how to get them."
  (misete-gt-test-with-library
    (let ((events nil))
      (misete-gt-test-with-browser events
        (misete-gt-add-netflix-browser-tab "題")
        (let ((err (should-error (misete-gt-open "netflix-70171896") :type 'user-error)))
          (should (string-match-p "no subtitles yet: play it in the browser" (cadr err))))))))

(ert-deftest misete-gt-test-browser-reloads ()
  "With Japanese subtitles selected, the tab is reloaded after observing starts."
  (misete-gt-test-with-library
    (let ((events nil))
      (misete-gt-test-with-browser events
        (misete-gt-add-netflix-browser-tab "題")
        ;; Observing starts first, then the reload, then the pausing.
        (should (equal (mapcar #'car (seq-filter (lambda (e) (memq (car e) '(observe reload)))
                                                 (reverse events)))
                       '(observe reload)))
        (should (equal (assq 'reload events) '(reload 42)))
        (should (seq-find (lambda (e) (and (eq (car e) 'timer)
                                           (eq (nth 1 e) #'misete-gt-browser--pause-after-reload)))
                          events))))))

(defun misete-gt-test--pause (states)
  "Run the pausing loop on a site whose pause function answers STATES in turn.
A state that is a string is signalled as an error.  Return the
warnings, the messages and the number of checks."
  (let* ((warnings nil) (messages nil) (checks 0)
         (site (list :name "netflix"
                     :pause (lambda (_tab-id)
                              (let ((state (nth (min checks (1- (length states))) states)))
                                (setq checks (1+ checks))
                                (if (stringp state) (error "%s" state) state))))))
    (misete-gt-test-with-warnings warnings
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (_time _repeat function &rest args) (apply function args)))
                ((symbol-function 'message)
                 (lambda (format-string &rest args)
                   (push (apply #'format format-string args) messages))))
        (misete-gt-browser--pause-after-reload site '(:id 42 :url "https://n/watch/1") 5)))
    (list warnings messages checks)))

(ert-deftest misete-gt-test-browser-pause-when-playing ()
  "The video is paused as soon as it plays, and checking stops."
  (pcase-let ((`(,warnings ,messages ,checks)
               (misete-gt-test--pause '("netflix not found" loading waiting paused))))
    (should-not warnings)
    (should (equal checks 4))
    (should (string-match-p "paused the video" (car messages)))))

(ert-deftest misete-gt-test-browser-pause-never-played ()
  "A video still paused when the time is up (autoplay blocked) is not reported."
  (pcase-let ((`(,warnings ,_ ,checks) (misete-gt-test--pause '(loading waiting))))
    (should-not warnings)
    (should (equal checks 6))))

(ert-deftest misete-gt-test-browser-pause-fails ()
  "A player that never answers is reported with the last error."
  (pcase-let ((`(,warnings ,_ ,_) (misete-gt-test--pause '("player.pause() not found"))))
    (should (string-match-p "Could not pause.*player.pause() not found.*changed its player"
                            (car warnings))))
  (pcase-let ((`(,warnings ,_ ,_) (misete-gt-test--pause '(loading))))
    (should (string-match-p "the player was never ready" (car warnings)))))

(ert-deftest misete-gt-test-browser-no-reload-without-japanese ()
  "With subtitles off or in another language, the user is asked to choose them."
  (dolist (track '("{\"none\":true,\"language\":null,\"name\":\"オフ\"}"
                   "{\"none\":false,\"language\":\"en\",\"name\":\"English\"}"))
    (misete-gt-test-with-library
      (let ((events nil) (messages nil)
            (misete-gt-test-netflix-track track))
        (misete-gt-test-with-browser events
          (cl-letf (((symbol-function 'message)
                     (lambda (format-string &rest args)
                       (push (apply #'format format-string args) messages))))
            (misete-gt-add-netflix-browser-tab "題"))
          (should-not (assq 'reload events))
          (should (string-match-p "choose ja/jpn subtitles in the player" (car messages))))))))

(ert-deftest misete-gt-test-browser-track-unknown ()
  "When the player cannot be read, a warning says so and the tab is reloaded anyway."
  (misete-gt-test-with-library
    (let ((events nil) (warnings nil)
          (misete-gt-test-netflix-track "{\"error\":\"player.getTimedTextTrack() not found\"}"))
      (misete-gt-test-with-browser events
        (misete-gt-test-with-warnings warnings
          (misete-gt-add-netflix-browser-tab "題")
          (should (string-match-p "getTimedTextTrack() not found.*changed its player"
                                  (car warnings)))
          (should (assq 'reload events)))))))

(ert-deftest misete-gt-test-browser-reload-fails ()
  "A reload the browser refuses is reported."
  (misete-gt-test-with-library
    (let ((events nil) (warnings nil)
          (misete-gt-test-reload-reply '(:status "error" :message "No tab with id: 42")))
      (misete-gt-test-with-browser events
        (misete-gt-test-with-warnings warnings
          (misete-gt-add-netflix-browser-tab "題")
          (should (string-match-p "Could not reload .*No tab with id" (car warnings))))))))

(ert-deftest misete-gt-test-browser-add-again-declined ()
  "Declining to add a video again leaves it, its page and its tab alone."
  (misete-gt-test-with-library
    (let ((events nil) (asked nil))
      (misete-gt-test-with-browser events
        (misete-gt-add-netflix-browser-tab "最初の題")
        (let ((record (misete-gt-read-source "netflix-70171896")))
          (setq events nil)
          (cl-letf (((symbol-function 'y-or-n-p)
                     (lambda (prompt) (setq asked prompt) nil)))
            (should-not (misete-gt-add-netflix-browser-tab "別の題")))
          (should (string-match-p "netflix-70171896 (最初の題) is in the library" asked))
          (should (equal (misete-gt-read-source "netflix-70171896") record))
          (should-not events))))))

(ert-deftest misete-gt-test-browser-add-again-keeps-title ()
  "Adding a video again offers its previous title, not the page's."
  (misete-gt-test-with-library
    (let ((events nil) (prompted nil))
      (misete-gt-test-with-browser events
        (misete-gt-add-netflix-browser-tab "私の題")
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                  ((symbol-function 'read-string)
                   (lambda (_prompt default &rest _) (setq prompted default) default)))
          (misete-gt-add-netflix-browser-tab))
        (should (equal prompted "私の題"))))))

(ert-deftest misete-gt-test-prime-site ()
  "Prime Video's detail pages, on primevideo.com or an Amazon store, are a site."
  (let ((site (misete-gt-browser-site misete-gt-test-prime-url)))
    (should (equal (plist-get site :name) "prime"))
    (should (equal (misete-gt-browser-id site misete-gt-test-prime-url)
                   "prime-0K2F2PZZT2DB06222E8GRS9LZI")))
  (should (equal (misete-gt-browser-id (misete-gt-browser-site-named "prime")
                                       "https://www.amazon.co.jp/gp/video/detail/B0CXYZ1234/ref=atv")
                 "prime-B0CXYZ1234"))
  (should-not (misete-gt-browser-site "https://www.primevideo.com/storefront")))

(ert-deftest misete-gt-test-prime-language ()
  "Prime Video's language code jp is taken as ja."
  (let ((site (misete-gt-browser-site-named "prime"))
        (text (string-replace "xml:lang=\"ja\"" "xml:lang=\"jp\""
                              (with-temp-buffer
                                (insert-file-contents (misete-gt-test-fixture "subtitles.ttml"))
                                (buffer-string)))))
    (should (equal (car (misete-gt-browser-check-subtitles text site)) 'ok))
    (should (equal (cadr (misete-gt-browser-check-subtitles text site)) "ja"))
    ;; Netflix has no such code: jp stays another language there.
    (should (equal (misete-gt-browser-check-subtitles text (misete-gt-browser-site-named "netflix"))
                   '(language "jp")))))

(ert-deftest misete-gt-test-prime-add-and-capture ()
  "A Prime Video movie is added without a reload; its subtitles are kept as ja."
  (misete-gt-test-with-library
    (let ((events nil) (messages nil) (prompted nil)
          (misete-gt-test-tab-url misete-gt-test-prime-url))
      (misete-gt-test-with-browser events
        (cl-letf (((symbol-function 'read-string)
                   (lambda (_prompt default &rest _) (setq prompted default) default))
                  ((symbol-function 'message)
                   (lambda (format-string &rest args)
                     (push (apply #'format format-string args) messages))))
          (should (equal (misete-gt-add-prime-browser-tab) "prime-0K2F2PZZT2DB06222E8GRS9LZI")))
        (should (equal prompted "テスト映画"))
        (should-not (assq 'reload events))
        (should (string-match-p "start the video with ja/jpn subtitles on, or turn them off and on"
                                (car messages)))
        (let ((filter (nth 1 (assq 'observe events)))
              (record (misete-gt-read-source "prime-0K2F2PZZT2DB06222E8GRS9LZI")))
          (should (equal (plist-get filter :urls) '("https://cf-timedtext.aux.pv-cdn.net/*")))
          (should (equal (plist-get filter :tabId) 42))
          (should (equal (alist-get 'site record) "prime"))
          (should (equal (alist-get 'url record)
                         "https://www.primevideo.com/detail/0K2F2PZZT2DB06222E8GRS9LZI"))
          (should (equal (alist-get 'duration (alist-get 'metadata record)) 6269)))
        (funcall (misete-gt-test--observer-callback events)
                 '(:observer "observer-1" :statusCode 200
                   :url "https://cf-timedtext.aux.pv-cdn.net/b52d/ab6e/x/692b.ttml2"))
        (let ((entry (car (alist-get 'subtitles
                                     (misete-gt-read-source "prime-0K2F2PZZT2DB06222E8GRS9LZI")))))
          (should (equal (alist-get 'file entry) "prime-0K2F2PZZT2DB06222E8GRS9LZI.ja.ttml"))
          (should (equal (alist-get 'language entry) "ja")))
        (should (equal (car events) '(unobserve "observer-1")))))))

(ert-deftest misete-gt-test-prime-title-missing ()
  "A Prime Video page without a title is reported, and the tab's title is the default."
  (misete-gt-test-with-library
    (let ((events nil) (warnings nil) (prompted nil)
          (misete-gt-test-tab-url misete-gt-test-prime-url)
          (misete-gt-test-prime-page "{\"error\":\"no title: the page title (\\\"x\\\") does not start with \\\"Prime Video: \\\", and the player shows none\"}"))
      (misete-gt-test-with-browser events
        (misete-gt-test-with-warnings warnings
          (cl-letf (((symbol-function 'read-string)
                     (lambda (_prompt default &rest _) (setq prompted default) default)))
            (misete-gt-add-prime-browser-tab)
            (should (equal prompted "Netflix"))
            (should (string-match-p "no title.*prime may have changed its page" (car warnings)))))))))

(ert-deftest misete-gt-test-browser-add-without-subtitles ()
  "With a prefix argument, a video is added without waiting for its subtitles."
  (misete-gt-test-with-library
    (let ((events nil) (messages nil)
          (misete-gt-test-tab-url misete-gt-test-prime-url))
      (misete-gt-test-with-browser events
        (cl-letf (((symbol-function 'message)
                   (lambda (format-string &rest args)
                     (push (apply #'format format-string args) messages))))
          (should (equal (misete-gt-add-prime-browser-tab "攻殻機動隊" t)
                         "prime-0K2F2PZZT2DB06222E8GRS9LZI")))
        (should-not (assq 'observe events))
        (should-not (assq 'reload events))
        (should (string-match-p "without waiting for its subtitles.*misete-gt-add-subtitles"
                                (car messages)))
        (let ((err (should-error (misete-gt-open "prime-0K2F2PZZT2DB06222E8GRS9LZI")
                                 :type 'user-error)))
          (should (string-match-p "add a subtitle file" (cadr err))))))))

(ert-deftest misete-gt-test-browser-not-a-site ()
  "A tab misete-gt has no site for is refused."
  (misete-gt-test-with-library
    (cl-letf (((symbol-function 'browser-gt-request)
               (lambda (&rest _) (list (list :id 1 :url "https://example.com/v" :title "x")))))
      (should-error (misete-gt-add-netflix-browser-tab "x") :type 'user-error))))

(ert-deftest misete-gt-test-browser-no-transcribe ()
  "A browser video cannot be transcribed: it has no video file."
  (misete-gt-test-with-library
    (let ((events nil)
          (misete-gt-crispasr-model "/nonexistent"))
      (misete-gt-test-with-browser events
        (misete-gt-add-netflix-browser-tab "テスト")
        (should-error (misete-gt-transcribe "netflix-70171896") :type 'user-error)))))

(provide 'misete-gt-browser-test)

;;; misete-gt-browser-test.el ends here
