;;; elfeed.el --- Elfeed reads the golden feeds  -*- lexical-binding: t; coding: utf-8 -*-

;; Run by `nix flake check'. The cabal tests compare the same golden feeds with
;; what `Siphon.Render' writes. What to expect comes from the Reddit fixtures.
;; Only `siphon-test-over-http' needs a running siphon.

(require 'cl-lib)
(require 'elfeed)
(require 'elfeed-curl)
(require 'ert)
(require 'json)

(defconst siphon-test-directory (file-name-directory (or load-file-name buffer-file-name)))

(defconst siphon-test-url "http://localhost:9999/?subreddit=emacs&threshold=60&view=rss")

(defconst siphon-test-feeds
  '(("bodies"
     ("text") ("text-empty")
     ("article" :suffix " (example.com)")
     ("image" :suffix " (i.redd.it)")
     ("gallery-small" :suffix " (Gallery)")
     ("gallery-large" :suffix " (Gallery)")
     ("video" :suffix " (Video)")
     ("video-external" :suffix " (example.com)")
     ("crosspost" :suffix " (example.com)")
     ("crosspost-gallery" :suffix " (Gallery)")
     ("nsfw" :suffix " [NSFW]"))
    ("odd-characters"
     ("non-ascii-permalink"
      :suffix " (example.com)"
      :guid "https://www.reddit.com/r/worldnews/comments/limi5di/éw0zebcio6je4h8e58fmyzbjfnlsyb4rg1totu279r663z/"
      :comments "https://www.reddit.com/r/worldnews/comments/limi5di/%C3%A9w0zebcio6je4h8e58fmyzbjfnlsyb4rg1totu279r663z/")
     ("odd-characters"
      ;; Elfeed itself turns the no-break space into a space.
      :title "Tom &amp; Jerry & <b>\"x\"</b> ]]> 'q' “fancy” — 日本語 🎉 e\u0301\u200b\u2028 100% nsfw (example.com)"
      :link "https://example.com/a%20b/%C3%BC%2F%C3%A9?q=1+2&r%5B%5D=%3C%E2%80%9C100%25%E2%80%9D%3E&flag#%C3%A9%232"
      :guid "https://www.reddit.com/r/worldnews/comments/oddch01/日本語_100%_é/"
      :comments "https://www.reddit.com/r/worldnews/comments/oddch01/%E6%97%A5%E6%9C%AC%E8%AA%9E_100%25_%C3%A9/")))
  "The fixtures in each golden feed, and what differs from the fixture.")

(defun siphon-test-post (fixture)
  "The post in the file FIXTURE, as an alist."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8))
      (insert-file-contents (format "%sfixtures/posts/%s.json" siphon-test-directory fixture)))
    (alist-get 'data (json-parse-buffer :object-type 'alist))))

(defun siphon-test-expected (spec)
  "ID, title, link, date and comments of the entry for SPEC."
  (cl-destructuring-bind (fixture &key suffix title link guid comments) spec
    (let* ((post (siphon-test-post fixture))
           (permalink (concat "https://www.reddit.com" (alist-get 'permalink post))))
      (list (cons "localhost" (or guid permalink))
            (or title (concat (string-trim (alist-get 'title post)) suffix))
            (or link (alist-get 'url post))
            (alist-get 'created_utc post)
            (or comments permalink)))))

(defun siphon-test-upvote-feed (fixtures)
  "The posts in FIXTURES as Upvote RSS writes them."
  (concat
   "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<rss version=\"2.0\"><channel><title>/r/emacs</title>"
   (mapconcat
    (lambda (fixture)
      (let* ((post (siphon-test-post fixture))
             (permalink (concat "https://www.reddit.com" (alist-get 'permalink post))))
        (format "<item><link>https://example.org/</link><title>Old title</title><guid isPermaLink=\"true\">%s</guid><comments>%s</comments><description><![CDATA[Old text]]></description></item>"
                permalink permalink)))
    fixtures "")
   "</channel></rss>"))

(defun siphon-test-fetch (content)
  "Let elfeed fetch CONTENT, the bytes of a feed, from `siphon-test-url'."
  (let* ((elfeed-fetch-functions
          (list (lambda (_url callback)
                  (with-temp-buffer
                    ;; As after a download with curl.
                    (set-buffer-multibyte nil)
                    (insert content)
                    (setq elfeed-curl-headers nil)
                    (elfeed-curl--decode)
                    (goto-char (point-min))
                    (funcall callback :parse))
                  t)))
         (failure nil)
         (elfeed-parse-error-hook (list (lambda (_url err) (setq failure err)))))
    (elfeed-update-feed siphon-test-url)
    (should-not failure)))

(defun siphon-test-golden (name)
  "The bytes of the golden feed NAME."
  (elfeed-slurp (format "%sgolden/feeds/%s.xml" siphon-test-directory name) t))

(defun siphon-test-entries ()
  "All entries in the database."
  (hash-table-values elfeed-db-entries))

(defmacro siphon-test-with-each-feed (name specs &rest body)
  "Run BODY with an empty database for each feed NAME with SPECS and each parser."
  (declare (indent 2))
  `(progn
     ;; The default if it is there. Otherwise elfeed would use its fallback twice.
     (should (libxml-available-p))
     (dolist (elfeed-use-libxml '(t nil))
       (pcase-dolist (`(,,name . ,,specs) siphon-test-feeds)
         (ert-info ((format "feed %s, libxml %s" ,name elfeed-use-libxml))
           (let ((elfeed-db-directory (make-temp-file "elfeed" t))
                 (elfeed-db nil)
                 (elfeed-db-feeds nil)
                 (elfeed-db-entries nil)
                 (elfeed-db-index nil))
             (elfeed-db-load)
             ,@body))))))

(ert-deftest siphon-test-entries-match-the-posts ()
  (siphon-test-with-each-feed name specs
    (let* ((entries nil)
           (elfeed-new-entry-parse-hook
            (list (lambda (_type xml entry)
                    (push (list (elfeed-entry-id entry)
                                (elfeed-entry-title entry)
                                (elfeed-entry-link entry)
                                (elfeed-entry-date entry)
                                ;; Like the hook for `pref-comment' in emacs-config.el.
                                (xml-query '(comments *) xml))
                          entries)))))
      (siphon-test-fetch (siphon-test-golden name))
      (should (equal (nreverse entries) (mapcar #'siphon-test-expected specs)))
      (should (equal (elfeed-feed-title (elfeed-db-get-feed siphon-test-url)) "/r/emacs")))))

(ert-deftest siphon-test-content-is-complete ()
  (siphon-test-with-each-feed name specs
    (siphon-test-fetch (siphon-test-golden name))
    (dolist (entry (siphon-test-entries))
      (should (string-match-p "\\`<p>Score: [0-9]+ · <a href=\"https://[^\"]+\">Comments: [0-9]+</a></p>"
                              (elfeed-deref (elfeed-entry-content entry)))))))

(ert-deftest siphon-test-entries-from-upvote-are-recognised ()
  (siphon-test-with-each-feed name specs
    (siphon-test-fetch (encode-coding-string (siphon-test-upvote-feed (mapcar #'car specs)) 'utf-8))
    (let ((ids (mapcar #'elfeed-entry-id (siphon-test-entries)))
          (new nil))
      (should (equal (length ids) (length specs)))
      (elfeed-untag (siphon-test-entries) 'unread)
      (let ((elfeed-new-entry-hook (list (lambda (entry) (push entry new)))))
        (siphon-test-fetch (siphon-test-golden name)))
      (should-not new)
      (should (equal (mapcar #'elfeed-entry-id (siphon-test-entries)) ids))
      (dolist (entry (siphon-test-entries))
        (should-not (elfeed-tagged-p 'unread entry))
        (should-not (equal (elfeed-entry-title entry) "Old title"))))))

(ert-deftest siphon-test-over-http ()
  "Fetch a feed from a running siphon, see daemon.sh."
  (skip-unless (getenv "SIPHON_TEST_URL"))
  (let* ((elfeed-db-directory (make-temp-file "elfeed" t))
         (elfeed-use-curl t)
         (url (getenv "SIPHON_TEST_URL"))
         (elfeed-feeds (list url))
         (failure nil)
         (elfeed-http-error-hook (list (lambda (_url status) (setq failure status))))
         (elfeed-parse-error-hook (list (lambda (_url err) (setq failure err)))))
    (elfeed-db-load)
    (elfeed-update-feed url)
    (with-timeout (20 (ert-fail "no answer"))
      (while (> (elfeed-queue-count-total) 0)
        (accept-process-output nil 0.05)))
    (should-not failure)
    (should (equal (elfeed-feed-title (elfeed-db-get-feed url)) "/r/emacs"))
    ;; The posts in hot.json with at least 60% of the average score.
    (should (equal (length (siphon-test-entries)) 7))
    (dolist (entry (siphon-test-entries))
      (should (string-prefix-p "https://www.reddit.com/r/haskell/comments/" (cdr (elfeed-entry-id entry)))))))

;;; elfeed.el ends here
