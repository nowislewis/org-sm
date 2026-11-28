;;; org-sm-webcapture-test.el --- Browser bookmarklet capture tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'seq)
(require 'cl-lib)
(require 'url)
;; Load sources explicitly: local .elc files can lag during development.
(let ((root (file-name-directory (or load-file-name buffer-file-name))))
  (load-file (expand-file-name "../org-sm.el" root))
  (load-file (expand-file-name "../org-sm-web.el" root))
  (load-file (expand-file-name "../org-sm-import.el" root))
  (load-file (expand-file-name "../org-sm-webcapture.el" root)))

(ert-deftest org-sm-webcapture-test-bookmarklet-embeds-token-and-post-form ()
  (let ((org-sm-web--capture-token "tok")
        (httpd-port 8842)
        (kill-ring nil))
    (org-sm-webcapture-bookmarklet)
    (let ((js (current-kill 0 t)))
      (should (string-prefix-p "javascript:" js))
      (should (string-match-p "POST" js))
      (should (string-match-p ":8842/capture" js))
      (should (string-match-p "tok" js))
      ;; The selection must travel in the body, not the query string.
      (should (string-match-p "name=k" js))
      (should (string-match-p "getSelection" js))
      ;; No selection falls back to the clipboard, sent as `clip' so the
      ;; server asks before saving it.
      (should (string-match-p "clipboard.readText" js))
      (should (string-match-p "'clip'" js))
      ;; Every click reuses one named popup window instead of a new tab.
      (should (string-match-p "window.open('','org-sm'" js))
      (should (string-match-p "f.target='org-sm'" js)))))

(ert-deftest org-sm-webcapture-test-pad-url-carries-token ()
  (let ((org-sm-web--capture-token "tok")
        (org-sm-web-bind "127.0.0.1")
        (httpd-port 8842)
        (kill-ring nil))
    (org-sm-webcapture-pad-url)
    (should (equal (current-kill 0 t) "http://127.0.0.1:8842/capture?t=tok"))))

;;;; ---- Over HTTP: the servlet as browsers see it ----------------------------

(defmacro org-sm-webcapture-test--served (&rest body)
  "Run BODY against a live capture server writing into a temporary inbox.
Binds `inbox' to the inbox file, which BODY can read to see what reached disk."
  (declare (indent 0))
  `(let* ((dir (make-temp-file "org-sm-http-" t))
          (inbox (expand-file-name "inbox.org" dir))
          (org-sm-directory dir)
          (org-sm-capture-file inbox)
          (org-sm-import-priority ?C)
          (org-sm-web--capture-token "tok")
          (httpd-host "127.0.0.1")
          (httpd-port (+ 20000 (random 20000)))
          (httpd-log-file nil))
     (unwind-protect
         (progn (httpd-start) ,@body)
       (httpd-stop)
       (ignore-errors (delete-directory dir t)))))

(defun org-sm-webcapture-test--http (method fields &optional token)
  "Send METHOD to `/capture' with form FIELDS; return (STATUS . HTML).
TOKEN defaults to the one the server expects.  A raw socket, not url.el,
which would prompt for credentials on a 401."
  (let* ((data (if fields (url-build-query-string fields) ""))
         (buffer (generate-new-buffer " *capture-reply*"))
         (proc (make-network-process
                :name "capture-test" :buffer buffer :host "127.0.0.1"
                :service httpd-port :coding 'binary)))
    (unwind-protect
        (progn
          (process-send-string
           proc (format (concat "%s /capture?t=%s HTTP/1.1\r\nHost: 127.0.0.1:%d\r\n"
                                "Connection: close\r\nContent-Type: "
                                "application/x-www-form-urlencoded\r\n"
                                "Content-Length: %d\r\n\r\n%s")
                        method (or token "tok") httpd-port (length data) data))
          (with-timeout (10 (error "No reply from the capture server"))
            (while (process-live-p proc) (accept-process-output proc 0.05)))
          (with-current-buffer buffer
            (goto-char (point-min))
            (looking-at "HTTP/1\\.[01] \\([0-9]+\\)")
            (let ((status (string-to-number (match-string 1))))
              (re-search-forward "\r\n\r\n")
              (cons status (decode-coding-string
                            (buffer-substring-no-properties (point) (point-max))
                            'utf-8)))))
      (kill-buffer buffer))))

(defun org-sm-webcapture-test--inbox (file)
  "Return FILE's on-disk contents, or \"\" when it does not exist.
Asserting on disk rather than on a buffer catches a card never saved."
  (if (file-exists-p file)
      (with-temp-buffer (insert-file-contents file) (buffer-string))
    ""))

(ert-deftest org-sm-webcapture-test-http-selection-is-saved-silently ()
  (org-sm-webcapture-test--served
    (let ((reply (org-sm-webcapture-test--http
                  "POST" '(("body" "选中的一段话")
                           ("url" "https://example.com/a?utm_source=x")
                           ("title" "标题")))))
      (should (= (car reply) 200))
      (should (string-match-p "已存入" (cdr reply)))
      ;; The popup closes itself once the card is safe.
      (should (string-match-p "window.close" (cdr reply))))
    (let ((saved (org-sm-webcapture-test--inbox inbox)))
      (should (string-match-p "选中的一段话" saved))
      (should (string-match-p ":SOURCE:.*example\\.com/a\\]\\[标题" saved))
      (should-not (string-match-p "utm_source" saved)))
    ;; No Emacs-side draft: confirmation lives in the browser now.
    (should-not (get-buffer "*org-sm capture*"))))

(ert-deftest org-sm-webcapture-test-http-clipboard-asks-before-saving ()
  (org-sm-webcapture-test--served
    (let ((reply (org-sm-webcapture-test--http
                  "POST" '(("body" "") ("clip" "剪贴板里的<话>")
                           ("url" "https://example.com/p.pdf?utm_source=x")
                           ("title" "某篇 PDF")))))
      (should (= (car reply) 200))
      ;; Prefilled, escaped, and labelled as clipboard text awaiting a decision.
      (should (string-match-p "<textarea[^>]*>剪贴板里的&lt;话&gt;</textarea>"
                              (cdr reply)))
      (should (string-match-p "剪贴板" (cdr reply)))
      (should (string-match-p "value='https://example.com/p.pdf'" (cdr reply)))
      (should (string-match-p "value='某篇 PDF'" (cdr reply)))
      (should-not (string-match-p "window.close" (cdr reply))))
    ;; Clipboard text may be stale, so nothing is written until confirmed.
    (should (equal (org-sm-webcapture-test--inbox inbox) ""))))

(ert-deftest org-sm-webcapture-test-http-unreadable-clipboard-shows-empty-pad ()
  ;; A denied or empty clipboard read still leaves a working pad to paste into.
  (org-sm-webcapture-test--served
    (let ((reply (org-sm-webcapture-test--http
                  "POST" '(("body" "") ("clip" "") ("url" "https://e.com/x")))))
      (should (= (car reply) 200))
      (should (string-match-p "<textarea[^>]*></textarea>" (cdr reply)))
      (should (string-search "Ctrl+V" (cdr reply)))
      (should (string-match-p "value='https://e.com/x'" (cdr reply))))
    (should (equal (org-sm-webcapture-test--inbox inbox) ""))))

(ert-deftest org-sm-webcapture-test-http-get-serves-pad ()
  ;; The pad can be pinned in a sidebar and opened without a bookmarklet.
  (org-sm-webcapture-test--served
    (let ((reply (org-sm-webcapture-test--http "GET" nil)))
      (should (= (car reply) 200))
      (should (string-match-p "<form method=post[^>]*action='/capture\\?t=tok'"
                              (cdr reply)))
      (should (string-match-p "<textarea" (cdr reply))))))

(ert-deftest org-sm-webcapture-test-http-wrong-token-is-401 ()
  (org-sm-webcapture-test--served
    (let ((reply (org-sm-webcapture-test--http "POST" '(("body" "x")) "bad")))
      (should (= (car reply) 401)))
    (should (equal (org-sm-webcapture-test--inbox inbox) ""))))

(ert-deftest org-sm-webcapture-test-http-failure-keeps-pasted-text ()
  ;; Whatever goes wrong in Emacs, the user must not have to copy again.
  (org-sm-webcapture-test--served
    (cl-letf (((symbol-function 'org-sm-capture-card)
               (lambda (&rest _) (error "Disk full"))))
      (let ((reply (org-sm-webcapture-test--http "POST" '(("body" "要保留的文字")))))
        (should (= (car reply) 500))
        (should (string-match-p "<textarea[^>]*>要保留的文字</textarea>"
                                (cdr reply)))
        (should-not (string-match-p "window.close" (cdr reply)))))))

(ert-deftest org-sm-webcapture-test-bookmarklet-generates-and-persists-token ()
  ;; A bookmark must survive restarts, so the token is created once and reused.
  (let* ((dir (make-temp-file "org-sm-tok-" t))
         (file (expand-file-name "token" dir))
         (org-sm-web-capture-token-file file)
         (org-sm-web--capture-token nil)
         (httpd-port 8842))
    (unwind-protect
        (progn
          (org-sm-webcapture-bookmarklet)
          (should (file-exists-p file))
          (should (string-match-p "t=" (current-kill 0 t)))
          (let ((saved (with-temp-buffer
                         (insert-file-contents file) (buffer-string))))
            ;; A second call must reuse the persisted value, or every saved
            ;; bookmark would stop working on the next startup.
            (setq org-sm-web--capture-token nil)
            (org-sm-webcapture-bookmarklet)
            (should (string-match-p (regexp-quote saved) (current-kill 0 t)))))
      (ignore-errors (delete-directory dir t)))))

(ert-deftest org-sm-webcapture-test-clean-url-strips-tracking ()
  (should (equal (org-sm-webcapture--clean-url
                  "https://zhuanlan.zhihu.com/p/1?utm_source=x&utm_oi=9&s_r=0")
                 "https://zhuanlan.zhihu.com/p/1"))
  ;; A query that matters must survive untouched.
  (should (equal (org-sm-webcapture--clean-url "https://example.com/a?id=5&utm_source=x")
                 "https://example.com/a?id=5"))
  (should (equal (org-sm-webcapture--clean-url "https://example.com/a?id=5")
                 "https://example.com/a?id=5")))

(ert-deftest org-sm-webcapture-test-clean-url-drops-text-fragment ()
  ;; Safari appends the whole selection as a text fragment.
  (should (equal (org-sm-webcapture--clean-url
                  "https://example.com/a#:~:text=a%20very%20long%20passage")
                 "https://example.com/a")))

(ert-deftest org-sm-webcapture-test-clean-url-keeps-empty-valued-param ()
  ;; `url-parse-query-string' would turn "b=" into "b"; the raw text must stay.
  (should (equal (org-sm-webcapture--clean-url "https://example.com/a?b=&id=1")
                 "https://example.com/a?b=&id=1")))

(ert-deftest org-sm-webcapture-test-clean-url-keeps-page-fragment ()
  ;; A PDF page anchor is provenance; only tracking parameters go.
  (should (equal (org-sm-webcapture--clean-url
                  "https://e.com/p.pdf?utm_source=x#page=12")
                 "https://e.com/p.pdf#page=12"))
  (should (equal (org-sm-webcapture--clean-url "https://e.com/a#sec:~:text=long")
                 "https://e.com/a#sec")))

(ert-deftest org-sm-webcapture-test-clean-url-passes-through-plain ()
  (should (equal (org-sm-webcapture--clean-url "https://example.com/a")
                 "https://example.com/a"))
  (should-not (org-sm-webcapture--clean-url ""))
  (should-not (org-sm-webcapture--clean-url nil)))

(provide 'org-sm-webcapture-test)
;;; org-sm-webcapture-test.el ends here
