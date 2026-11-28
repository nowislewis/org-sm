;;; org-sm-webcapture-test.el --- Browser bookmarklet capture tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'seq)
;; Load sources explicitly: local .elc files can lag during development.
(let ((root (file-name-directory (or load-file-name buffer-file-name))))
  (load-file (expand-file-name "../org-sm.el" root))
  (load-file (expand-file-name "../org-sm-web.el" root))
  (load-file (expand-file-name "../org-sm-import.el" root))
  (load-file (expand-file-name "../org-sm-webcapture.el" root)))

(defvar org-sm-web-test--request nil
  "Value bound to `httpd-request' while a servlet body is exercised.")

(defmacro org-sm-webcapture-test--request (request &rest body)
  "Run BODY with `httpd-request' bound to REQUEST and the token enforced."
  (declare (indent 1))
  `(let ((httpd-request ,request)
         (httpd-query (cadr (httpd-parse-uri "/capture?t=tok")))
         (org-sm-web--capture-token "tok")
         (httpd-port 8842))
     ,@body))

(defmacro org-sm-webcapture-test--clean-draft (&rest body)
  "Run BODY with the shared capture buffer removed afterwards."
  (declare (indent 0))
  `(unwind-protect (progn ,@body)
     (when-let* ((buf (get-buffer "*org-sm capture*"))) (kill-buffer buf))))

(defconst org-sm-webcapture-test--post
  '(("POST" "/capture?t=tok" "HTTP/1.1")
    ("Host" "localhost:8842")
    ("Content-Type" . "application/x-www-form-urlencoded")))

(defun org-sm-webcapture-test--with-host (request host)
  "Return REQUEST with its Host header replaced by HOST."
  (cons (car request)
        (cons (list "Host" host)
              (seq-remove (lambda (h) (equal (car h) "Host")) (cdr request)))))

(ert-deftest org-sm-webcapture-test-context-carries-url-and-title ()
  (let ((context (org-sm-webcapture--context "https://example.com/a" "标题")))
    (should (eq (plist-get context :kind) 'web))
    (should (equal (plist-get context :url) "https://example.com/a"))
    (should (equal (org-sm-source-link context) "[[https://example.com/a][标题]]")))
  ;; A page with no usable address must still capture, just without provenance.
  (should-not (org-sm-webcapture--context "" "标题"))
  (should-not (org-sm-webcapture--context nil nil)))

(ert-deftest org-sm-webcapture-test-context-falls-back-to-url-as-label ()
  (let ((context (org-sm-webcapture--context "https://example.com/a" "   ")))
    (should (equal (plist-get context :label) "https://example.com/a"))))

(ert-deftest org-sm-webcapture-test-capture-opens-draft-with-source ()
  (org-sm-webcapture-test--clean-draft
    (let ((org-sm-webcapture-confirm t))
      (should (org-sm-webcapture-capture "一段选区。" "https://example.com/a" "标题")))
    (with-current-buffer "*org-sm capture*"
      (should (derived-mode-p 'org-sm-capture-mode))
      (should (equal (buffer-string) "一段选区。"))
      (should (equal org-sm-capture-source "[[https://example.com/a][标题]]")))))

(ert-deftest org-sm-webcapture-test-capture-rejects-blank-selection ()
  (org-sm-webcapture-test--clean-draft
    (should-not (org-sm-webcapture-capture "   \n " "https://example.com/a" "标题"))
    (should-not (get-buffer "*org-sm capture*"))))

(ert-deftest org-sm-webcapture-test-min-chars-gates-short-selections ()
  (org-sm-webcapture-test--clean-draft
    (let ((org-sm-webcapture-min-chars 4))
      (should-not (org-sm-webcapture-capture "四个字符" "https://e.com" "t"))
      (should (org-sm-webcapture-capture "六个字符啊" "https://e.com" "t")))))

(ert-deftest org-sm-webcapture-test-repeat-click-keeps-existing-draft ()
  ;; The second click must neither raise nor overwrite what is being edited.
  (org-sm-webcapture-test--clean-draft
    (let ((org-sm-webcapture-confirm t))
      (org-sm-webcapture-capture "第一次" "https://e.com" "t"))
    (with-current-buffer "*org-sm capture*" (insert " 已改"))
    (should (org-sm-webcapture--draft-open-p))
    (should-not (let ((org-sm-webcapture-confirm t))
                  (org-sm-webcapture-capture "第二次" "https://e.com" "t")))
    (with-current-buffer "*org-sm capture*"
      (should (string-match-p "第一次" (buffer-string)))
      (should (string-match-p "已改" (buffer-string)))
      (should-not (string-match-p "第二次" (buffer-string))))))

(ert-deftest org-sm-webcapture-test-host-check-accepts-loopback-only ()
  (org-sm-webcapture-test--request org-sm-webcapture-test--post
    (should (org-sm-webcapture--host-trusted-p)))
  (org-sm-webcapture-test--request
      (org-sm-webcapture-test--with-host org-sm-webcapture-test--post "127.0.0.1:8842")
    (should (org-sm-webcapture--host-trusted-p)))
  ;; A LAN address is legitimate: that is the URL `org-sm-web-start' prints.
  (org-sm-webcapture-test--request
      (org-sm-webcapture-test--with-host
       org-sm-webcapture-test--post
       (format "%s:8842" (or (car (org-sm-webcapture--self-addresses)) "10.0.0.1")))
    (should (org-sm-webcapture--host-trusted-p)))
  ;; DNS rebinding: the attacker's name resolves here but is still the Host.
  (org-sm-webcapture-test--request
      (org-sm-webcapture-test--with-host org-sm-webcapture-test--post "evil.example:8842")
    (should-not (org-sm-webcapture--host-trusted-p))))

(ert-deftest org-sm-webcapture-test-token-is-mandatory ()
  ;; `/capture' always requires its own token, independent of the review API.
  (org-sm-webcapture-test--request org-sm-webcapture-test--post
    (should (equal (org-sm-web--param "t") org-sm-web--capture-token)))
  ;; Denial is a distinct condition the servlet can catch and report as 401.
  (org-sm-webcapture-test--request org-sm-webcapture-test--post
    (should-error (org-sm-webcapture--denied! 'token)
                  :type 'org-sm-web-denied)))

(ert-deftest org-sm-webcapture-test-method-check-rejects-get ()
  (org-sm-webcapture-test--request '(("GET" "/capture" "HTTP/1.1"))
    (should-not (org-sm-webcapture--method-p)))
  (org-sm-webcapture-test--request org-sm-webcapture-test--post
    (should (org-sm-webcapture--method-p))))

(ert-deftest org-sm-webcapture-test-escape-protects-page-markup ()
  (should (equal (org-sm-webcapture--escape "<b>&'\"")
                 "&lt;b&gt;&amp;&apos;&quot;")))

(ert-deftest org-sm-webcapture-test-accepted-page-shows-source-and-preview ()
  (let ((page (org-sm-webcapture--accepted-page "选区内容" "https://e.com/x" "标题")))
    (should (string-match-p "已捕获" page))
    (should (string-match-p "https://e.com/x" page))
    (should (string-match-p "选区内容" page)))
  ;; No URL means the page must say so instead of printing an empty source.
  (should (string-match-p "无来源链接"
                          (org-sm-webcapture--accepted-page "x" nil "t"))))

(ert-deftest org-sm-webcapture-test-skipped-page-explains-blank-selection ()
  (should (string-match-p "没有选中文字"
                          (org-sm-webcapture--skipped-page "   ")))
  (should (string-match-p "未达"
                          (org-sm-webcapture--skipped-page "短"))))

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
      (should (string-match-p "getSelection" js)))))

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

(ert-deftest org-sm-webcapture-test-clean-url-passes-through-plain ()
  (should (equal (org-sm-webcapture--clean-url "https://example.com/a")
                 "https://example.com/a"))
  (should-not (org-sm-webcapture--clean-url ""))
  (should-not (org-sm-webcapture--clean-url nil)))

(ert-deftest org-sm-webcapture-test-confirm-off-writes-card-directly ()
  ;; Read-later mode: no draft buffer, the card is written immediately.
  (let* ((dir (make-temp-file "org-sm-later-" t))
         (org-sm-directory dir)
         (org-sm-capture-file (expand-file-name "inbox.org" dir))
         (org-sm-webcapture-confirm nil)
         ;; `org-sm-import-priority' lives in org-sm-import, which this suite
         ;; does not load; bind it to the same documented default.
         (org-sm-import-priority ?C))
    (unwind-protect
        (progn
          (should (org-sm-webcapture-capture
                   "静默捕获的正文" "https://example.com/a?utm_source=x" "标题"))
          (should-not (get-buffer "*org-sm capture*"))
          ;; The card must reach disk: `org-sm-capture-card' saves nothing.
          (with-temp-buffer
            (insert-file-contents org-sm-capture-file)
            (should (string-match-p "静默捕获的正文" (buffer-string)))
            ;; Tracking parameters must not reach :SOURCE:.
            (should (string-match-p ":SOURCE:.*example\\.com/a\\]" (buffer-string)))
            (should-not (string-match-p "utm_source" (buffer-string)))))
      (ignore-errors (delete-directory dir t)))))

(provide 'org-sm-webcapture-test)
;;; org-sm-webcapture-test.el ends here
