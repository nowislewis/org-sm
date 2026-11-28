;;; org-sm-webcapture.el --- Capture a browser selection into org-sm -*- lexical-binding: t; -*-

;; Author: Lewis Liu
;; Package-Requires: ((emacs "29.1") (org-sm "0.1") (simple-httpd "1.6"))
;; Keywords: org, spaced-repetition, web

;;; Commentary:
;;
;; A browser bookmarklet POSTs the current page's URL, title and selection to
;; the org-sm web server, and the text lands in the ordinary
;; `org-sm-capture-mode' buffer.  Capture itself stays in org-sm: this module
;; only carries text across the process boundary and hands it to
;; `org-sm--capture-buffer', so editing, `C-c C-c' and routing behave exactly
;; as they do for a PDF or EPUB extract.
;;
;; This endpoint deliberately does NOT run `org-sm-web--authorize!'.  That
;; check requires Origin to equal http://<Host>, which a bookmarklet can never
;; satisfy: its JavaScript runs in the source page, so the posted Origin is
;; that site (https://example.com), never localhost.  Authorization is instead
;; the token, checked here, plus the Host check below -- which still defeats
;; DNS rebinding, because a rebound page carries the attacker's hostname.
;;
;; Usage:
;;   (require 'org-sm-webcapture)
;;   (org-sm-web-start)                  ; the endpoint lives on that server
;;   M-x org-sm-webcapture-bookmarklet   ; copy the bookmarklet
;;
;; The endpoint is only reachable while the org-sm web server is running:
;; simple-httpd is a single global instance, so there is no second port.

;;; Code:

(require 'subr-x)
(require 'json)
(require 'url-parse)
(require 'org-sm)
(require 'org-sm-web)
(require 'org-sm-source)
(require 'simple-httpd)

(defgroup org-sm-webcapture nil
  "Capture a browser selection into org-sm."
  :group 'org-sm
  :prefix "org-sm-webcapture-")

;; `org-sm-import-priority' lives in org-sm-import, which this module does not
;; load (it pulls in pandoc machinery).  Default it here so the read-later path
;; works even when only this file is loaded; when the importer is loaded, its
;; `defcustom' wins for anything that binds it.
(defvar org-sm-import-priority ?C)

(defcustom org-sm-webcapture-confirm nil
  "Non-nil means a capture opens an editable draft first.
Turn it off for a read-later inbox: the card is written straight to
`org-sm-capture-target-file' at `org-sm-import-priority', with no window
stealing focus while you browse.  Both paths share `org-sm-capture-card', so
`:SOURCE:', scheduling and file routing stay identical."
  :type 'boolean)

(defcustom org-sm-webcapture-min-chars 0
  "Reject selections whose trimmed length is at or below this many characters.
Left at 0, any non-blank selection is accepted: a short fragment is often
exactly the sentence worth remembering, so size is the reviewer's call."
  :type 'integer)

(defcustom org-sm-webcapture-query-blocklist
  '("utm_" "fbclid" "gclid" "msclkid" "yclid" "_hsenc" "_hsmi"
    "mc_cid" "mc_eid" "spm" "scm" "share_token" "share_source"
    "from" "isappinstalled" "ref" "ref_src" "sr_share" "s_r"
    "utm_oi" "scene" "clicktime" "enterid" "sessionid"
    ;; Google search result links carry per-session tracing plus viewport size.
    "sca_esv" "rlz" "sxsrf" "ei" "ved" "sa" "usg" "biw" "bih" "dpr"
    "oq" "gs_lcp" "sourceid" "client")
  "Query keys to strip from captured URLs, matched as prefixes.
Tracking parameters make a source link long, leak where the link was opened
from, and -- because each visit appends different values -- defeat the
exact-string citation lookup `org-sm-source--file-citing' relies on."
  :type '(repeat string))

(defun org-sm-webcapture--clean-url (url)
  "Return URL without tracking parameters or a text-fragment.
Parameters are filtered textually rather than through
`url-parse-query-string', which rewrites `b=' into `b' and can change what a
site receives.  A `#:~:text=' fragment is dropped too: Safari appends the
whole selected passage to it, which can dwarf the URL itself."
  (when (org-string-nw-p url)
    (let* ((url (string-trim url))
           (frag (string-search "#" url))
           (url (if frag (substring url 0 frag) url))
           (q (string-search "?" url))
           (base (if q (substring url 0 q) url))
           (query (and q (substring url (1+ q)))))
      (if (or (null query) (string-empty-p query))
          base
        (let ((kept (seq-remove
                     (lambda (pair)
                       (let* ((key (car (split-string pair "=")))
                              (lower (downcase key)))
                         (seq-some (lambda (prefix)
                                     (string-prefix-p (downcase prefix) lower))
                                   org-sm-webcapture-query-blocklist)))
                     (split-string query "&" t))))
          (if kept (concat base "?" (string-join kept "&")) base))))))

(defvar org-sm-webcapture-after-capture-functions nil
  "Abnormal hook run after a browser capture opens its draft.
Each function is called with two arguments, the source URL and the title.")

(defun org-sm-webcapture--context (url title)
  "Return an `org-sm-source-context' plist for a web capture.
URL may be nil when the page did not expose a usable address; the card is
still worth keeping, it simply has no provenance to jump back to."
  (when (org-string-nw-p url)
    (let ((url (or (org-sm-webcapture--clean-url url) (string-trim url)))
          (title (string-trim (or title ""))))
      (list :kind 'web
            :url url
            :link url
            :label (or (org-string-nw-p title) url)))))

(defun org-sm-webcapture--draft-open-p ()
  "Return non-nil when the shared capture buffer holds an unsubmitted draft.
Repeating a bookmarklet click while a draft is up must not raise: the user
is mid-edit and browsers make double submissions easy.  `C-c C-k' aborts."
  (when-let* ((buf (get-buffer "*org-sm capture*")))
    (with-current-buffer buf
      (and (derived-mode-p 'org-sm-capture-mode)
           (not (string-blank-p (buffer-string)))))))

;;;###autoload
(defun org-sm-webcapture-capture (body url title)
  "Capture browser selection BODY with source URL and TITLE.
Return non-nil when the selection was accepted, nil when it was too short to
be worth a card or when an unsubmitted draft is already open.

With `org-sm-webcapture-confirm' the text lands in an editable draft; without
it the card is written immediately to `org-sm-capture-target-file' at
`org-sm-import-priority', which is the read-later flow.  Both branches share
`org-sm-capture-card', so `:SOURCE:' and scheduling cannot drift apart."
  (let ((body (string-trim (or body ""))))
    (when (> (length body) org-sm-webcapture-min-chars)
      (let ((context (org-sm-webcapture--context url title)))
        (if org-sm-webcapture-confirm
            ;; `org-sm--capture-buffer' errors on a live draft; a browser makes
            ;; double submissions easy, so check before opening one.
            (unless (org-sm-webcapture--draft-open-p)
              (org-sm--capture-buffer body nil nil context)
              (run-hook-with-args 'org-sm-webcapture-after-capture-functions
                                  url title)
              t)
          (let ((org-sm-capture-source (org-sm-source-link context)))
            ;; `org-sm-capture-card' leaves the target buffer current on purpose
            ;; -- its contract says so -- and saves nothing; callers persist it.
            ;; Save before restoring the browsing buffer, or the card lives only
            ;; in memory and a later Emacs exit loses it.
            (let ((origin (current-buffer)))
              (unwind-protect
                  (progn
                    (org-sm-capture-card 'topic body nil nil nil
                                         (org-sm-source-link context)
                                         nil org-sm-import-priority)
                    (let ((save-silently t)) (save-buffer)))
                (set-buffer origin)))
            (run-hook-with-args 'org-sm-webcapture-after-capture-functions
                                url title)
            t))))))

(defun org-sm-webcapture--accepted-page (body url title)
  "Return the HTML page confirming a capture of BODY from URL titled TITLE."
  (let ((preview (truncate-string-to-width (string-trim body) 200 nil nil "…")))
    (concat
     "<!doctype html><meta charset=utf-8><title>captured</title>"
     "<style>body{font:16px/1.7 system-ui,sans-serif;max-width:38em;margin:3em auto;"
     "padding:0 1.5em;color:#222}code{background:#f4f4f4;padding:.1em .3em}"
     ".src{color:#666;word-break:break-all}blockquote{border-left:3px solid #ddd;"
     "margin:1.5em 0;padding:.2em 0 .2em 1em;color:#444;white-space:pre-wrap}</style>"
     "<h1>已捕获</h1>"
     "<p>切回 Emacs 编辑，<code>C-c C-c</code> 提交，<code>C-c C-k</code> 丢弃。</p>"
     (when (org-string-nw-p title)
       (format "<p class=src><strong>%s</strong></p>"
               (org-sm-webcapture--escape (string-trim title))))
     (if (org-string-nw-p url)
         (format "<p class=src>%s</p>" (org-sm-webcapture--escape url))
       "<p class=src>（此页面未提供可用网址，卡片无来源链接）</p>")
     (when (org-string-nw-p preview)
       (format "<blockquote>%s</blockquote>" (org-sm-webcapture--escape preview))))))

(defun org-sm-webcapture--skipped-page (body)
  "Return the HTML page explaining why BODY produced no card."
  (concat
   "<!doctype html><meta charset=utf-8><title>not captured</title>"
   "<style>body{font:16px/1.7 system-ui,sans-serif;max-width:38em;margin:3em auto;"
   "padding:0 1.5em;color:#222}</style>"
   "<h1>没有可捕获的内容</h1>"
   (if (string-blank-p (or body ""))
       "<p>没有选中文字。先选中要摘的段落，再点一次书签。</p>"
     (format "<p>选区只有 %d 个字符，未达 <code>org-sm-webcapture-min-chars</code> 的门槛。</p>"
             (length (string-trim body))))))

(defun org-sm-webcapture--duplicate-page ()
  "Return the HTML page explaining that a draft is already open."
  (concat
   "<!doctype html><meta charset=utf-8><title>draft pending</title>"
   "<style>body{font:16px/1.7 system-ui,sans-serif;max-width:38em;margin:3em auto;"
   "padding:0 1.5em;color:#222}</style>"
   "<h1>已有一张未提交的草稿</h1>"
   "<p>切回 Emacs，先 <code>C-c C-c</code> 提交或 <code>C-c C-k</code> 丢弃，再抓下一次。"
   "这样不会覆盖你正在改的文字。</p>"))

(defun org-sm-webcapture--error-page (heading detail)
  "Return a minimal HTML page carrying HEADING and DETAIL."
  (concat "<!doctype html><meta charset=utf-8><title>" heading "</title>"
          "<style>body{font:16px/1.7 system-ui,sans-serif;max-width:38em;"
          "margin:3em auto;padding:0 1.5em;color:#222}</style>"
          "<h1>" heading "</h1><p>" detail "</p>"))

(defun org-sm-webcapture--escape (text)
  "Return TEXT safe to insert into HTML."
  (let ((escaped (copy-sequence text)))
    (with-temp-buffer
      (insert escaped)
      (httpd-escape-html-buffer)
      (buffer-string))))

(defun org-sm-webcapture--self-addresses ()
  "Return this machine's own IPv4 address strings, excluding loopback.
Accepting these is what lets a phone or another box use the same
bookmarklet: with `org-sm-web-bind' at 0.0.0.0 the URL the server prints
carries a LAN address, and a loopback-only whitelist would reject the very
address Emacs just advertised."
  (let (ips)
    (dolist (item (ignore-errors (network-interface-list)))
      (let ((addr (cdr item)))
        (when (and (vectorp addr) (= (length addr) 5)
                   (> (aref addr 0) 0) (/= (aref addr 0) 127))
          (push (format "%d.%d.%d.%d" (aref addr 0) (aref addr 1)
                        (aref addr 2) (aref addr 3))
                ips))))
    ips))

(defun org-sm-webcapture--host-trusted-p ()
  "Return non-nil when the request's Host names this machine on our port.
A page that resolves an attacker hostname to 127.0.0.1 still sends that
hostname, so this rejects DNS rebinding without depending on Origin.  LAN
addresses are allowed because `org-sm-web-bind' may be 0.0.0.0; the token
still gates every write, so a rebound page gains nothing by reaching us."
  (let ((host (cadr (assoc "Host" httpd-request)))
        (port (if (boundp 'httpd-port) httpd-port org-sm-web-port)))
    (or (null host)
        (member host
                (mapcar (lambda (h) (format "%s:%d" h port))
                        (append '("localhost" "127.0.0.1" "[::1]")
                                (org-sm-webcapture--self-addresses)))))))

(defun org-sm-webcapture--denied! (why)
  "Signal `org-sm-web-denied' with a log line explaining WHY."
  (httpd-log `(org-sm-webcapture denied ,why))
  (signal 'org-sm-web-denied nil))

(defun org-sm-webcapture--method-p ()
  "Return non-nil when the running request is a POST.
A bookmarklet submits a form; a plain GET cannot carry a selection large
enough to matter, so anything else is refused as 405."
  (equal (caar httpd-request) "POST"))

;; Not `org-sm-web--json-servlet': see the Commentary for why this endpoint
;; checks the token and Host itself instead of Origin.
(httpd-servlet* capture text/html (url title body)
  ;; `org-sm--capture-buffer' calls `pop-to-buffer', so the current buffer is
  ;; no longer the response buffer by the time we reply.  Keep a handle on it
  ;; and compose the reply there, or `httpd-send-header' writes the draft into
  ;; the response and the pending 200 fires afterwards with "header already
  ;; sent".
  (let ((response-buffer (current-buffer))
        (status 200)
        page)
    (condition-case err
        (progn
          (unless (org-sm-webcapture--method-p) (user-error "Capture needs a POST"))
          (unless (org-sm-webcapture--host-trusted-p)
            (org-sm-webcapture--denied! 'host))
          ;; `/capture' has its own token so the bookmarklet can carry it while
          ;; the review UI stays open; `org-sm-web--token' gates only the API.
          (unless (equal (org-sm-web--param "t") org-sm-web--capture-token)
            (org-sm-webcapture--denied! 'token))
          (setq page
                (cond
                 ((org-sm-webcapture--draft-open-p) (org-sm-webcapture--duplicate-page))
                 ((org-sm-webcapture-capture body url title)
                  (org-sm-webcapture--accepted-page body url title))
                 ((org-sm-webcapture--skipped-page body)))))
      (org-sm-web-denied
       (setq status 401
             page (org-sm-webcapture--error-page
                   "401 未授权"
                   (concat "服务器要求 token，书签里的 token 缺失或不是当前值。"
                           "在 Emacs 里执行 <code>M-x org-sm-webcapture-bookmarklet</code> "
                           "重新复制书签。"))))
      (user-error
       (setq status 405
             page (org-sm-webcapture--error-page
                   "405 需要 POST"
                   "书签通过表单提交，直接打开这个地址不会产生捕获。")))
      (error
       (httpd-log `(org-sm-webcapture failed ,(error-message-string err)))
       (setq status 500
             page (org-sm-webcapture--error-page
                   "捕获失败" "详情见 Emacs 的 *httpd* 日志。"))))
    ;; Reply from the response buffer.  `pop-to-buffer' during capture can let
    ;; simple-httpd retire the request first, so an "No active request" error
    ;; here is the normal shape of a double click, not a failure worth logging.
    (with-current-buffer response-buffer
      (insert page)
      (condition-case err
          (httpd-send-header t "text/html; charset=utf-8" status)
        (error (httpd-log `(org-sm-webcapture reply-skipped
                                             ,(error-message-string err))))))))

;;;###autoload
(defun org-sm-webcapture-bookmarklet ()
  "Copy a bookmarklet that captures the current selection into org-sm.
The token, when `org-sm-web-token' is set, is embedded in the bookmarklet;
that is safe because the POST target is this machine's loopback address, so
the token never reaches the page's own site."
  (interactive)
  (let* ((token (org-sm-web--capture-token))
         (url (format "http://%s:%d/capture%s"
                      (org-sm-web--display-host) httpd-port
                      (if token (format "?t=%s" token) "")))
         (js (concat
              "javascript:(()=>{"
              "const s=window.getSelection();"
              "const f=document.createElement('form');"
              "f.method='POST';f.target='_blank';f.acceptCharset='UTF-8';"
              (format "f.action=%s;" (json-serialize url))
              "for(const[k,v]of[['url',location.href],['title',document.title],"
              "['body',s?s.toString():'']]){"
              "const i=document.createElement('input');"
              "i.type='hidden';i.name=k;i.value=v;f.appendChild(i);}"
              "document.body.appendChild(f);f.submit();f.remove();})()")))
    (kill-new js)
    (message "Bookmarklet copied (%s)%s"
             (if token "with token" "no token — 仅本机回环地址可用")
             (if (httpd-running-p) "" "；注意：org-sm-web-serve 未运行，端点不可达"))))

(provide 'org-sm-webcapture)
;;; org-sm-webcapture.el ends here
