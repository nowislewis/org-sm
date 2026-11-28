;;; org-sm-webcapture.el --- Capture browser text into org-sm -*- lexical-binding: t; -*-

;; Author: Lewis Liu
;; Package-Requires: ((emacs "29.1") (org-sm "0.1") (simple-httpd "1.6"))
;; Keywords: org, spaced-repetition, web

;;; Commentary:
;;
;; A browser bookmarklet sends the current page's URL, title and selection to
;; the org-sm web server, which files the text as a topic card in
;; `org-sm-capture-target-file' -- silently, because a selection is an
;; explicit choice.  Capture itself stays in org-sm: this module only carries
;; text across the process boundary into `org-sm-capture-card'.
;;
;; When the page exposes no selection -- a browser PDF viewer, a canvas
;; reader such as WeRead -- the bookmarklet reads the clipboard instead and
;; sends it as `clip'.  Clipboard text may be stale, so the server answers
;; with a paste pad prefilled with it and saves only once the user submits.
;; A denied clipboard read leaves the same pad empty, ready for Ctrl+V, so
;; the fallback never fails silently.  Every request other than a POST with
;; a non-blank `body' gets that pad: pin the URL in a sidebar to capture text
;; copied from any other app.
;;
;; The bookmarklet never submits a form from the source page.  Pages sending
;; the CSP `upgrade-insecure-requests' (WeRead does) make the browser rewrite
;; every form submission to https, even to another host, and this plain-http
;; server cannot answer TLS.  Navigations to another host are left alone, so
;; the bookmarklet opens the pad by URL and hands it the text by
;; `postMessage'; the pad then posts it from its own http origin.
;;
;; The endpoint does NOT run `org-sm-web--authorize!' or check Host.  The
;; mandatory token is the whole gate, on the POST and on the message alike:
;; a DNS-rebinding page lacks it, and anyone holding it can post cross-site
;; with our own Host anyway, so neither check would block anything.
;;
;; Usage:
;;   (require 'org-sm-webcapture)
;;   (org-sm-web-start)                  ; the endpoint lives on that server
;;   M-x org-sm-webcapture-bookmarklet   ; copy the bookmarklet
;;   M-x org-sm-webcapture-pad-url       ; copy the paste-pad URL to pin
;;
;; The endpoint is only reachable while the org-sm web server is running:
;; simple-httpd is a single global instance, so there is no second port.

;;; Code:

(require 'subr-x)
(require 'url-parse)
(require 'url-util)
(require 'json)
(require 'xml)
(require 'org-sm)
(require 'org-sm-web)
(require 'org-sm-source)
(require 'simple-httpd)

(defgroup org-sm-webcapture nil
  "Capture browser text into org-sm."
  :group 'org-sm
  :prefix "org-sm-webcapture-")

;; `org-sm-import-priority' lives in org-sm-import, which this module does not
;; load (it pulls in pandoc machinery).  Default it here so capture works
;; even when only this file is loaded; when the importer is loaded, its
;; `defcustom' wins for anything that binds it.
(defvar org-sm-import-priority ?C)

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
  "Return URL without tracking parameters or a text fragment, or nil if blank.
Parameters are filtered textually rather than through
`url-parse-query-string', which rewrites `b=' into `b' and can change what a
site receives.  Only the `:~:text=' directive is cut from the fragment:
browsers append the whole selected passage to it, while an ordinary
fragment such as a PDF's `#page=12' is provenance worth keeping."
  (when (org-string-nw-p url)
    (let* ((url (string-trim url))
           (directive (string-search ":~:" url))
           (url (string-remove-suffix "#" (if directive (substring url 0 directive) url)))
           (frag (string-search "#" url))
           (fragment (if frag (substring url frag) ""))
           (url (if frag (substring url 0 frag) url))
           (q (string-search "?" url))
           (base (if q (substring url 0 q) url))
           (kept (and q (seq-remove
                         (lambda (pair)
                           (let ((key (downcase (car (split-string pair "=")))))
                             (seq-some (lambda (prefix)
                                         (string-prefix-p (downcase prefix) key))
                                       org-sm-webcapture-query-blocklist)))
                         (split-string (substring url (1+ q)) "&" t)))))
      (concat base (if kept (concat "?" (string-join kept "&")) "") fragment))))

(defun org-sm-webcapture--source (url title)
  "Return the source plist for a capture from URL titled TITLE, or nil.
A local PDF -- Chrome's viewer reports a percent-encoded file:// address,
maybe with #page=N -- is cited through `org-sm-source-pdf-context', exactly
as capture inside Emacs cites it; any other URL is cited as given."
  (when url
    (let* ((parsed (url-generic-parse-url url))
           (file (and (equal (url-type parsed) "file")
                      (decode-coding-string
                       (url-unhex-string (url-filename parsed)) 'utf-8)))
           (target (url-target parsed)))
      (if (and file (string-equal-ignore-case (or (file-name-extension file) "")
                                              "pdf"))
          (org-sm-source-pdf-context
           (abbreviate-file-name file)
           (and target (string-match "\\`page=\\([0-9]+\\)" target)
                (string-to-number (match-string 1 target))))
        (list :link url :label (or (org-string-nw-p title) url))))))

(defun org-sm-webcapture--save (body url title)
  "File BODY as a topic card citing URL and TITLE, and save it to disk.
URL is already cleaned and may be nil: a page without a usable address still
yields a card, just one without provenance to jump back to.
`org-sm-capture-card' leaves the target buffer current on purpose -- its
contract says so -- and saves nothing; save before restoring the caller's
buffer, or the card lives only in memory and an Emacs exit loses it."
  (let ((source (org-sm-source-link (org-sm-webcapture--source url title)))
        (origin (current-buffer)))
    (unwind-protect
        (progn
          (org-sm-capture-card 'topic body nil nil nil source
                               nil org-sm-import-priority)
          (let ((save-silently t)) (save-buffer)))
      (set-buffer origin))))

(defun org-sm-webcapture--pad (notice url title text)
  "Return the paste pad: NOTICE above a form prefilled with URL, TITLE, TEXT.
NOTICE is trusted HTML.  The form posts TEXT back as `body', so submitting
is the user's confirmation.  Callers keep URL and TITLE after a save, so the
next excerpt from one source needs only a paste, and refill TEXT whenever it
was not saved, so no failure costs the user a second copy."
  (let ((esc (lambda (s) (xml-escape-string (or s "")))))
    (concat
     "<!doctype html><meta charset=utf-8>"
     "<meta name=viewport content='width=device-width,initial-scale=1'>"
     "<title>org-sm capture</title>"
     "<style>body{font:15px/1.6 system-ui,sans-serif;max-width:40em;margin:1em auto;"
     "padding:0 1em;color:#222}input,textarea,button{font:inherit;width:100%;"
     "box-sizing:border-box;margin:.25em 0;padding:.4em}textarea{min-height:12em}"
     ".ok{color:#2a7a2a}.warn{color:#a33}blockquote{border-left:3px solid #ddd;"
     "margin:.8em 0;padding:.1em 0 .1em .8em;color:#555;white-space:pre-wrap}</style>"
     notice
     (format "<form method=post accept-charset=UTF-8 action='/capture?t=%s'>"
             (funcall esc org-sm-web--capture-token))
     (format "<textarea name=body autofocus placeholder='%s'>%s</textarea>"
             "粘贴摘录，Ctrl+Enter 存入" (funcall esc text))
     (format "<input name=url placeholder='%s' value='%s'>"
             "来源网址（可空；PDF 可加 #page=N）" (funcall esc url))
     (format "<input name=title placeholder='来源标题（可空）' value='%s'>"
             (funcall esc title))
     "<button>存入 org-sm</button></form>"
     "<script>const f=document.forms[0];"
     "f.elements.body.addEventListener('keydown',"
     "e=>{if(e.key==='Enter'&&(e.ctrlKey||e.metaKey))f.submit()});"
     ;; The bookmarklet's handoff: post its text back here, so the server
     ;; alone decides whether to save `body' or ask about `clip'.  A pinned
     ;; pad has no opener, so it never asks.
     "addEventListener('message',e=>{const d=e.data;"
     (format "if(!d||d.t!==%s)return;" (json-serialize org-sm-web--capture-token))
     "for(const k of['url','title','body','clip']){let i=f.elements[k];"
     "if(!i){i=document.createElement('input');i.type='hidden';i.name=k;"
     "f.appendChild(i)}i.value=d[k]||''}f.submit()});"
     "if(window.opener)opener.postMessage('org-sm-ready','*')</script>")))

(defun org-sm-webcapture--reply (method body clip url title)
  "Return (STATUS . HTML) answering a METHOD request to `/capture'.
Only a POST with non-blank BODY saves.  Everything else -- GET, a blank
selection, any other method -- gets the pad, prefilled with CLIP: clipboard
text may be stale, so it is shown for confirmation, never saved directly.
URL is cleaned here once, so the card and the refilled pad agree."
  (let ((url (org-sm-webcapture--clean-url url))
        (title (and title (string-trim title)))
        (body (string-trim (or body ""))))
    (condition-case err
        (if (not (and (equal method "POST") (org-string-nw-p body)))
            (cons 200 (org-sm-webcapture--pad
                       (if (org-string-nw-p clip)
                           "<p>下面是剪贴板内容，确认无误后存入。</p>"
                         "<p>没有读到选区或剪贴板，请 Ctrl+V 粘贴要摘的内容。</p>")
                       url title clip))
          (org-sm-webcapture--save body url title)
          ;; The bookmarklet's popup is named `org-sm', and only a
          ;; script-opened window may close itself; a pinned pad stays put.
          (cons 200 (concat
                     (org-sm-webcapture--pad
                      (format "<p class=ok>已存入 org-sm。</p><blockquote>%s</blockquote>"
                              (xml-escape-string
                               (truncate-string-to-width body 200 nil nil "…")))
                      url title nil)
                     "<script>if(window.name==='org-sm')"
                     "setTimeout(()=>window.close(),1000)</script>")))
      (error
       (httpd-log `(org-sm-webcapture failed ,(error-message-string err)))
       (cons 500 (org-sm-webcapture--pad
                  (format "<p class=warn>存入失败：%s。内容还在，可以再试一次。</p>"
                          (xml-escape-string (error-message-string err)))
                  url title body))))))

;; Not `org-sm-web--json-servlet': see the Commentary for why this endpoint
;; checks only the token, not Origin.
(httpd-servlet* capture text/html (url title body clip)
  (let ((reply
         ;; `/capture' has its own token so the bookmarklet can carry it while
         ;; the review UI stays open; `org-sm-web--token' gates only the API.
         (if (equal (org-sm-web--param "t") org-sm-web--capture-token)
             (org-sm-webcapture--reply (caar httpd-request) body clip url title)
           (httpd-log '(org-sm-webcapture denied token))
           (cons 401 (concat "<!doctype html><meta charset=utf-8><h1>401 未授权</h1>"
                             "<p>token 缺失或不是当前值。在 Emacs 里执行 "
                             "<code>M-x org-sm-webcapture-bookmarklet</code> "
                             "重新复制书签。</p>")))))
    (insert (cdr reply))
    (httpd-send-header t "text/html; charset=utf-8" (car reply))))

(defun org-sm-webcapture--endpoint-url ()
  "Return the `/capture' URL carrying the capture token.
The bookmarklet posts to it and the pad is served from it, so both clients
always agree on address and token."
  (format "http://%s:%d/capture?t=%s" (org-sm-web--display-host) httpd-port
          (org-sm-web--capture-token)))

;;;###autoload
(defun org-sm-webcapture-pad-url ()
  "Copy the paste-pad URL, for a pinned tab or a browser sidebar.
The pad captures text copied from anywhere, including apps outside the
browser; the bookmarklet already opens it when a page has no selection."
  (interactive)
  (let ((url (org-sm-webcapture--endpoint-url)))
    (kill-new url)
    (message "Paste pad URL copied: %s%s" url
             (if (httpd-running-p) "" "；注意：org-sm-web-serve 未运行"))))

;;;###autoload
(defun org-sm-webcapture-bookmarklet ()
  "Copy a bookmarklet that sends the selection, or the clipboard, to org-sm.
A selection is saved at once.  Without one, the clipboard is read and sent
as `clip', which the server only shows for confirmation.  The clipboard is
read before the popup opens because reading needs the page focused, which
the popup would take.  The popup opens the pad and receives the text by
`postMessage' addressed to this server's origin, so neither the text nor
the token reaches the page's own site."
  (interactive)
  (let* ((url (org-sm-webcapture--endpoint-url))
         (js (concat
              "javascript:(async()=>{"
              "const s=String(window.getSelection()||'').trim();let c='';"
              "if(!s){try{c=await navigator.clipboard.readText()}catch(e){}}"
              (format "const d={t:%s,url:location.href,title:document.title,"
                      (json-serialize org-sm-web--capture-token))
              "body:s,clip:s?'':c};"
              (format "const u=%s;let w;" (json-serialize url))
              ;; The pad reports ready to its opener -- Chrome repoints a
              ;; reused popup's opener at the latest caller -- and only then
              ;; can the message reach the pad's origin.
              "const h=e=>{if(e.source===w&&e.data==='org-sm-ready'){"
              "removeEventListener('message',h);w.postMessage(d,new URL(u).origin)}};"
              "addEventListener('message',h);"
              "w=window.open(u,'org-sm','popup,width=520,height=600');"
              "if(!w){removeEventListener('message',h);"
              "alert('org-sm：弹窗被拦截，允许本站弹窗后再点一次')}})()")))
    (kill-new js)
    (message "Bookmarklet copied%s"
             (if (httpd-running-p) "" "；注意：org-sm-web-serve 未运行，端点不可达"))))

(provide 'org-sm-webcapture)
;;; org-sm-webcapture.el ends here
