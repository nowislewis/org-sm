;;; org-sm-lint-test.el --- Mechanical cloze checks and the vault audit -*- lexical-binding: t; -*-

(require 'ert)
(let ((root (file-name-directory (or load-file-name buffer-file-name))))
  (load-file (expand-file-name "../org-sm.el" root))
  (load-file (expand-file-name "../org-sm-lint.el" root)))

(defun org-sm-lint-test--rules (body)
  "Return the rule symbols `org-sm-lint-cloze' reports for BODY."
  (mapcar #'car (org-sm-lint-cloze body)))

;;;; ---- The pure checker ----------------------------------------------------

(ert-deftest org-sm-lint-test-clean-cloze-has-no-findings ()
  (should-not (org-sm-lint-cloze "因为缓存命中，所以 {{延迟}} 下降"))
  ;; A progressive chain is one point, however many blanks it has.
  (should-not (org-sm-lint-cloze "定主题 → {{找疑问}} → {{先回答}} → {{补背景}}"))
  ;; Hints may be sentences: only the answer is checked.
  (should-not (org-sm-lint-cloze "遮住后{{缓存::填机制，而不是现象。}}更快")))

(ert-deftest org-sm-lint-test-broken-markers ()
  (dolist (body '("1号位须在{{{{不确定}}中敢于拍板"   ; doubled opener
                  "{{{{版图}}}}为通用格式"            ; doubled both ends
                  "称为{{交付{{流片}}}}的行为"         ; nested
                  "留一个{{}}空"                       ; empty blank
                  "这张卡没有任何挖空"))               ; no blank at all
    (should (equal (org-sm-lint-test--rules body) '(bad-marker)))))

(ert-deftest org-sm-lint-test-broken-card-reports-only-the-marker ()
  ;; Every other rule reads the blanks, so they wait until the markers parse.
  (should (equal (org-sm-lint-test--rules "1. {{{{甲}}。 2. 乙{{丙}}")
                 '(bad-marker))))

(ert-deftest org-sm-lint-test-sentence-answer ()
  (dolist (body '("{{编程语言的设计旨在实现表现力、简洁性和清晰度。}}"
                  "该工具必须理解{{输入语言的形式（即语法）和内容（即含义），并翻译}}"
                  "{{第一个原则是不可违背的：编译器必须保留输入程序的含义}}"))
    (should (equal (org-sm-lint-test--rules body) '(sentence-answer))))
  ;; A gloss lists terms with `；'; a long term has no punctuation at all.
  (should-not (org-sm-lint-cloze "mundane 的意思是 {{平凡的；日常的}}"))
  (should-not (org-sm-lint-cloze "{{Electronic Design Automation}} 简称 EDA"))
  ;; A hint with punctuation does not make the answer a sentence.
  (should-not (org-sm-lint-cloze "{{缓存::填机制，不要填现象}} 更快")))

(ert-deftest org-sm-lint-test-multi-point ()
  (should (equal (org-sm-lint-test--rules "1. 链接促进{{关联}}。 2. 这样能{{深入编码}}。")
                 '(multi-point)))
  (should (equal (org-sm-lint-test--rules "①{{甲}}成立 ②{{乙}}成立")
                 '(multi-point)))
  ;; Numbers that are not list items.
  (should-not (org-sm-lint-cloze "吞吐提升 3.5 倍，因为 {{缓存}} 命中"))
  (should-not (org-sm-lint-cloze "版本 2.0 之后 {{接口}} 才稳定"))
  (should-not (org-sm-lint-cloze "1. 只有一项的{{清单}}")))

(ert-deftest org-sm-lint-test-findings-explain-themselves ()
  (pcase-let ((`((,_rule . ,detail))
               (org-sm-lint-cloze "{{编程语言的设计旨在实现表现力。}}")))
    (should (string-search "编程语言的设计" detail))))

;;;; ---- The vault audit -----------------------------------------------------

(defconst org-sm-lint-test--vault
  "* [C] Clean
:PROPERTIES:
:ID: c1
:SRS_TYPE: cloze
:END:
因为缓存命中，所以 {{延迟}} 下降
* [C] Sentence
:PROPERTIES:
:ID: c2
:SRS_TYPE: cloze
:END:
{{编程语言的设计旨在实现表现力、简洁性和清晰度。}}
* [C] Points
:PROPERTIES:
:ID: c3
:SRS_TYPE: cloze
:END:
1. 链接促进{{关联}}。 2. 这样能{{深入编码}}。
* [C] Broken
:PROPERTIES:
:ID: c4
:SRS_TYPE: cloze
:END:
1号位须在{{{{不确定}}中敢于拍板
* [C] Gone :dismissed:
:PROPERTIES:
:ID: c5
:SRS_TYPE: cloze
:END:
{{编程语言的设计旨在实现表现力、简洁性和清晰度。}}
* [T] Reading
:PROPERTIES:
:ID: t1
:SRS_TYPE: topic
:END:
1. 第一点。 2. 第二点。
")

(defmacro org-sm-lint-test--with-audit (dirname &rest body)
  "Audit `org-sm-lint-test--vault' in a fresh directory named after DIRNAME.
Run BODY in the report buffer with FILE bound to the vault file."
  (declare (indent 1))
  `(let* ((dir (make-temp-file ,dirname t))
          (file (expand-file-name "cards.org" dir)))
     (unwind-protect
         (progn
           (with-temp-file file (insert org-sm-lint-test--vault))
           (cl-letf (((symbol-function 'org-sm-files) (lambda () (list file)))
                     ((symbol-function 'pop-to-buffer) #'ignore))
             (let ((report (org-sm-lint-vault)))
               (unwind-protect (with-current-buffer report ,@body)
                 (kill-buffer report)
                 (when-let* ((visited (get-file-buffer file)))
                   (kill-buffer visited))))))
       (delete-directory dir t))))

(ert-deftest org-sm-lint-test-audit-counts-live-clozes-only ()
  (org-sm-lint-test--with-audit "org-sm-lint-"
    ;; Clean, Sentence, Points and Broken; the dismissed cloze and the topic
    ;; are not part of what review would show.
    (let ((report (buffer-string)))
      (should (string-search "4 clozes" report))
      (should (string-search "3 flagged" report))
      (should-not (string-search "Gone" report))
      (should-not (string-search "Reading" report))
      (should-not (string-search "Clean" report)))))

(ert-deftest org-sm-lint-test-audit-lists-the-most-serious-rule-first ()
  (org-sm-lint-test--with-audit "org-sm-lint-"
    (let ((report (buffer-string)))
      (should (< (string-search "Broken" report)
                 (string-search "Sentence" report)
                 (string-search "Points" report))))))

(ert-deftest org-sm-lint-test-audit-steps-through-the-cards ()
  ;; The reader takes over from the list: `next-error' lands on each card.
  ;; Vault directories do contain spaces, so exercise one.
  (dolist (dirname '("org-sm-lint-" "org-sm lint "))
    (org-sm-lint-test--with-audit dirname
      (let (lines)
        (goto-char (point-min))
        (dotimes (_ 3)
          (next-error)
          (push (with-current-buffer (get-file-buffer file)
                  (line-number-at-pos))
                lines))
        ;; Broken, Sentence, Points: the heading line of each card.
        (should (equal (nreverse lines) '(19 7 13)))))))

(provide 'org-sm-lint-test)
;;; org-sm-lint-test.el ends here
