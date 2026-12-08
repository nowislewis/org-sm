;;; org-sm-lint.el --- Report cloze cards that need a human -*- lexical-binding: t; -*-

;; Author: Lewis Liu
;; Package-Requires: ((emacs "29.1") (org "9.6"))
;; Keywords: org, spaced-repetition

;;; Commentary:
;;
;; A prompt can ask for well-formed, atomic cloze cards.  It cannot make the
;; model or the reader comply; a count can.  This module counts, and only
;; reports: it never edits a card and never calls the AI.  Every finding is
;; an entry in an error list that jumps to the card (`next-error'), and the
;; reader decides what to do.
;;
;; Three rules, in priority order:
;;
;; `bad-marker'      The `{{' and `}}' do not pair up, nest, or are absent.
;;                   Review parses such a card into a wrong blank.
;; `sentence-answer' A blank holds a whole clause, which happens when a whole
;;                   sentence is selected for extraction.  A term has no
;;                   clause punctuation; a sentence does.
;; `multi-point'     Two or more numbered items share one card, so one memory
;;                   state grades several claims.  Ordered steps and
;;                   templates are legitimate, so expect some false alarms.
;;
;; Usage:
;;   M-x org-sm-lint-vault   ; then M-g n / `next-error' through the list

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'compile)
(require 'org)
(require 'org-sm)
(require 'org-sm-card)

(defconst org-sm-lint--rules '(bad-marker sentence-answer multi-point)
  "Rule symbols in priority order; the audit lists findings in this order.")

(defconst org-sm-lint--clause-punctuation "[，。：！？!?]"
  "Punctuation that makes a blank a clause rather than a term.
The semicolon is left out: a dictionary gloss such as `平凡的；日常的' is a
list of terms, not a sentence.")

(defconst org-sm-lint--list-item
  (rx (or line-start (any " \t\n"))
      (or (seq (** 1 2 digit) (any ".、)") (or (any " \t") (not digit)))
          (any "①-⑩")))
  "A numbered list item.
Digits must be followed by a space or a non-digit, so `3.5' is a number
and `1.有' is an item.  The mark of a circled numeral needs no follower.")

(defun org-sm-lint--count-matches (regexp string)
  "Return how many times REGEXP matches in STRING, consecutive items included.
Each search restarts one character before the previous match ends, because
a match consumes the space that the next item needs as its left edge."
  (let ((n 0) (pos 0))
    (while (string-match regexp string pos)
      (cl-incf n)
      (setq pos (max (1+ pos) (1- (match-end 0)))))
    n))

(defun org-sm-lint--marker-defect (body)
  "Return a description of how the `{{...}}' markers in BODY are broken, or nil.
A well-formed blank has no braces inside; whatever is left once every
well-formed blank is removed shows a stray, doubled or nested marker."
  (let* ((blank "{{[^{}\n]+}}")
         (rest  (replace-regexp-in-string blank "" body))
         (stray (string-match-p "{{\\|}}" rest)))
    (cond (stray "{{ 与 }} 不成对或嵌套")
          ((not (string-match-p blank body)) "没有 {{…}} 挖空"))))

(defun org-sm-lint-cloze (body)
  "Return the findings for the cloze card text BODY as ((RULE . DETAIL) ...).
RULE is one of `org-sm-lint--rules'.  Pure: reads BODY, nothing else.  A card
whose markers are broken reports only that, since every other rule reads the
blanks and cannot trust them until the markers parse."
  (if-let* ((defect (org-sm-lint--marker-defect body)))
      (list (cons 'bad-marker defect))
    (let (findings)
      (save-match-data
        (let ((pos 0))
          (while (string-match org-sm--cloze-regexp body pos)
            (let ((answer (car (org-sm--parse-cloze (match-string 1 body)))))
              (setq pos (match-end 0))
              (when (string-match-p org-sm-lint--clause-punctuation answer)
                (push (cons 'sentence-answer
                            (format "答案「%s」是整句话，只选关键短语"
                                    (truncate-string-to-width answer 30 nil nil "…")))
                      findings))))))
      (when (>= (org-sm-lint--count-matches org-sm-lint--list-item body) 2)
        (push (cons 'multi-point "一张卡里有多个编号点，拆成多张卡或改成递进链")
              findings))
      (nreverse findings))))

;;;; ---- The vault audit -----------------------------------------------------

(defun org-sm-lint--scan-file (file)
  "Return (LINE TITLE FINDINGS) for every live cloze card in FILE.
Dismissed cards and topics are skipped: review never shows them as clozes."
  (let (cards)
    (org-sm-card-with-file-text file
      (lambda ()
        (while (re-search-forward org-heading-regexp nil t)
          (beginning-of-line)
          (when-let* ((card (org-sm-card--entry))
                      ((eq (plist-get card :type) 'cloze))
                      ((not (plist-get card :dismissed))))
            (push (list (line-number-at-pos) (plist-get card :title)
                        (org-sm-lint-cloze (org-sm-body-text)))
                  cards))
          (forward-line 1))))
    (nreverse cards)))

;;;###autoload
(defun org-sm-lint-vault ()
  "List the live cloze cards in the vault that need a human.
One line per finding, `FILE:LINE: [rule] detail (title)', most serious rule
first.  The list is a compilation buffer, so `next-error' (\\[next-error])
jumps to each card.  Nothing is edited."
  (interactive)
  (let* ((scans (mapcan (lambda (file)
                          (mapcar (lambda (card) (cons file card))
                                  (org-sm-lint--scan-file file)))
                        (org-sm-files)))
         (flagged (seq-filter (lambda (scan) (nth 3 scan)) scans))
         (lines (sort (mapcan (lambda (scan)
                                (pcase-let ((`(,file ,line ,title ,findings) scan))
                                  (mapcar (lambda (finding)
                                            (list (car finding) file line title
                                                  (cdr finding)))
                                          findings)))
                              flagged)
                      (lambda (a b)
                        (< (seq-position org-sm-lint--rules (car a))
                           (seq-position org-sm-lint--rules (car b))))))
         (buffer (get-buffer-create "*org-sm lint*")))
    (with-current-buffer buffer
      (compilation-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "org-sm lint: %d clozes, %d flagged\n\n"
                        (length scans) (length flagged)))
        (pcase-dolist (`(,rule ,file ,line ,title ,detail) lines)
          (insert (format "%s:%d: [%s] %s（%s）\n" file line rule detail title))))
      (goto-char (point-min)))
    (pop-to-buffer buffer)
    buffer))

(provide 'org-sm-lint)
;;; org-sm-lint.el ends here
