;;; dictation.el --- repair and structure dictated legal prose -*- lexical-binding: t; -*-
;;; Commentary:
;;
;; For text that arrives from Handy (or any dictation engine) and has to become
;; legal prose.  The rules here were calibrated on a real dictation of a case
;; note, which showed that the engine already punctuates and capitalises: what
;; it cannot do is repair its own restarts, spell the names of cases, or impose
;; structure.  So the passes are, in order:
;;
;;   1. spacing      -- "treason.Appeared" when two sentences come out in one
;;                      breath; stray space before punctuation.
;;   2. subject      -- sentences dictated without their opening "It"
;;                      ("Appeared that ...", "Is submitted that ...").
;;   3. dictionary   -- the words the engine gets wrong, in an editable table.
;;   4. lists        -- "numbered list" / "unnumbered list" into an Org list,
;;                      with "sub ..." for a nested level and "end sublist" /
;;                      "end list" to close.
;;   5. italics      -- X v Y into /X v Y/, which survives export to \emph.
;;   6. flags        -- repeated words and auxiliary restarts ("was is") are
;;                      *highlighted, never rewritten*: guessing which half of a
;;                      restart the speaker meant changes the meaning of a
;;                      sentence, and this text goes into filed documents.
;;
;; Everything runs inside `save-restriction' narrowed to the region, so each
;; pass can ignore positions: replacements change the length of the text.
;;
;;; Code:

(require 'cl-lib)

(defgroup dictation nil
  "Repairing dictated text into legal prose."
  :group 'text)

;;; 1. Spacing --------------------------------------------------------------

(defun dictation--repair-spacing ()
  "Fix the spacing artefacts of continuous dictation in the buffer."
  (save-excursion
    (let ((case-fold-search nil))
      ;; "treason.Appeared" -> "treason. Appeared", but not "U.S." -> "U. S."
      (goto-char (point-min))
      (while (re-search-forward "\\([.!?]\\)\\([A-Z]\\)" nil t)
        (let ((punct (match-string 1))
              (letter (match-string 2))
              (initial (save-match-data
                         (save-excursion
                           ;; Read *after* the stop, or the text being
                           ;; examined is "the U" rather than "U.".
                           (goto-char (match-end 1))
                           (looking-back "\\<[[:upper:]]\\." 2)))))
          (unless initial
            (replace-match (concat punct " " letter) t t))))
      ;; "acquit ," -> "acquit,"
      (goto-char (point-min))
      (while (re-search-forward "[ \t]+\\([,;:.!?]\\)" nil t)
        (replace-match (match-string 1) t t))
      ;; runs of spaces inside a paragraph
      (goto-char (point-min))
      (while (re-search-forward "\\([^ \t\n]\\)[ \t][ \t]+" nil t)
        (replace-match (concat (match-string 1) " ") t t))
      ;; more than one blank line between paragraphs
      (goto-char (point-min))
      (while (re-search-forward "\n\n\n+" nil t)
        (replace-match "\n\n" t t)))))

;;; 2. Sentences dictated without their opening "It" ------------------------

(defcustom dictation-omitted-subjects
  '(("Appeared that"     . "It appeared that")
    ("Appears that"      . "It appears that")
    ("Seems that"        . "It seems that")
    ("Is clear that"     . "It is clear that")
    ("Is submitted that" . "It is submitted that")
    ("Is axiomatic that" . "It is axiomatic that")
    ("Is trite that"     . "It is trite that")
    ("May be noted that" . "It may be noted that"))
  "Phrases dictated at the start of a sentence with the \"It\" dropped.
Matched only at a sentence boundary, so the same words inside a sentence
are left alone."
  :type '(alist :key-type string :value-type string))

(defun dictation--repair-omitted-subjects ()
  "Restore the dropped \"It\" at sentence starts, per the table."
  (save-excursion
    (pcase-dolist (`(,from . ,to) dictation-omitted-subjects)
      (goto-char (point-min))
      (while (re-search-forward
              (concat "\\(^\\|[.!?][\"”]?[ \t]+\\)" (regexp-quote from) "\\_>")
              nil t)
        (replace-match (concat (match-string 1) to) t t)))))

;;; 3. The dictionary -------------------------------------------------------

(defcustom dictation-fixes
  '(;; Words dropped or doubled by the engine
    ("returning back" . "returning")
    ("took oath of" . "took an oath of")
    ("citizen of US" . "citizen of the US")
    ("armed forces of foreign state" . "armed forces of a foreign state")
    ;; Proper nouns and terms of art
    ("nationality act" . "Nationality Act")
    ("audi alterum partem" . "audi alteram partem")
    ("reed judicata" . "res judicata")
    ("mens rea" . "mens rea"))
  "Literal phrases replaced in dictated text, case-insensitively.
Add to this table as you notice errors; it is the only pass that carries
knowledge of the subject matter, and the only one worth growing."
  :type '(alist :key-type string :value-type string))

(defun dictation--phrase-regexp (phrase)
  "Regexp matching PHRASE as whole words, tolerating case differences."
  (let ((bounded (and (> (length phrase) 0)
                      (string-match-p "\\`[[:alnum:]]" phrase)
                      (string-match-p "[[:alnum:]]\\'" phrase))))
    (if bounded
        (concat "\\_<" (regexp-quote phrase) "\\_>")
      (regexp-quote phrase))))

(defun dictation--match-case (matched replacement)
  "Give REPLACEMENT the initial capitalisation of MATCHED."
  (if (and (> (length matched) 0)
           (let ((c (aref matched 0)))
             (and (>= c ?A) (<= c ?Z))))
      (concat (upcase (substring replacement 0 1)) (substring replacement 1))
    replacement))

(defun dictation--apply-dictionary ()
  "Replace the phrases in `dictation-fixes', keeping the text's capitalisation."
  (save-excursion
    (let ((case-fold-search t))
      (pcase-dolist (`(,from . ,to) dictation-fixes)
        (goto-char (point-min))
        (let ((regexp (dictation--phrase-regexp from)))
          (while (re-search-forward regexp nil t)
            (replace-match (dictation--match-case (match-string 0) to) t t)))))))

;;; 3b. Spoken markup ------------------------------------------------------
;;
;; Phrases that stand in for Org syntax.  This is deliberately data, not code:
;; to add your own, add a row.  The left-hand side is what you say, the
;; right-hand side is what is inserted, and both are literal strings -- no
;; regexp escaping, so a backslash means a backslash.
;;
;; From `init.el', without touching this file:
;;
;;   (add-to-list 'dictation-spoken-markup '("org heading" . "\n\n* "))
;;
;; The short forms "begin quote" / "end quote" are here because they are the
;; natural thing to say.  Delete those two rows if you ever dictate the word
;; "quote" as ordinary text.

(defcustom dictation-spoken-markup
  '(("org quote begin"   . "\n\n#+begin_quote\n")
    ("org quote end"     . "\n#+end_quote\n\n")
    ("begin quote"       . "\n\n#+begin_quote\n")
    ("end quote"         . "\n#+end_quote\n\n")
    ("org example begin" . "\n\n#+begin_example\n")
    ("org example end"   . "\n#+end_example\n\n")
    ("org source begin"  . "\n\n#+begin_src\n")
    ("org source end"    . "\n#+end_src\n\n")
    ("org verse begin"   . "\n\n#+begin_verse\n")
    ("org verse end"     . "\n#+end_verse\n\n"))
  "Spoken phrases replaced by Org markup.
Each entry is (WHAT YOU SAY . WHAT IS INSERTED).  Matching ignores case;
the replacement is inserted exactly as written."
  :type '(alist :key-type string :value-type string))

(defun dictation--apply-literal-table (table)
  "Replace each spoken phrase in TABLE, ignoring case, verbatim.
The spaces *after* the phrase are swallowed, so a replacement has to bring
its own spacing -- which is what block markers do (they end in a newline).
Without that, \"said begin quote the Court\" leaves a space at the end of
the line above the block and one at the start of the line below it."
  (save-excursion
    (let ((case-fold-search t))
      (pcase-dolist (`(,from . ,to) table)
        (goto-char (point-min))
        (let ((regexp (concat (dictation--phrase-regexp from) "[.,;:]?[ \t]*")))
          (while (re-search-forward regexp nil t)
            (replace-match to t t)))))))

(defun dictation--apply-spoken-markup ()
  "Turn spoken markup phrases into Org syntax."
  (dictation--apply-literal-table dictation-spoken-markup)
  ;; The space that used to sit before a phrase is now trailing whitespace.
  (delete-trailing-whitespace (point-min) (point-max))
  (dictation--squeeze-blank-lines (point-min)))

;;; 4. Spoken lists ---------------------------------------------------------
;;
;; The grammar, spoken inline with the text:
;;
;;   "numbered list"        open an ordered list
;;   "unnumbered list"      open a bulleted list ("bullet list" also works)
;;   "sub numbered list"    open a nested ordered list
;;   "sub unnumbered list"  open a nested bulleted list
;;   "end sublist"          close the innermost list
;;   "end list"             close every list; what follows is prose again
;;
;; Items.  Say "next bullet" to start a new bulleted item, which allows an
;; item to run to several sentences; with no spoken separator, each sentence
;; is an item.  ("next bullet" rather than "bullet" alone, so that the word
;; can still appear in the text -- "and a final bullet" -- without splitting
;; the list.)  A numbered list takes a new item at each spoken ordinal ("one",
;; "two" ...) and *ends* at the first sentence that has none, which is what
;; keeps the prose after a list out of it; if no ordinals are spoken at all,
;; each sentence is an item and the list ends at the next marker.
;;
;; The list inherits the indentation of the paragraph it replaces, and each
;; nested level is indented by the width of its parent's marker -- the
;; convention FINAL_NOTES.org uses: "- " gives two spaces, "1. " three.

(defconst dictation--ordinals
  '("one" "two" "three" "four" "five" "six" "seven" "eight" "nine" "ten")
  "Ordinal words that open an item of a numbered list.")

(defconst dictation--abbreviations
  '("No" "Art" "Arts" "s" "ss" "v" "cf" "ed" "eds" "para" "paras"
    "p" "pp" "r" "rr" "Ltd" "Co" "Inc" "Corp" "Mr" "Mrs" "Ms" "Dr" "St")
  "Words whose full stop does not end a sentence.")

(defconst dictation--list-marker-regexp
  (concat "\\_<"
          "\\(?:sub[ -]?\\(?:numbered\\|un[ -]?numbered\\|bullet\\(?:ed\\)?\\|unordered\\)"
          "[ \t]+list"
          "\\|numbered[ \t]+list"
          "\\|un[ -]?numbered[ \t]+list"
          "\\|\\(?:bullet\\(?:ed\\)?\\|unordered\\)[ \t]+list"
          "\\|end[ \t]+of[ \t]+\\(?:sub[ -]?list\\|list\\)"
          "\\|end[ \t]+sub[ -]?list"
          "\\|end[ \t]+list\\)"
          "\\_>"
          ;; A full stop after the command is the engine's punctuation, not
          ;; prose: "Unnumbered list. The CoC must be constituted."
          "[.,;:]?")
  "Regexp matching every spoken list marker.
The `sub' alternatives come first, so that \"sub numbered list\" is not read
as a top-level \"numbered list\".")

(defun dictation--line-indent (pos)
  "Return the leading whitespace of the line at POS, or \"\".
POS is read after widening, because the region usually starts after the
indentation, and inside a narrowed buffer `line-beginning-position' cannot
see it."
  (save-excursion
    (save-restriction
      (widen)
      (let ((indent (buffer-substring-no-properties
                     (progn (goto-char pos) (line-beginning-position))
                     pos)))
        (if (string-blank-p indent) indent "")))))

(defun dictation--list-spec (marker)
  "Return (KIND . ACTION) for the MARKER text that was matched.
KIND is `number' or `bullet'.  ACTION is `:reset' (a new top-level list),
`:push' (a nested list), `:pop' (end of a nested list) or `:end' (end of
every list)."
  (let ((text (downcase marker)))
    (cond
     ((string-match "end" text)
      (cons nil (if (string-match "sub" text) :pop :end)))
     ((string-match "sub" text)
      (cons (if (string-match "\\(?:un[ -]?numbered\\|bullet\\|unordered\\)" text)
                'bullet 'number)
            :push))
     (t
      (cons (if (string-match "\\(?:un[ -]?numbered\\|bullet\\|unordered\\)" text)
                'bullet 'number)
            :reset)))))

(defun dictation--abbreviation-p (text period)
  "Non-nil if the full stop at PERIOD in TEXT closes an abbreviation."
  (let* ((head (substring text 0 period))
         (word (save-match-data
                 (if (string-match "\\([[:alnum:].]*\\)\\'" head)
                     (match-string 1 head)
                   ""))))
    (or (string-match-p "\\`[[:upper:]]\\(?:\\.[[:upper:]]\\)*\\'" word)
        (member word dictation--abbreviations))))

(defun dictation--sentences (text)
  "Split TEXT into sentences as (START . SENTENCE) pairs.
Abbreviations and initials do not end a sentence."
  (let ((start 0) (pos 0) (len (length text)) (result nil))
    (while (and (< pos len)
                (string-match "\\([.!?]\\)[\"”']?\\(?:[ \t]+\\|\\'\\)" text pos))
      (let* ((period (match-beginning 1))
             (stop (match-end 0))
             (abbreviation (dictation--abbreviation-p text period)))
        (if abbreviation
            (setq pos stop)
          (let ((sentence (string-trim (substring text start stop))))
            (unless (string-empty-p sentence)
              (push (cons start sentence) result)))
          (setq start stop pos stop))))
    (let ((sentence (string-trim (substring text start))))
      (unless (string-empty-p sentence)
        (push (cons start sentence) result)))
    (nreverse result)))

(defun dictation--capitalise (string)
  "Return STRING with its first letter upcased."
  (let ((copy (copy-sequence string)))
    (when (string-match "[[:alpha:]]" copy)
      (setf (aref copy (match-beginning 0))
            (aref (upcase (substring copy (match-beginning 0)
                                     (1+ (match-beginning 0))))
                  0)))
    copy))

(defun dictation--starts-with-ordinal-p (sentence)
  "Non-nil if SENTENCE opens with a spoken ordinal."
  (save-match-data
    (string-match-p (concat "\\`" (regexp-opt dictation--ordinals t) "\\_>")
                    sentence)))

(defun dictation--list-item (sentence kind)
  "Return SENTENCE as one item of a list of KIND, ordinals and \"bullet\" removed."
  (dictation--capitalise
   (string-trim
    (cond
     ((eq kind 'number)
      (save-match-data
        (replace-regexp-in-string
         (concat "\\`" (regexp-opt dictation--ordinals t) "[ \t]+") "" sentence)))
     (t
      (save-match-data
        (replace-regexp-in-string "\\`bullet[ \t]+" "" sentence)))))))

(defun dictation--list-split (text kind)
  "Split TEXT into (ITEMS . LEFTOVER) for a list of KIND.

Three ways of finding the item boundaries, in order of precedence:

  - \"next bullet\" is a hard separator, so a bulleted item may run to several
    sentences and still be one item;
  - if the first item of a numbered list is spoken with an ordinal, the
    ordinals are the boundaries: everything between one ordinal and the next
    belongs to the same item, however many sentences it takes.  After the
    *last* spoken ordinal the list is over, so the first sentence that does
    not start with one -- and everything after it -- comes back as LEFTOVER.
    (A lost ordinal, one, two, four, ends the list at four's first
    non-ordinal sentence, which is the safe failure: nothing is swallowed.)
  - otherwise every sentence is an item."
  (let* ((sentences (dictation--sentences text))
         (ordinal-p (and (eq kind 'number)
                         (consp sentences)
                         (dictation--starts-with-ordinal-p (cdr (car sentences)))))
         (last-ordinal (and ordinal-p
                            (car (last (delq nil (mapcar
                                                  (lambda (sentence)
                                                    (and (dictation--starts-with-ordinal-p
                                                          (cdr sentence))
                                                         (car sentence)))
                                                  sentences))))))
         ;; The trailing [.,;:]? matters because the engine punctuates the
         ;; command itself: "next bullet. The second point".
         (separator "\\_<\\(?:next\\|new\\|another\\)[ \t]+bullets?\\_>[.,;:]?")
         (spoken-bullets (and (eq kind 'bullet)
                              (string-match-p separator text)))
         (items nil)
         (current nil)
         (leftover nil))
    (cond
     (spoken-bullets
      (dolist (chunk (split-string text separator t))
        (let ((item (string-trim chunk)))
          (unless (string-empty-p item)
            (push (dictation--capitalise item) items)))))
     (t
      (dolist (sentence sentences)
        (let ((start (car sentence))
              (body (cdr sentence)))
          (cond
           (leftover nil)
           ;; A new item.
           ((and ordinal-p (dictation--starts-with-ordinal-p body))
            (when current (push current items))
            (setq current (dictation--list-item body kind)))
           ;; Between this ordinal and the next: same item, however many
           ;; sentences it takes.
           ((and ordinal-p last-ordinal (< start last-ordinal))
            (if current
                (setq current (concat current " " body))
              (setq leftover (string-trim (substring text start)))))
           ;; After the last ordinal, or no ordinals spoken at all: a new item
           ;; for a list that is not numbered by voice, prose otherwise.
           (ordinal-p
            (when current (push current items))
            (setq current nil)
            (setq leftover (string-trim (substring text start))))
           (t
            (push (dictation--list-item body kind) items)))))
      ;; Anything still accumulating is the last item.
      (when current (push current items))))
    (cons (nreverse items) leftover)))

(defun dictation--list-width (stack)
  "Indentation contributed by the outer levels of STACK."
  (if (null stack)
      0
    (+ (if (eq (car (car stack)) 'number) 3 2)
       (dictation--list-width (cdr stack)))))

(defun dictation--list-line (stack base indent item)
  "Return one Org list line for ITEM, given the list STACK, BASE and INDENT."
  (let* ((kind (car (car stack)))
         (count (cdr (car stack)))
         (marker (if (eq kind 'number) (format "%d." count) "-")))
    (concat base indent marker " " item)))

(defun dictation--list-markers (start end)
  "Return markers between START and END as (BEG STOP . SPEC) triples."
  (save-excursion
    (goto-char start)
    (let (result)
      (while (re-search-forward dictation--list-marker-regexp end t)
        (let ((beg (match-beginning 0))
              (stop (match-end 0))
              (spec (dictation--list-spec (match-string 0))))
          (push (cons beg (cons stop spec)) result)))
      (nreverse result))))

(defun dictation--list-render (markers end base)
  "Return the Org list text for MARKERS, the last segment ending at END.
BASE is the indentation inherited from the paragraph."
  (let ((stack nil)
        (lines nil)
        (leftover nil))
    (while (and markers (not leftover))
      (let* ((this (car markers))
             (next (cadr markers))
             (stop (cadr this))
             (kind (car (cddr this)))
             (action (cdr (cddr this)))
             (segment-end (if next (car next) end))
             (text (buffer-substring-no-properties stop segment-end)))
        (pcase action
          (:reset (setq stack (list (cons kind 0))))
          (:push  (setq stack (cons (cons kind 0) stack)))
          (:pop   (when (cdr stack) (pop stack)))
          (:end   (setq stack nil)))
        ;; The text after a marker belongs to the level it opens *or returns
        ;; to*, so "end sublist" is followed by items of the parent's kind.
        (when stack
          (setq kind (car (car stack)))
          (unless (string-blank-p text)
            (pcase-let ((`(,items . ,rest) (dictation--list-split text kind)))
              (dolist (item items)
                (setf (cdr (car stack)) (1+ (cdr (car stack))))
                (push (dictation--list-line
                       stack base
                       (make-string (dictation--list-width (cdr stack)) ?\s)
                       item)
                      lines))
              (setq leftover rest))))
        (unless leftover (setq markers (cdr markers)))))
    (let ((body (mapconcat #'identity (nreverse lines) "\n")))
      (if leftover (concat body "\n\n" leftover) body))))

(defun dictation--squeeze-blank-lines (pos)
  "Collapse runs of blank lines from POS onwards."
  (save-excursion
    (goto-char pos)
    (while (re-search-forward "\n[ \t]*\n[ \t]*\n+" nil t)
      (replace-match "\n\n" t t))))

(defun dictation-list ()
  "Turn spoken list markers into Org lists, nested where asked.
See the grammar at the head of this section."
  (interactive)
  (save-excursion
    (goto-char (point-min))
    (let ((first (save-excursion
                   (and (re-search-forward dictation--list-marker-regexp nil t)
                        (match-beginning 0)))))
      (when first
        (let* ((base (dictation--line-indent first))
               (stop (or (save-excursion
                           (goto-char first)
                           (and (re-search-forward
                                 "\\_<end[ \t]+\\(?:of[ \t]+\\)?list\\_>[.,;:]?" nil t)
                                (match-end 0)))
                         (point-max)))
               (end (save-excursion (goto-char stop) (skip-chars-forward " \t")
                                    (point)))
               (body (dictation--list-render
                      (dictation--list-markers first end) end base)))
          (when body
            (goto-char first)
            (skip-chars-backward " \t")
            (let ((at (point))
                  (follows (save-excursion (goto-char end) (not (eobp)))))
              (delete-region at end)
              (goto-char at)
              (insert "\n\n" body (if follows "\n\n" "\n"))
              (dictation--squeeze-blank-lines at)
              ;; A list that opens the region should not push the buffer down.
              (when (= at (point-min))
                (save-excursion
                  (goto-char at)
                  (skip-chars-forward "\n")
                  (delete-region at (point))))
              ;; Nor leave trailing blank lines inside the region.
              (save-excursion
                (goto-char (point-max))
                (skip-chars-backward " \t\n")
                (delete-region (point) (point-max))))))))))

;;; 5. Case names in italics ------------------------------------------------

(defconst dictation--case-word "[A-Z][[:alnum:]'’&.-]*"
  "One capitalised word of a party name.")

(defconst dictation--case-join
  "\\(?:[ \t]+\\(?:of\\|&\\|de\\|la\\|du\\|von\\)\\)?"
  "Optional connector between words of a party name.
Deliberately excludes \"the\" and \"and\": both are ordinary words, and
allowing them makes \"State of Kerala the Court held\" one long match.")

(defconst dictation-case-regexp
  (concat "\\(" dictation--case-word
          "\\(" dictation--case-join "[ \t]*" dictation--case-word "\\)\\{0,3\\}"
          "[ \t]+v\\.?[ \t]+"
          dictation--case-word
          "\\(" dictation--case-join "[ \t]*" dictation--case-word "\\)\\{0,4\\}"
          "\\)")
  "Regexp matching \"X v Y\" as a case name.
Deliberately conservative: both sides begin with a capital, connectors are a
closed list, and the match ends at the first word that breaks the pattern.")

(defconst dictation-case-stopwords
  '("In" "The" "A" "An" "At" "On" "Of" "For" "See" "Cf" "Per" "Under"
    "Since" "After" "Before" "But" "And" "If" "To" "By" "As" "It" "This"
    "That" "These" "Those" "He" "She" "They")
  "Words that cannot open a case name in running text.
Without this, \"In Kesavananda Bharati v State of Kerala\" starts matching
at \"In\" and italicises the preposition as well.")

(defun dictation--split-case (raw)
  "Split RAW into a case name and the text to leave outside the italics.
Returns (NAME . TAIL).  The match is greedy by construction, so it ends up
holding the punctuation that closes the name and, sometimes, the word that
opens the next sentence: \"R v Brown. He\" has to become /R v Brown/. He.
Stopwords are trimmed before punctuation, since the full stop is only last
once \" He\" is out of the way."
  (let* ((words (split-string raw "[ \t]+" t))
         (tail ""))
    ;; A capitalised sentence opener swallowed by the greedy match.
    (while (and (> (length words) 1)
                (save-match-data
                  (member (car (last words)) dictation-case-stopwords)))
      (setq tail (concat " " (car (last words)) tail)
            words (butlast words)))
    ;; Then the punctuation that belongs outside the slashes.
    (let* ((last-word (car (last words)))
           (punct (save-match-data
                    (and (string-match "\\([.,;:]+\\)\\'" last-word)
                         (match-string 1 last-word)))))
      (when punct
        (setcar (last words)
                (substring last-word 0 (- (length last-word) (length punct))))
        (setq tail (concat punct tail))))
    (cons (string-join words " ") tail)))

(defun dictation-italicise-cases ()
  "Wrap \"X v Y\" in Org italics throughout the buffer.
Refuses matches that are already italic."
  (interactive)
  (save-excursion
    ;; [A-Z] must mean a capital, not "a letter": with case folding on, the
    ;; party names swallow the rest of the sentence.
    (let ((case-fold-search nil))
      (goto-char (point-min))
      (while (re-search-forward dictation-case-regexp nil t)
        ;; `split-string' and `string-match' clobber `match-data', and
        ;; `replace-match' then rewrites whatever they last matched.  So the
        ;; buffer positions are read first, and every form that runs a regexp
        ;; on a *string* is wrapped in `save-match-data'.
        (let* ((beg (match-beginning 0))
               (split (save-match-data (dictation--split-case (match-string 1))))
               (name (car split))
               (tail (cdr split))
               (already (save-match-data
                          (or (eq (char-before beg) ?/)
                              (string-match-p "/" name))))
               (stop (save-match-data
                       (member (car (split-string name "[ \t]+"))
                               dictation-case-stopwords))))
          (cond
           ;; Rejected for opening with a preposition: retry one character
           ;; along, so the real name inside the rejected match is found.
           (stop (goto-char (1+ beg)))
           (already nil)
           (t (replace-match (concat "/" name "/" tail) t t))))))))

(defun dictation-case-italics-preview ()
  "Highlight every `dictation-case-regexp' match without changing the text."
  (interactive)
  (require 'hi-lock)
  (hi-lock-face-buffer dictation-case-regexp 'hi-yellow))

;;; 6. Flags, not fixes -----------------------------------------------------

(defface dictation-flag
  '((((class color) (background light)) :background "light goldenrod yellow")
    (((class color) (background dark))  :background "dim yellow" :foreground "black")
    (t :underline t))
  "Face for a suspected dictation restart.")

(defconst dictation-flag-regexps
  (list
   ;; a word repeated: "the the"
   "\\_<\\([[:alpha:]]+\\)\\_>[ \t]+\\1\\_>"
   ;; two auxiliaries where one was meant: "was is", "have has"
   (concat "\\_<\\(?:was\\|were\\|is\\|are\\|am\\|has\\|have\\|had\\)\\_>[ \t]+"
           "\\_<\\(?:was\\|were\\|is\\|are\\|am\\|has\\|have\\|had\\)\\_>")
   ;; the same auxiliary again after a word or none: "is at is", "was is"
   (concat "\\_<\\(\\(?:was\\|were\\|is\\|are\\|am\\|has\\|have\\|had\\)\\)\\_>"
           "\\(?:[ \\t]+\\_<[[:alpha:]]+\\_>\\)\\{0,1\\}[ \\t]+\\1\\_>")
   ;; a broken restart of the subject: "he was he had voted"
   (concat "\\_<\\(he\\|she\\|they\\)\\_>[ \t]+"
           "\\(?:was\\|is\\|were\\|are\\|had\\|has\\|have\\)\\_>[ \t]+\\1\\_>"))
  "Patterns flagged for review rather than rewritten.")

(defun dictation-flag-disfluencies ()
  "Highlight suspected restarts in the buffer.  Returns the number flagged.
These are never rewritten: which half of the restart the speaker meant is a
question of meaning, and a regexp cannot answer it."
  (interactive)
  (remove-overlays (point-min) (point-max) 'dictation 'flag)
  (let ((count 0))
    (save-excursion
      (dolist (regexp dictation-flag-regexps)
        (goto-char (point-min))
        (while (re-search-forward regexp nil t)
          (let ((ov (make-overlay (match-beginning 0) (match-end 0))))
            (overlay-put ov 'dictation 'flag)
            (overlay-put ov 'face 'dictation-flag)
            (setq count (1+ count))))))
    (when (called-interactively-p 'interactive)
      (message "%d suspected restart%s flagged"
               count (if (= count 1) "" "s")))
    count))

;;; The pipeline ------------------------------------------------------------

(defun dictation-bounds ()
  "Return the bounds to operate on: the region, or the paragraph at point."
  (if (use-region-p)
      (list (region-beginning) (region-end))
    (list (save-excursion (backward-paragraph) (point))
          (save-excursion (forward-paragraph) (point)))))

(defun dictation-pipeline (beg end)
  "Rewrite the dictated text between BEG and END as legal prose.
Runs the deterministic passes, then flags restarts for review.  One
invocation is one undo entry, so a single \\`C-/' reverts the whole rewrite.

Indentation and line breaks are left exactly as they are: in an Org file the
indentation is structure (a subtree, a quote block, `org-indent-mode'), and
dictated text is one long line until you decide where it should break."
  (interactive (dictation-bounds))
  (let ((end (save-excursion (goto-char end) (skip-chars-backward "\n") (point))))
    (when (< beg end)
      (save-restriction
        (narrow-to-region beg end)
        (dictation--repair-spacing)
        (dictation--repair-omitted-subjects)
        (dictation--apply-dictionary)
        (dictation--apply-spoken-markup)
        (dictation-list)
        (dictation-italicise-cases)
        ;; No trailing blank lines left behind by the list pass.
        (save-excursion
          (goto-char (point-max))
          (skip-chars-backward " \t\n")
          (delete-region (point) (point-max))))))
  (dictation-flag-disfluencies))

(provide 'dictation)
;;; dictation.el ends here
