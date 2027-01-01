;;; ouro-mode.el --- Major mode for Ouro -*- lexical-binding: t; -*-

;; Author: Shiloh Alleyne
;; Version: 0.10.0.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: languages
;; URL: https://github.com/protocol-oberon/ouro

;;; Commentary:

;; Highlighting for Ouro 0.10, read from the specification's Lexical structure and Grammar
;; (docs/spec.org).  Highlighting only: a block's column is its meaning, by the offside rule,
;; so the buffer is indented as written.
;;
;; The faces are named after the Language Server Protocol's semantic token types, keyword,
;; type, parameter, variable, property, namespace, function, operator and number, so that
;; once `ouro lsp' gives semantic tokens the server's answers fall on the same faces, and a
;; theme set for one reads the same for the other.  The mode alone does what the tokens and
;; their place say: keywords, literals, operators and signs, a name's case, a definition's
;; name and parameters, a where's bindings, keys where a pair or a maplet begins.  What a
;; name in an expression stands for, a parameter or a procedure, a type variable or a
;; singleton, is the server's to say.
;;
;; The words a name may not take, kept for forms to come or, as null, refused for good, are in
;; `ouro-reserved-face'.
;; The ouro input method types \in as ∈, \cup as ∪, and the rest of Ouro's signs by their
;; TeX names; C-\ turns it off and on.
;;
;; To use it, put this file on `load-path' and require it, or, in Doom Emacs:
;;
;;   (use-package! ouro-mode
;;     :load-path "~/path/to/folder"
;;     :mode ("\\.ouro\\'" . ouro-mode))
;;
;; An Org source block written #+begin_src ouro is highlighted by it too.

;;; Code:

(require 'quail)

(defgroup ouro nil
  "Ouro, an ontological elaborator."
  :group 'languages
  :prefix "ouro-")


;;;; Faces

(defface ouro-keyword-face '((t :inherit font-lock-keyword-face))
  "Face for Ouro's keywords, let, where, fn and the rest.  The LSP's keyword.")

(defface ouro-constant-face '((t :inherit font-lock-constant-face))
  "Face for true, false and empty.")

(defface ouro-function-face '((t :inherit font-lock-function-name-face))
  "Face for the name a let defines.  The LSP's function, as a definition.")

(defface ouro-parameter-face '((t :inherit font-lock-variable-name-face))
  "Face for a parameter, and a binder, ?x and ?..rest.  The LSP's parameter.")

(defface ouro-variable-face '((t :inherit font-lock-variable-name-face))
  "Face for a where's bindings.  The LSP's variable.")

(defface ouro-property-face '((t :inherit font-lock-property-name-face))
  "Face for a key, of a pair or a maplet.  The LSP's property.")

(defface ouro-type-face '((t :inherit font-lock-type-face))
  "Face for a type's name, Aat-Term, and a refinement's.  The LSP's type.")

(defface ouro-namespace-face '((t :inherit font-lock-preprocessor-face))
  "Face for a module imported, and a qualifier, array/.  The LSP's namespace.")

(defface ouro-operator-face '((t :inherit font-lock-operator-face))
  "Face for operators and the grammar's signs.  The LSP's operator.")

(defface ouro-type-operator-face '((t :inherit ouro-operator-face :weight bold))
  "Face for ::, which asserts, ∈, which asks, and ∪ ∩ ∖ between types.")

(defface ouro-number-face '((t :inherit font-lock-number-face))
  "Face for numbers.  The LSP's number.")

(defface ouro-reserved-face '((t :inherit font-lock-warning-face))
  "Face for a word or sign no name may take: kept for a form to come, or null.")

(defface ouro-prose-face '((t :inherit font-lock-doc-face :slant italic))
  "Face for a prose's text, all of it, from its bar to the end of its line.")

(defface ouro-bar-face '((t :inherit font-lock-punctuation-face))
  "Face for the bars, | and ---, of a prose, a case and an array.")


;;;; The words and signs of Lexical structure

(defconst ouro-keywords
  '("let" "refinement" "import" "export" "infix" "doc" "prose" "include" "where" "with"
    "fn" "and" "or" "in" "otherwise")
  "The keywords, which no value name may be.
true, false and empty are constants.")

(defconst ouro-reserved-words
  '("the" "members" "absurd" "establish" "admitted" "doctest" "subset" "negate" "λ")
  "The words kept for forms to come.")

(defconst ouro-refused-words '("null")
  "The words refused as a value or a name for good: Ouro has no null.
A name only beginning with one, null_result, is a name.")

(defconst ouro-reserved-types
  '("Union" "Intersect" "Setminus" "Unions" "Intersections" "Some" "Wkt" "Grapheme"
    "Code-Point" "Nfc" "Language" "Shape" "Finite" "Module")
  "The type names kept for built-in refinements to come.")

(defconst ouro-reserved-signs '("⊕" "⊔" "⊎" "⊢" "⊆" "~" "⋃" "⋂" "∀" "∃")
  "The signs kept for forms to come.")

(defconst ouro-type-signs '("::" "∈" "∪" "∩" "∖" "↦")
  "The signs that assert, ask, join types, and map a key to its type.")

(defconst ouro--operator-run
  "[-+*/<>=!&^%~?@$.:∈∪∩∖↦⊆⊕⊔⊎⊢⋃⋂∀∃¬∧∨≠≤≥]+"
  "A run of operator characters: an operator, or one of the grammar's signs.")

(defconst ouro--value-name "[[:lower:]_][[:alnum:]_']*"
  "A value name: snake_case, a lower-case letter of any script first.")

(defconst ouro--type-name "[[:upper:]][[:alnum:]]*\\(?:-[[:upper:]][[:alnum:]]*\\)*"
  "A type name: Big-Kebab-Case, every part capitalised.")

(defconst ouro--key "[[:lower:]_@][[:alnum:]_@:-]*"
  "A key: a lower-case letter, _ or @, then letters, digits, _ and :.
Its parts may be joined by -.")

(defun ouro--words (words)
  "A regexp matching any of WORDS as a whole symbol, in group 1."
  (concat "\\_<\\(" (regexp-opt words) "\\)\\_>"))


;;;; Syntax

(defvar ouro-mode-syntax-table
  (let ((table (make-syntax-table)))
    ;; (* ... *) is a comment, nested; ( and ) are parentheses besides
    (modify-syntax-entry ?\( "()1n" table)
    (modify-syntax-entry ?\) ")(4n" table)
    (modify-syntax-entry ?* ". 23n" table)
    (modify-syntax-entry ?\[ "(]" table)
    (modify-syntax-entry ?\] ")[" table)
    ;; A name holds _ and ', a type or a key -, a qualified name /
    (modify-syntax-entry ?_ "w" table)
    (modify-syntax-entry ?' "w" table)
    (modify-syntax-entry ?- "_" table)
    (modify-syntax-entry ?/ "_" table)
    (modify-syntax-entry ?@ "_" table)
    (modify-syntax-entry ?\" "\"" table)
    (modify-syntax-entry ?\\ "\\" table)
    (dolist (char (string-to-list "?∈∪∩∖⊆⊕⊔⊎⊢⋃⋂∀∃¬∧∨=<>+|:;.!&^%~$,"))
      (modify-syntax-entry char "." table))
    table)
  "Syntax table for `ouro-mode'.")

;; A prose's lines are text to Ouro, whatever they hold, so each is a string to Emacs, from its
;; bar to its last character: no word in it is a keyword, and a quote or a (* in it opens
;; nothing.  Its first bar follows prose, and each line after whose bar stands in that bar's
;; column continues it.

(defun ouro--prose-line ()
  "Make the bar at point and the text after it, to the line's end, one string."
  (let ((last (1- (line-end-position))))
    (when (> last (point))
      (put-text-property (point) (1+ (point)) 'syntax-table (string-to-syntax "|"))
      (put-text-property last (1+ last) 'syntax-table (string-to-syntax "|")))))

(defun ouro--propertize (start end)
  "Make the lines of each prose between START and END strings.
A prose written in a comment or a text is part of it, and opens nothing."
  (goto-char start)
  (while (re-search-forward "\\_<prose[ \t]+\\(|\\)" end t)
    (unless (nth 8 (save-excursion (syntax-ppss (match-beginning 0))))
      (goto-char (match-beginning 1))
      (let ((column (current-column))
            (more t))
        (while more
          (ouro--prose-line)
          (forward-line 1)
          (setq more (and (not (eobp))
                          (= (move-to-column column) column)
                          (eq (char-after) ?|)
                          (save-excursion (skip-chars-backward " \t") (bolp)))))))))

(defun ouro--extend-to-prose (start end)
  "Widen START and END over the bar lines around them.
So a prose is always read from its first line."
  (let ((new-start (save-excursion
                     (goto-char start)
                     (beginning-of-line)
                     (while (and (looking-at "[ \t]*|") (zerop (forward-line -1))))
                     (point)))
        (new-end (save-excursion
                   (goto-char end)
                   (while (and (zerop (forward-line 1)) (looking-at "[ \t]*|")))
                   (line-end-position))))
    (unless (and (= new-start start) (= new-end end))
      (cons (min new-start start) (max new-end end)))))

(defun ouro--syntactic-face (state)
  "The face of the string or comment STATE begins.
A prose's text is in `ouro-prose-face', a string's in the string face."
  (pcase (nth 3 state)
    ('t 'ouro-prose-face)
    ('nil 'font-lock-comment-face)
    (_ 'font-lock-string-face)))

(defun ouro--in-text-p (&optional pos)
  "Whether POS, or point, is in a text, a prose or a comment."
  (save-excursion (nth 8 (syntax-ppss (or pos (point))))))


;;;; Highlighting by place

(defvar font-lock-beg)
(defvar font-lock-end)

(defun ouro--extend-to-declaration ()
  "Widen the region font-lock reads back to its declaration's first line.
A definition's parameters may run over several lines, read from its let.
At most 200 lines back, so a long record is never read from its top each time."
  (save-excursion
    (goto-char font-lock-beg)
    (beginning-of-line)
    (let ((lines 0))
      (while (and (not (bobp)) (< lines 200) (looking-at "[ \t]\\|$"))
        (forward-line -1)
        (setq lines (1+ lines))))
    (when (< (point) font-lock-beg)
      (setq font-lock-beg (point))
      t)))

(defun ouro--face (start end face)
  "Give START to END FACE, unless a face is there already."
  (unless (text-property-not-all start end 'face nil)
    (put-text-property start end 'face face)))

(defun ouro--parameters (bound stop)
  "Give each parameter from point to BOUND its face, up to a sign STOP matches.
An untyped parameter is a value name, a typed one (name : Type), whose name
is a type's when it is capitalised."
  (let ((more t))
    (while more
      (skip-chars-forward " \t\n")
      (cond
       ((or (>= (point) bound) (looking-at stop) (ouro--in-text-p))
        (setq more nil))
       ((looking-at (concat "(\\s-*\\(" ouro--value-name "\\|" ouro--type-name "\\)\\s-*:[^:]"))
        (ouro--face (match-beginning 1) (match-end 1)
                    (if (string-match-p "\\`[[:upper:]]" (match-string 1))
                        'ouro-type-face
                      'ouro-parameter-face))
        (goto-char (or (ignore-errors (scan-lists (point) 1 0)) bound)))
       ((looking-at (concat ouro--value-name "\\_>"))
        (ouro--face (match-beginning 0) (match-end 0) 'ouro-parameter-face)
        (goto-char (match-end 0)))
       (t (setq more nil))))))

(defun ouro--fontify-definitions (limit)
  "Give each definition's name and parameters up to LIMIT their faces.
A let's name is a function's, a refinement's a type's; its parameters run to
its : or its =, over as many lines as they take."
  (while (re-search-forward
          (concat "^\\(?:let\\s-+\\(([^)\n]*)\\|" ouro--value-name "\\)"
                  "\\|refinement\\s-+\\(" ouro--type-name "\\)\\)")
          limit t)
    (if (match-beginning 1)
        (ouro--face (match-beginning 1) (match-end 1) 'ouro-function-face)
      (ouro--face (match-beginning 2) (match-end 2) 'ouro-type-face))
    (save-excursion
      (ouro--parameters (min (point-max) (+ (point) 4000)) "[:=]")))
  nil)

(defun ouro--fontify-lambdas (limit)
  "Give each fn's parameters up to LIMIT their faces, up to its =>."
  (while (re-search-forward "\\_<fn\\_>" limit t)
    (unless (ouro--in-text-p (match-beginning 0))
      (save-excursion (ouro--parameters (min (point-max) (+ (point) 2000)) "=>"))))
  nil)

(defun ouro--fontify-wheres (limit)
  "Give each where's bindings up to LIMIT their face.
A where's block is its bindings at one column, the column of the first, on its
own line or on the lines below; a deeper line goes on the binding above."
  (while (re-search-forward "\\_<where\\_>" limit t)
    (unless (ouro--in-text-p (match-beginning 0))
      (save-excursion
        (skip-chars-forward " \t")
        (when (eolp)
          (forward-line 1)
          (skip-chars-forward " \t\n"))
        (let ((column (current-column))
              (more t))
          (while more
            (when (looking-at (concat "\\(" ouro--value-name "\\)\\s-*=\\(?:[^=>]\\|$\\)"))
              (ouro--face (match-beginning 1) (match-end 1) 'ouro-variable-face))
            ;; The next line at the block's column, past the deeper lines of this binding
            (forward-line 1)
            (while (and (not (eobp)) (looking-at "[ \t]*$\\|[ \t]*(\\*")
                        (zerop (forward-line 1))))
            (skip-chars-forward " \t")
            (while (and (not (eobp)) (> (current-column) column))
              (forward-line 1)
              (skip-chars-forward " \t"))
            (setq more (and (not (eobp)) (= (current-column) column))))))))
  nil)

(defun ouro--operator-face (run)
  "The face of the operator or sign RUN."
  (cond ((member run ouro-reserved-signs) 'ouro-reserved-face)
        ((member run ouro-type-signs) 'ouro-type-operator-face)
        (t 'ouro-operator-face)))

(defun ouro--bar (limit)
  "Find the next bar up to LIMIT: a lone | or ---.
Never |> nor |->, and never a | in a prose's text or a comment."
  (let (found)
    (while (and (not found) (re-search-forward "---\\||[^->]\\||-[^>]\\||-?$" limit t))
      (let ((bar-end (if (eq (char-after (match-beginning 0)) ?|)
                         (1+ (match-beginning 0))
                       (match-end 0))))
        (goto-char bar-end)
        (unless (save-match-data (ouro--in-text-p (match-beginning 0)))
          (set-match-data (list (match-beginning 0) bar-end))
          (setq found t))))
    found))

(defun ouro--escape (limit)
  "Find the next escape in a text up to LIMIT, \\n or \\u{e9}."
  (let (found)
    (while (and (not found)
                (re-search-forward "\\\\\\(?:[ntr\"\\\\]\\|u{[[:xdigit:]]+}\\)" limit t))
      (when (eq (nth 3 (save-excursion (syntax-ppss (match-beginning 0)))) ?\")
        (setq found t)))
    found))

(defconst ouro-font-lock-keywords
  `(;; The bars, over a prose's text too, whose first bar is its string's opening
    (ouro--bar 0 'ouro-bar-face t)
    (ouro--escape 0 'font-lock-escape-face prepend)

    ;; By place: a definition's name and parameters, a fn's, a where's bindings
    (ouro--fontify-definitions)
    (ouro--fontify-lambdas)
    (ouro--fontify-wheres)

    ;; Keys: where a pair begins, a line's first word, or after ( or ; or with, before = and
    ;; never == or =>; a maplet's, before ↦ or |->; and the key Has takes
    (,(concat "\\(?:^\\|[(;]\\)[ \t]*\\(" ouro--key "\\)[ \t]*=\\(?:[^=>]\\|$\\)")
     1 'ouro-property-face)
    (,(concat "\\_<with\\s-+\\(" ouro--key "\\)") 1 'ouro-property-face)
    (,(concat "\\(" ouro--key "\\)[ \t]*\\(?:↦\\||->\\)") 1 'ouro-property-face)
    (,(concat "\\_<Has\\s-+\\(" ouro--key "\\)") 1 'ouro-property-face)

    ;; The module an import names, its as, and an infix line's words
    ("^import\\s-+\\([[:alnum:]_'/]+\\)" 1 'ouro-namespace-face)
    ("^import\\_>" ("\\_<as\\_>" (line-end-position) nil (0 'ouro-keyword-face)))
    ("^infix\\_>" ("\\_<\\(left\\|right\\|none\\|above\\|below\\)\\_>" (line-end-position) nil
                   (1 'ouro-keyword-face)))

    ;; Binders, ?x and ?..rest, and the name a set-builder binds, <x ∈ T : e>
    (,(concat "\\?\\(?:\\.\\.\\)?" ouro--value-name) 0 'ouro-parameter-face)
    (,(concat "<\\s-*\\(" ouro--value-name "\\)\\s-*\\(?:∈\\|\\_<in\\_>\\)") 1 'ouro-parameter-face)

    ;; The words and type names kept for forms to come, and null, which Ouro never has
    (,(ouro--words ouro-reserved-words) 1 'ouro-reserved-face)
    (,(ouro--words ouro-refused-words) 1 'ouro-reserved-face)
    (,(ouro--words ouro-reserved-types) 1 'ouro-reserved-face)

    ;; Keywords and the constants
    (,(ouro--words ouro-keywords) 1 'ouro-keyword-face)
    ("\\_<\\(?:true\\|false\\|empty\\)\\_>" 0 'ouro-constant-face)

    ;; A name's qualifier, array/ in array/length and base/ in base/Aat-Term
    (,(concat "\\_<\\(" ouro--value-name "\\(?:/" ouro--value-name "\\)*/\\)") 1 'ouro-namespace-face)

    ;; Types: a capitalised name
    (,(concat "\\_<\\(" ouro--type-name "\\)\\_>") 1 'ouro-type-face)

    ;; Numbers, an exponent's sign among them
    ("\\_<[0-9]+\\(?:\\.[0-9]+\\)?\\(?:[eE][-+]?[0-9]+\\)?\\_>" 0 'ouro-number-face)

    ;; A maplet's sign in ASCII, threading, then every other run of operator characters, sign
    ;; or operator
    ("|->" 0 'ouro-type-operator-face)
    ("|>" 0 'ouro-operator-face)
    (,ouro--operator-run 0 (ouro--operator-face (match-string 0))))
  "Highlighting for `ouro-mode'.")


;;;; Input

;; The symbols of logic and sets, typed by name after a backslash, as in TeX: \in is ∈.  Only
;; Ouro's own, since TeX's input method also writes _l as a subscript, and _label is a key.
;; It works everywhere, docs and prose included.  A backslash that completes no name is typed
;; as it is, so "\n" and "\"" are; ¬ is \neg, not \not, which "\nothing" would begin.

(defcustom ouro-input-method-on t
  "Whether `ouro-mode' turns on the ouro input method, which types \\in as ∈.
\\[toggle-input-method] turns it off and on in a buffer."
  :type 'boolean)

(quail-define-package
 "ouro" "UTF-8" "∈" t
 "Ouro's symbols of logic and sets, typed by name after a backslash: \\in is ∈."
 nil t nil nil nil nil nil nil nil nil t)

(quail-define-rules
 ("\\|-" ?⊢) ("\\vdash" ?⊢) ("\\in" ?∈) ("\\mapsto" ?↦) ("\\|->" ?↦)
 ("\\cup" ?∪) ("\\cap" ?∩) ("\\setminus" ?∖) ("\\subseteq" ?⊆)
 ("\\bigcup" ?⋃) ("\\bigcap" ?⋂)
 ("\\neg" ?¬) ("\\and" ?∧) ("\\or" ?∨) ("\\all" ?⋀) ("\\any" ?⋁)
 ("\\forall" ?∀) ("\\exists" ?∃) ("\\nexists" ?∄)
 ("\\lambda" ?λ) ("\\fn" ?λ))


;;;; The mode

(defvar ouro-imenu-generic-expression
  `(("Definitions" ,(concat "^let\\s-+\\(([^)\n]*)\\|" ouro--value-name "\\)") 1)
    ("Refinements" ,(concat "^refinement\\s-+\\(" ouro--type-name "\\)") 1))
  "The definitions `imenu' lists.")

;;;###autoload
(define-derived-mode ouro-mode prog-mode "Ouro"
  "Major mode for Ouro, its ML surface of 0.10.

\\{ouro-mode-map}"
  :syntax-table ouro-mode-syntax-table
  (setq-local font-lock-defaults
              '(ouro-font-lock-keywords nil nil nil nil
                (font-lock-syntactic-face-function . ouro--syntactic-face)))
  (setq-local font-lock-multiline t)
  (add-hook 'font-lock-extend-region-functions #'ouro--extend-to-declaration nil t)
  (setq-local syntax-propertize-function #'ouro--propertize)
  (add-hook 'syntax-propertize-extend-region-functions #'ouro--extend-to-prose nil t)
  (setq-local comment-start "(* ")
  (setq-local comment-end " *)")
  (setq-local comment-start-skip "(\\*+\\s-*")
  (setq-local indent-tabs-mode nil)
  (setq-local tab-width 8)
  (setq-local imenu-generic-expression ouro-imenu-generic-expression)
  (setq-local default-input-method "ouro")
  (when ouro-input-method-on
    (activate-input-method "ouro")))

;; The ML mode's name before 0.10, when the Lisp kept ouro-mode
;;;###autoload
(defalias 'ouro-ml-mode #'ouro-mode)

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.ouro\\'" . ouro-mode))

(provide 'ouro-mode)

;;; ouro-mode.el ends here
