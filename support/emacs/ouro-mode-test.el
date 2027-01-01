;;; ouro-mode-test.el --- ouro-mode's faces checked in batch -*- lexical-binding: t; -*-

;; Run from the repository's root:
;;
;;   emacs -Q --batch -l support/emacs/ouro-mode-test.el
;;
;; Each check fontifies a program and asks the face of one token in it. Every module of lib/
;; and every fixture is fontified besides, which must end with no error.

;;; Code:

(setq coding-system-for-write 'utf-8)

(defconst ouro-test-here (file-name-directory (or load-file-name buffer-file-name))
  "The folder of this file, support/emacs/.")

(defconst ouro-test-root (expand-file-name "../.." ouro-test-here)
  "The repository's root.")

(add-to-list 'load-path ouro-test-here)
(require 'ouro-mode)

(defvar ouro-test-failures 0
  "The checks failed so far.")

(defun ouro-test-face (text needle &optional nth)
  "The face of the NTH occurrence of NEEDLE in TEXT, fontified by `ouro-mode'."
  (with-temp-buffer
    (insert text)
    (let ((ouro-input-method-on nil)) (ouro-mode))
    (font-lock-ensure)
    (goto-char (point-min))
    (dotimes (_ (or nth 1)) (search-forward needle))
    (get-text-property (match-beginning 0) 'face)))

(defun ouro-test-expect (text needle face &optional nth)
  "Check that the NTH NEEDLE in TEXT is in FACE."
  (let ((got (ouro-test-face text needle nth)))
    (unless (or (eq got face) (and (listp got) (memq face got)))
      (setq ouro-test-failures (1+ ouro-test-failures))
      (princ (format "FAIL %-22S in %-40S got %S\n" needle
                     (replace-regexp-in-string "\n" "⏎" (substring text 0 (min 40 (length text))))
                     got)))))

;; A definition: its name, its parameters over several lines, a record type's keys and binders
(let ((def "let between (beginning : Record a ↦ (?earliest : Date) ..) (ending : Date)\n  : Record\n  = doc \"x\"\n    type = \"TimeSpan\"\n"))
  (ouro-test-expect def "between" 'ouro-function-face)
  (ouro-test-expect def "beginning" 'ouro-parameter-face)
  (ouro-test-expect def "ending" 'ouro-parameter-face)
  (ouro-test-expect def "Record" 'ouro-type-face)
  (ouro-test-expect def "a ↦" 'ouro-property-face)
  (ouro-test-expect def "↦" 'ouro-type-operator-face)
  (ouro-test-expect def "?earliest" 'ouro-parameter-face)
  (ouro-test-expect def "type" 'ouro-property-face)
  (ouro-test-expect def "doc" 'ouro-keyword-face)
  (ouro-test-expect def "\"x\"" 'font-lock-string-face))

;; Untyped parameters, never keys though = follows them
(let ((f "let f x y = x + y\n"))
  (ouro-test-expect f "f" 'ouro-function-face)
  (ouro-test-expect f "x" 'ouro-parameter-face)
  (ouro-test-expect f "y" 'ouro-parameter-face)
  (ouro-test-expect f "+" 'ouro-operator-face))

;; A where's bindings, by their column, and a qualifier
(let ((w "let month (date : Line) : Record =\n  span begin (shift/forward_through begin (months 0))\n  where begin = date ++ \"-01\" :: Date\n        other = 2\n"))
  (ouro-test-expect w "date" 'ouro-parameter-face)
  (ouro-test-expect w "Line" 'ouro-type-face)
  (ouro-test-expect w "shift/" 'ouro-namespace-face)
  (ouro-test-expect w "begin" 'ouro-variable-face 3)
  (ouro-test-expect w "other" 'ouro-variable-face)
  (ouro-test-expect w "where" 'ouro-keyword-face)
  (ouro-test-expect w "::" 'ouro-type-operator-face)
  (ouro-test-expect w "0" 'ouro-number-face))

;; Keys of every shape, a reserved word as a key, and a prose's text
(let ((r "let catalogue : Document =\n  @id = \"https://x\"\n  crm:P2_has_type = 1e+2\n  sitter-null = true\n  the = 1\n  where = \"Amsterdam\"\n  note = prose | a \"quoted\" (* not *) word\n               | let in prose\n"))
  (ouro-test-expect r "catalogue" 'ouro-function-face)
  (ouro-test-expect r "Document" 'ouro-type-face)
  (ouro-test-expect r "@id" 'ouro-property-face)
  (ouro-test-expect r "crm:P2_has_type" 'ouro-property-face)
  (ouro-test-expect r "1e+2" 'ouro-number-face)
  (ouro-test-expect r "sitter-null" 'ouro-property-face)
  (ouro-test-expect r "true" 'ouro-constant-face)
  (ouro-test-expect r "the" 'ouro-property-face)
  (ouro-test-expect r "where" 'ouro-property-face)
  (ouro-test-expect r "quoted" 'ouro-prose-face)
  (ouro-test-expect r "let in" 'ouro-prose-face))

;; Imports, infix lines, refinements, fn, reserved words and escapes
(let ((m "import linked_art/base as base\ninfix left (+) (-) above (++)\nrefinement Positive (n : Number) = Gt 0 ∩ Number\nlet g = fn x (y : Number) => x |> array/length\nlet h = the\nlet i = λ\nlet k = Union\nlet s = \"a\\tb\"\n"))
  (ouro-test-expect m "linked_art/base" 'ouro-namespace-face)
  (ouro-test-expect m "as base" 'ouro-keyword-face)
  (ouro-test-expect m "left" 'ouro-keyword-face)
  (ouro-test-expect m "above" 'ouro-keyword-face)
  (ouro-test-expect m "Positive" 'ouro-type-face)
  (ouro-test-expect m "n :" 'ouro-parameter-face)
  (ouro-test-expect m "∩" 'ouro-type-operator-face)
  (ouro-test-expect m "fn" 'ouro-keyword-face)
  (ouro-test-expect m "x (" 'ouro-parameter-face)
  (ouro-test-expect m "y :" 'ouro-parameter-face)
  (ouro-test-expect m "|>" 'ouro-operator-face)
  (ouro-test-expect m "array/" 'ouro-namespace-face)
  (ouro-test-expect m "the" 'ouro-reserved-face)
  (ouro-test-expect m "λ" 'ouro-reserved-face)
  (ouro-test-expect "let n = null\n" "null" 'ouro-reserved-face)
  (ouro-test-expect "let null_result = 1\n" "null_result" 'ouro-function-face)
  (ouro-test-expect m "Union" 'ouro-reserved-face)
  (ouro-test-expect m "\\t" 'font-lock-escape-face))

;; Comments nest, and a prose written in one opens nothing; bars
(let ((c "(* a (* nested *) comment let *)\n(* a prose | inside *)\nlet a = [ 1 | 2 ]\n---\n"))
  (ouro-test-expect c "let" 'font-lock-comment-face)
  (ouro-test-expect c "let" 'ouro-keyword-face 2)
  (ouro-test-expect c "|" 'ouro-bar-face 2))

;; A maplet written |->, ↦ in ASCII: its key a key, its sign a type's, and its | no bar
(let ((r "let f (r : Record a |-> Text; b |-> Number ..) = r\n"))
  (ouro-test-expect r "a |->" 'ouro-property-face)
  (ouro-test-expect r "b |->" 'ouro-property-face)
  (ouro-test-expect r "|->" 'ouro-type-operator-face)
  (ouro-test-expect r "|->" 'ouro-type-operator-face 2))

;; The input method types ↦ by its TeX name and by its ASCII spelling, and ⊢ still by |-
(dolist (typed '(("\\mapsto" . ?↦) ("\\|->" . ?↦) ("\\|-" . ?⊢)))
  (with-temp-buffer
    (activate-input-method "ouro")
    (let ((got (car (quail-lookup-key (car typed)))))
      (unless (equal got (cdr typed))
        (setq ouro-test-failures (1+ ouro-test-failures))
        (princ (format "FAIL input %S typed %S\n" (car typed) got))))))

;; Every module of lib/ and every fixture fontifies with no error
(let ((start (float-time))
      (files 0))
  (dolist (file (append (directory-files-recursively (expand-file-name "lib" ouro-test-root) "\\.ouro\\'")
                        (directory-files-recursively (expand-file-name "test/fixtures" ouro-test-root)
                                                     "\\.ouro\\'")))
    (with-temp-buffer
      (insert-file-contents file)
      (let ((ouro-input-method-on nil)) (ouro-mode))
      (condition-case err
          (font-lock-ensure)
        (error (setq ouro-test-failures (1+ ouro-test-failures))
               (princ (format "ERROR %s: %S\n" file err)))))
    (setq files (1+ files)))
  (princ (format "%d modules fontified in %.1fs\n" files (- (float-time) start))))

(princ (if (zerop ouro-test-failures) "all passed\n" (format "%d failed\n" ouro-test-failures)))
(kill-emacs (if (zerop ouro-test-failures) 0 1))

;;; ouro-mode-test.el ends here
