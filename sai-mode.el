;;; sai-mode.el --- Major mode for the Sai programming language -*- lexical-binding: t; -*-

;; Author: Yubai Wu
;; Version: 0.2.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: languages

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A major mode for editing Sai source files (`.sai').
;;
;; Sai is a statically typed, brace-delimited language compiled through
;; LLVM.  This mode provides:
;;
;; - syntax highlighting (keywords, types, definitions, decorators, numbers,
;;   escapes, and the `{expression}' parts of interpolated strings `$"..."')
;; - indentation (brace/bracket based, with continuation lines), for a `{'
;;   at the end of a line or on a line of its own
;; - comment support (`//', `/* */' and `///' doc comments)
;; - imenu, beginning/end-of-defun
;; - `sai run' / `sai check' / `sai build' / `sai test' through `compile',
;;   with error navigation for compiler diagnostics and runtime stack traces
;; - formatting with `sai fmt'
;; - a Flymake backend running `sai check'
;; - an inferior REPL (`run-sai') with commands to send code to it
;;
;; Setup:
;;
;;   (add-to-list 'load-path "/path/to/sai-mode")
;;   (require 'sai-mode)
;;   (add-hook 'sai-mode-hook #'flymake-mode)   ; optional

;;; Code:

(require 'rx)
(require 'compile)
(require 'comint)
(require 'flymake)

(defgroup sai nil
  "Major mode for the Sai programming language."
  :group 'languages
  :prefix "sai-")

(defcustom sai-indent-offset 4
  "Number of columns for each indentation level in Sai code."
  :type 'integer
  :safe #'integerp)

(defcustom sai-program "sai"
  "The Sai executable, used to run, check, build and start the REPL."
  :type 'string)

(defcustom sai-repl-arguments nil
  "Extra arguments passed to `sai-program' when starting the REPL."
  :type '(repeat string))

(defface sai-interpolation-face
  '((t :inherit default))
  "Face for the expression parts `{...}' of interpolated strings.")

(defface sai-interpolation-delimiter-face
  '((t :inherit font-lock-misc-punctuation-face :weight bold))
  "Face for the braces delimiting expressions in interpolated strings.")

;;;; Vocabulary

(defconst sai-keywords
  '("func" "async" "await" "let" "mut" "pub" "if" "else" "match" "while"
    "for" "in" "return" "break" "continue" "struct" "enum" "interface" "impl"
    "type" "use" "as" "extern" "c_struct" "self")
  "Reserved words of Sai (besides `true' and `false').")

(defconst sai-builtin-types
  '("int" "i8" "i16" "i32" "i64" "u8" "u16" "u32" "u64"
    "float" "f32" "f64" "bool" "string" "char" "unit" "never")
  "Builtin scalar types of Sai.")

(defconst sai-builtin-functions
  '("print" "println" "eprint" "eprintln" "panic" "dbg" "debug" "same"
    "range" "wrap" "compare" "assert" "assert_eq" "assert_ne"
    "checked_add" "checked_sub" "checked_mul" "checked_div" "checked_rem"
    "saturating_add" "saturating_sub" "saturating_mul" "saturating_div"
    "div_euclid" "rem_euclid")
  "Builtin and prelude functions highlighted as builtins when called.")

(defconst sai--ident-re (rx (any alpha "_") (* (any alnum "_")))
  "Regexp matching a Sai identifier.")

(defconst sai--defun-re
  (rx line-start
      (or "@"
          (seq (? "pub" (+ space)) (? "async" (+ space))
               (or "func" "struct" "enum" "interface" "impl" "type" "extern"
                   "c_struct")
               symbol-end)))
  "Regexp matching the start of a top-level definition (a \"defun\").
A definition with decorators starts at the first of them.")

;;;; Syntax table

(defvar sai-mode-syntax-table
  (let ((table (make-syntax-table)))
    ;; Comments: `//' to end of line and non-nesting `/* */'.
    (modify-syntax-entry ?/ ". 124b" table)
    (modify-syntax-entry ?* ". 23" table)
    (modify-syntax-entry ?\n "> b" table)
    (modify-syntax-entry ?\r "> b" table)
    ;; Strings and chars.
    (modify-syntax-entry ?\" "\"" table)
    (modify-syntax-entry ?\' "\"" table)
    (modify-syntax-entry ?\\ "\\" table)
    ;; Identifiers.
    (modify-syntax-entry ?_ "_" table)
    ;; `$' prefixes an interpolated string.
    (modify-syntax-entry ?$ "'" table)
    ;; Operators and punctuation.
    (dolist (c '(?+ ?- ?= ?< ?> ?& ?| ?^ ?% ?! ?~ ?? ?: ?. ?, ?\;))
      (modify-syntax-entry c "." table))
    table)
  "Syntax table for `sai-mode'.")

;;;; Interpolated strings

;; `$"text {expr} text"': the expressions may contain string literals of
;; their own (`$"{f("x")}"'), which would confuse the plain syntax table.
;; The opening and closing quotes of each interpolated string get
;; generic-string syntax, so quotes inside are ordinary characters, and the
;; `{expr}' ranges are marked with the `sai-interpolation' property for
;; highlighting.  Like the lexer, an interpolated string ends at the end
;; of its line.

(defun sai--skip-quoted (quote limit)
  "Skip a string or char literal whose opening QUOTE has been read.
Stop before LIMIT or at the end of the line.  Return non-nil if the
literal was closed."
  (let (closed)
    (while (and (not closed) (< (point) limit) (not (eolp)))
      (let ((c (char-after)))
        (forward-char)
        (cond ((eq c ?\\) (unless (eolp) (forward-char)))
              ((eq c quote) (setq closed t)))))
    closed))

(defun sai--scan-interpolation (limit)
  "Scan an interpolated string whose `$\"' has just been read, up to LIMIT.
Return (END . EXPRS), END being the position after the closing quote and
EXPRS a list of (START . END) ranges of the `{...}' parts including their
braces, or nil if the string is unterminated."
  (let (exprs end)
    (catch 'done
      (while (< (point) limit)
        (let ((c (char-after)))
          (cond
           ((or (null c) (eq c ?\n)) (throw 'done nil))
           ((eq c ?\") (forward-char) (setq end (point)) (throw 'done nil))
           ((eq c ?\\) (forward-char) (unless (eolp) (forward-char)))
           ((and (memq c '(?{ ?})) (eq (char-after (1+ (point))) c))
            (forward-char 2))
           ((eq c ?{)
            (let ((open (point)) (depth 0) closed)
              (forward-char)
              (while (and (not closed) (< (point) limit) (not (eolp)))
                (let ((d (char-after)))
                  (cond
                   ((memq d '(?\" ?\'))
                    (forward-char)
                    (sai--skip-quoted d limit))
                   ((and (eq d ?$) (eq (char-after (1+ (point))) ?\"))
                    (forward-char 2)
                    (let ((inner (sai--scan-interpolation limit)))
                      (unless inner (throw 'done nil))
                      (goto-char (car inner))))
                   ((and (eq d ?/) (eq (char-after (1+ (point))) ?/))
                    (throw 'done nil))
                   ((eq d ?{) (setq depth (1+ depth)) (forward-char))
                   ((eq d ?})
                    (forward-char)
                    (if (zerop depth) (setq closed t) (setq depth (1- depth))))
                   (t (forward-char)))))
              (unless closed (throw 'done nil))
              (push (cons open (point)) exprs)))
           (t (forward-char))))))
    (and end (cons end (nreverse exprs)))))

(defun sai-syntax-propertize (start end)
  "Apply syntax properties to interpolated strings between START and END."
  (goto-char start)
  (remove-text-properties start end '(sai-interpolation nil))
  (while (re-search-forward "\\$\"" end t)
    (let ((quote-pos (1- (point))))
      (unless (save-excursion (nth 8 (syntax-ppss (match-beginning 0))))
        (let ((scan (sai--scan-interpolation (point-max))))
          (if (not scan)
              (goto-char (line-end-position))
            (put-text-property quote-pos (1+ quote-pos)
                               'syntax-table (string-to-syntax "|"))
            (put-text-property (1- (car scan)) (car scan)
                               'syntax-table (string-to-syntax "|"))
            (dolist (range (cdr scan))
              (put-text-property (car range) (cdr range) 'sai-interpolation t))
            (goto-char (car scan))))))))

;;;; Font lock

(defun sai--match-interpolation (limit)
  "Font-lock matcher for interpolated expressions before LIMIT.
Group 1 is the opening brace, 2 the expression, 3 the closing brace."
  (let ((pos (point)) found)
    (while (and (not found) (< pos limit))
      (unless (get-text-property pos 'sai-interpolation)
        (setq pos (next-single-property-change pos 'sai-interpolation nil limit)))
      (when (and (< pos limit) (get-text-property pos 'sai-interpolation))
        (let ((end (next-single-property-change pos 'sai-interpolation nil limit)))
          (setq found t)
          (set-match-data (list pos end
                                pos (1+ pos)
                                (1+ pos) (1- end)
                                (1- end) end))
          (goto-char end))))
    found))

(defun sai--match-escape (limit)
  "Font-lock matcher for escape sequences in strings, before LIMIT."
  (let (found)
    (while (and (not found)
                (re-search-forward
                 (rx "\\" (or (any "nt\\\"'")
                              (seq "u{" (+ hex) "}")))
                 limit t))
      (let ((ppss (save-excursion (syntax-ppss (match-beginning 0)))))
        (when (and (nth 3 ppss)
                   (not (get-text-property (match-beginning 0) 'sai-interpolation)))
          (setq found t))))
    found))

(defun sai--match-keyword (limit)
  "Font-lock matcher for keywords before LIMIT, except member names.
After a `.' or `func', a keyword is an ordinary member name (`r.type',
`func type(self)')."
  (let ((re (rx symbol-start (regexp (regexp-opt sai-keywords)) symbol-end))
        found)
    (while (and (not found) (re-search-forward re limit t))
      (unless (save-excursion
                (save-match-data
                  (goto-char (match-beginning 0))
                  (or (eq (char-before) ?.)
                      (looking-back (rx symbol-start "func" (+ space))
                                    (line-beginning-position)))))
        (setq found t)))
    found))

(defconst sai--number-re
  (rx symbol-start
      digit
      (* (or (seq (any "eE") (any "+-") digit)
             (any alnum "_")))
      (? "." digit
         (* (or (seq (any "eE") (any "+-") digit)
                (any alnum "_")))))
  "Regexp matching a numeric literal.")

(defun sai--syntactic-face (state)
  "The face of the string or comment described by the parser STATE."
  (cond ((nth 3 state) 'font-lock-string-face)
        ((save-excursion
           (goto-char (nth 8 state))
           ;; `///' and `//!', but not `////'.
           (looking-at-p (rx (or (seq "///" (or (not (any "/")) eol)) "//!"))))
         'font-lock-doc-face)
        (t 'font-lock-comment-face)))

(defvar sai-font-lock-keywords
  `(;; Interpolated expressions: undo the string face inside `{...}'.
    (sai--match-interpolation
     (1 'sai-interpolation-delimiter-face t)
     (2 'sai-interpolation-face t)
     (3 'sai-interpolation-delimiter-face t))
    (sai--match-escape (0 'font-lock-escape-face prepend))
    ;; Decorators: `@test', `@cache::memo'.
    (,(rx "@" (regexp sai--ident-re) (* "::" (regexp sai--ident-re)))
     . 'font-lock-preprocessor-face)
    ;; `final' is a modifier only before `func'.
    (,(rx symbol-start (group "final") (+ space) "func" symbol-end)
     (1 'font-lock-keyword-face))
    (sai--match-keyword . 'font-lock-keyword-face)
    (,(rx symbol-start (or "true" "false") symbol-end) . 'font-lock-constant-face)
    ;; Definitions.
    (,(rx symbol-start "func" (+ space) (group (regexp sai--ident-re)))
     (1 'font-lock-function-name-face))
    (,(rx symbol-start (or "struct" "enum" "interface" "c_struct" "type")
          (+ space) (group (regexp sai--ident-re)))
     (1 'font-lock-type-face))
    (,(rx symbol-start (or "let" "mut") (+ space) (group (regexp sai--ident-re)))
     (1 'font-lock-variable-name-face))
    (,(rx symbol-start "for" (+ space) (group (regexp sai--ident-re))
          (or (seq (+ space) "in" symbol-end) (seq (* space) ":" (not (any ":")))))
     (1 'font-lock-variable-name-face))
    ;; Types.
    (,(rx symbol-start (regexp (regexp-opt sai-builtin-types)) symbol-end)
     . 'font-lock-type-face)
    ;; SCREAMING_CASE constants, then CamelCase types and variants.
    (,(rx symbol-start (any upper) (* (any upper digit)) "_" (* (any upper digit "_"))
          symbol-end)
     . 'font-lock-constant-face)
    (,(rx symbol-start (any upper) (* (any alnum "_")) symbol-end)
     . 'font-lock-type-face)
    ;; Module paths: `std::io::print'.
    (,(rx symbol-start (group (any lower "_") (* (any alnum "_"))) "::")
     (1 'font-lock-constant-face))
    ;; Calls.
    (,(rx symbol-start (group (regexp (regexp-opt sai-builtin-functions)))
          (* space) "(")
     (1 'font-lock-builtin-face))
    (,(rx symbol-start (group (regexp sai--ident-re)) (* space) "(")
     (1 'font-lock-function-call-face))
    ;; Parameters and fields: `name: Type' (not `::').
    (,(rx symbol-start (group (regexp sai--ident-re)) (* space) ":" (not (any ":")))
     (1 'font-lock-variable-name-face))
    (,sai--number-re . 'font-lock-number-face))
  "Font-lock keywords for `sai-mode'.")

;;;; Indentation

(defun sai--line-has-code-after-p (pos)
  "Return non-nil if code follows POS on its line (comments don't count)."
  (save-excursion
    (goto-char pos)
    (let ((eol (line-end-position)))
      (forward-comment (buffer-size))
      (and (< (point) eol) (not (eobp))))))

(defun sai--previous-code-end ()
  "The position after the code preceding point, skipping comments."
  (save-excursion
    (forward-comment (- (buffer-size)))
    (point)))

(defun sai--after-decorator-p ()
  "Return non-nil if the code preceding point ends a decorator line."
  (let ((end (sai--previous-code-end)))
    (save-excursion
      (goto-char end)
      (back-to-indentation)
      (when (looking-at-p (rx ")"))
        (ignore-errors (backward-up-list -1))
        (ignore-errors (backward-sexp))
        (back-to-indentation))
      (and (looking-at (rx "@" (+ (any alnum "_" ":"))))
           (progn
             (goto-char (match-end 0))
             (when (eq (char-after) ?\()
               (ignore-errors (forward-sexp)))
             (= (point) end))))))

(defun sai--continuation-p (open)
  "Return non-nil if the line at point continues the previous statement.
OPEN is the position of the innermost enclosing open bracket, or nil."
  (and (or (null open) (eq (char-after open) ?{))
       (save-excursion
         (back-to-indentation)
         (let ((leading-dot (looking-at-p (rx "." (not (any "."))))))
           (and (not (sai--after-decorator-p))
                (progn
                  (forward-comment (- (buffer-size)))
                  (not (bobp)))
                (or (null open) (> (point) (1+ open)))
                (let ((prev (char-before)))
                  (or (not (memq prev '(?\; ?{ ?} ?,)))
                      (and leading-dot (memq prev '(?} ?\)))))))))))

(defconst sai--leading-operator-re
  (rx (or (seq "." (not (any ".")))
          (seq "/" (not (any "/*")))
          "&&" "||" "!=" (any "+*%<>&|^=-")
          (seq "as" symbol-end)))
  "Regexp matching what starts a line that goes on with an expression.")

(defun sai--goto-line-start (level &optional braces)
  "Move to the start of the construct that the line at point belongs to.
That is the indentation of this line, or of an earlier one if brackets
opened after LEVEL are still open or are closed at the start of it.
A `}' at the start counts only if BRACES is non-nil."
  (let (done)
    (while (not done)
      (back-to-indentation)
      (let ((open (nth 1 (syntax-ppss))))
        (cond
         ;; `} else {' stays where it is.
         ((and (not braces) (eq (char-after) ?})) (setq done t))
         ((and open (or (null level) (> open level)))
          (goto-char open))
         ;; `) -> int': go to the line of the `('.
         ((or (looking-at-p (rx (any ")]")))
              (and braces (eq (char-after) ?})))
          (condition-case nil
              (progn (forward-char) (backward-sexp))
            (scan-error (setq done t))))
         (t (setq done t)))))))

(defun sai--goto-previous-line (level &optional braces)
  "Move to the construct before the line at point, inside LEVEL.
Return nil, without moving, if there is none.  BRACES is as for
`sai--goto-line-start'."
  (let ((end (sai--previous-code-end))
        (start (point)))
    (and (> end (if level (1+ level) (point-min)))
         (progn
           (goto-char (1- end))
           (sai--goto-line-start level braces)
           (or (< (point) start)
               (progn (goto-char start) nil))))))

(defun sai--opens-own-block-p (pos)
  "Return non-nil if the block at POS is introduced on the line at point.
That is, `if', `match', `=>' or the like stands between point and POS, not
closed off inside brackets."
  (save-excursion
    (let ((opens (nth 9 (save-excursion (syntax-ppss pos))))
          (level (nth 1 (syntax-ppss)))
          found)
      (while (and (not found)
                  (re-search-forward
                   (rx (or "=>" (seq symbol-start (or "if" "else" "match" "while" "for")
                                     symbol-end)))
                   pos t))
        (let ((ppss (save-excursion (syntax-ppss (match-beginning 0)))))
          (setq found (and (not (nth 8 ppss))
                           (or (eql (nth 1 ppss) level)
                               (memql (nth 1 ppss) opens))))))
      found)))

(defun sai--header-indentation (pos level)
  "The indentation of the line starting the construct that reaches POS.
LEVEL is the position of the bracket enclosing that construct, or nil.
This walks back from a line such as `&& b {' or `) -> int' to the line of
the `if' or `func' it belongs to."
  (save-excursion
    (goto-char pos)
    (sai--goto-line-start level)
    (while (and (not (eq (char-after) ?})) ; `} else'
                (sai--continuation-p (nth 1 (syntax-ppss)))
                (not (sai--opens-own-block-p pos))
                ;; A value on the line after `=' or `=>' is where its own
                ;; block belongs.
                (or (eq (char-after) ?{)
                    (save-excursion
                      (goto-char (sai--previous-code-end))
                      (not (looking-back (rx (or (seq (not (any "=!<")) "=") "=>"))
                                         (line-beginning-position)))))
                (sai--goto-previous-line level)))
    (current-indentation)))

(defun sai--operator-line-column (open)
  "The column of a line that starts with an operator or `.'.
It is one level in from the line where the expression starts.  Return nil
if the line at point is not such a line.  OPEN is the position of the
innermost enclosing open bracket, or nil."
  (save-excursion
    (back-to-indentation)
    (when (and (looking-at-p sai--leading-operator-re)
               (not (sai--after-decorator-p))
               (save-excursion
                 (forward-comment (- (buffer-size)))
                 (not (or (bobp) (memq (char-before) '(?\; ?{ ?, ?\( ?\[))))))
      (while (and (sai--goto-previous-line open t)
                  (looking-at-p sai--leading-operator-re)))
      (+ (current-indentation) sai-indent-offset))))

(defun sai--block-indentation (open)
  "The indentation that the block opened by the `{' at OPEN is relative to."
  (save-excursion
    (goto-char open)
    (if (= (current-column) (current-indentation))
        (current-column)
      (sai--header-indentation open (nth 1 (syntax-ppss open))))))

(defun sai--own-line-brace-column (open)
  "The column of a `{' on a line of its own below the header it belongs to.
Return nil if the line at point is not such a `{'.  OPEN is the position of
the innermost enclosing open bracket, or nil."
  (save-excursion
    (back-to-indentation)
    (when (and (eq (char-after) ?{) (not (sai--after-decorator-p)))
      (forward-comment (- (buffer-size)))
      (unless (or (bobp) (memq (char-before) '(?\; ?{ ?} ?, ?\( ?\[)))
        (sai--header-indentation (1- (point)) open)))))

(defun sai--block-comment-column (ppss)
  "Indentation for a line inside the block comment described by PPSS."
  (let ((start-col (save-excursion (goto-char (nth 8 ppss)) (current-column))))
    (if (looking-at-p (rx "*")) (1+ start-col) (+ start-col 3))))

(defun sai-calculate-indentation ()
  "Return the column the current line should be indented to, or nil.
Nil means the indentation should be left alone (inside a string)."
  (save-excursion
    (back-to-indentation)
    (let* ((ppss (syntax-ppss))
           (open (nth 1 ppss)))
      (cond
       ((nth 3 ppss) nil)
       ((nth 4 ppss) (sai--block-comment-column ppss))
       ((sai--own-line-brace-column open))
       ((sai--operator-line-column open))
       (t
        (let* ((closer (and open
                            (looking-at-p (rx (any ")]}")))
                            ;; It closes OPEN.
                            (eq (char-after) (matching-paren (char-after open)))))
               (base
                (cond
                 ((null open) 0)
                 ((eq (char-after open) ?{)
                  (+ (sai--block-indentation open)
                     (if closer 0 sai-indent-offset)))
                 (closer (save-excursion (goto-char open) (current-indentation)))
                 ((and (memq (char-after open) '(?\( ?\[))
                       (sai--line-has-code-after-p (1+ open)))
                  ;; Align with the first element: `f(a,\n  b)'.
                  (save-excursion
                    (goto-char (1+ open))
                    (skip-chars-forward " \t")
                    (current-column)))
                 (t (+ (save-excursion (goto-char open) (current-indentation))
                       sai-indent-offset)))))
          (if (and (not closer) (sai--continuation-p open))
              (+ base sai-indent-offset)
            base)))))))

(defun sai-indent-line ()
  "Indent the current line as Sai code."
  (interactive)
  (let ((column (sai-calculate-indentation)))
    (when column
      (if (<= (current-column) (current-indentation))
          (indent-line-to column)
        (save-excursion (indent-line-to column))))))

;;;; Navigation and imenu

(defun sai--in-string-or-comment-p (&optional pos)
  "Return non-nil if POS (default point) is in a string or comment."
  (nth 8 (save-excursion (syntax-ppss pos))))

(defun sai--below-decorator-p (pos)
  "Return non-nil if the line before the one of POS is a decorator."
  (save-excursion
    (goto-char pos)
    (and (zerop (forward-line -1))
         (looking-at-p (rx (* space) "@")))))

(defun sai-beginning-of-defun (&optional arg)
  "Move backward to the beginning of a top-level definition.
With ARG, do it that many times; a negative ARG moves forward."
  (setq arg (or arg 1))
  (let ((found t))
    (if (> arg 0)
        (dotimes (_ arg)
          (let (hit)
            (while (and (not hit) (re-search-backward sai--defun-re nil t))
              (setq hit (not (sai--in-string-or-comment-p))))
            (while (and hit (sai--below-decorator-p (point)))
              (forward-line -1))
            (unless hit (setq found nil))))
      (dotimes (_ (- arg))
        (let (hit)
          (when (looking-at sai--defun-re) (forward-char))
          (while (and (not hit) (re-search-forward sai--defun-re nil t))
            (setq hit (not (or (sai--in-string-or-comment-p (match-beginning 0))
                               (sai--below-decorator-p (match-beginning 0))))))
          (if hit (goto-char (match-beginning 0)) (setq found nil)))))
    found))

(defun sai-end-of-defun ()
  "Move to the end of the definition starting at point.
A body `{...}' ends at its closing brace; `=> expression;', a `type' alias
and the like end at their `;'."
  (let ((depth (car (syntax-ppss)))
        arrow done)
    (while (and (not done) (re-search-forward (rx (or "=>" "{" ";")) nil t))
      (let ((ppss (save-excursion (syntax-ppss (match-beginning 0)))))
        (when (and (not (nth 8 ppss)) (= (car ppss) depth))
          (pcase (match-string 0)
            ("=>" (setq arrow t))
            ("{" (unless arrow
                   (goto-char (match-beginning 0))
                   (forward-sexp)
                   (setq done t)))
            (";" (setq done t))))))
    (unless done (goto-char (point-max)))))

(defvar sai-imenu-generic-expression
  `(("Functions"
     ,(rx line-start (* space)
          (* (or "pub" "async" "final") (+ space))
          "func" (+ space) (group (regexp sai--ident-re)))
     1)
    ("Types"
     ,(rx line-start (* space) (? "pub" (+ space))
          (or "struct" "enum" "interface" "c_struct" "type") (+ space)
          (group (regexp sai--ident-re)))
     1)
    ("Impls"
     ,(rx line-start (* space) "impl" (or (+ space) (seq (* space) (group "<" (* nonl) ">") (+ space)))
          (group (+? nonl)) (* space) (or "{" line-end))
     2))
  "Imenu index expressions for `sai-mode'.")

;;;; Compilation

(defun sai--add-compilation-regexps ()
  "Teach `compilation-mode' Sai's diagnostics and stack traces."
  (dolist (entry
           `((sai-error
              ,(rx line-start "error: " (group (+? nonl)) ":"
                   (group (+ digit)) ":" (group (+ digit)) line-end)
              1 2 3 2)
             (sai-warning
              ,(rx line-start "warning: " (group (+? nonl)) ":"
                   (group (+ digit)) ":" (group (+ digit)) line-end)
              1 2 3 1)
             (sai-trace
              ,(rx line-start "  at " (+? nonl) " ("
                   (group (+? nonl)) ":" (group (+ digit)) ":" (group (+ digit))
                   ")" line-end)
              1 2 3 0)))
    (setf (alist-get (car entry) compilation-error-regexp-alist-alist)
          (cdr entry))
    (add-to-list 'compilation-error-regexp-alist (car entry))))

(sai--add-compilation-regexps)

(defun sai--file-or-package ()
  "The current file, or the root of the package it belongs to."
  (unless buffer-file-name
    (user-error "Buffer is not visiting a file"))
  (let ((root (locate-dominating-file buffer-file-name "sai.toml")))
    (if root (directory-file-name (expand-file-name root)) buffer-file-name)))

(defun sai--compile (&rest args)
  "Save the buffer and run `sai-program' with ARGS through `compile'."
  (save-buffer)
  (compile (mapconcat #'shell-quote-argument (cons sai-program args) " ")))

(defun sai-run ()
  "Run the current file (or its package) with `sai run'."
  (interactive)
  (sai--compile "run" (sai--file-or-package)))

(defun sai-check ()
  "Type-check the current file (or its package) with `sai check'."
  (interactive)
  (sai--compile "check" (sai--file-or-package)))

(defun sai-build (output)
  "Compile the current file (or its package) ahead of time into OUTPUT."
  (interactive
   (list (read-file-name "Output executable: " nil nil nil
                         (file-name-base (or buffer-file-name "a.out")))))
  (sai--compile "build" (sai--file-or-package) "-o" (expand-file-name output)))

(defun sai-emit (what)
  "Show the current file's WHAT (\"hir\" or \"llvm-ir\") in a buffer."
  (interactive (list (completing-read "Emit: " '("hir" "llvm-ir") nil t)))
  (save-buffer)
  (let ((target (sai--file-or-package))
        (buffer (get-buffer-create (format "*sai %s*" what))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (call-process sai-program nil t nil "check" target "--emit" what))
      (goto-char (point-min))
      (special-mode))
    (display-buffer buffer)))

(defun sai-test (&optional filter)
  "Run the tests of the current file (or its package) with `sai test'.
With a prefix argument, read a FILTER and run only the tests whose name
contains it."
  (interactive (list (and current-prefix-arg (read-string "Test filter: "))))
  (if (and filter (not (string-empty-p filter)))
      (sai--compile "test" (sai--file-or-package) filter)
    (sai--compile "test" (sai--file-or-package))))

;;;; Formatting

(defun sai-format-buffer ()
  "Format the buffer with `sai fmt'.
The buffer is left alone if it cannot be formatted, for example because
of a syntax error; the diagnostics are then shown."
  (interactive)
  (let ((output (generate-new-buffer " *sai-fmt*"))
        (errors (make-temp-file "sai-fmt-")))
    (unwind-protect
        (let* ((coding-system-for-read 'utf-8-unix)
               (coding-system-for-write 'utf-8-unix)
               (status (save-restriction
                         (widen)
                         (call-process-region nil nil sai-program nil
                                              (list output errors) nil
                                              "fmt" "--stdin"))))
          (if (eql status 0)
              (save-restriction
                (widen)
                (replace-buffer-contents output))
            (with-current-buffer (get-buffer-create "*sai fmt*")
              (let ((inhibit-read-only t))
                (erase-buffer)
                (insert-file-contents errors))
              (compilation-mode)
              (display-buffer (current-buffer)))
            (message "sai fmt failed")))
      (kill-buffer output)
      (delete-file errors))))

;;;; Flymake

(defvar-local sai--flymake-process nil
  "The running `sai check' process of the buffer's Flymake backend.")

(defun sai--parse-diagnostics (output)
  "Parse `sai check' OUTPUT into a list of (FILE LINE COLUMN MESSAGE TYPE)."
  (let (result)
    (with-temp-buffer
      (insert output)
      (goto-char (point-min))
      (while (re-search-forward
              (rx line-start (group (or "error" "warning")) ": "
                  (group (+? nonl)) ":" (group (+ digit)) ":" (group (+ digit))
                  line-end "\n" (group (* nonl)))
              nil t)
        (push (list (match-string 2)
                    (string-to-number (match-string 3))
                    (string-to-number (match-string 4))
                    (match-string 5)
                    (if (equal (match-string 1) "warning") :warning :error))
              result)))
    (nreverse result)))

(defun sai--char-column-position (line column)
  "The buffer position of character COLUMN (1-based) on LINE."
  (save-excursion
    (goto-char (point-min))
    (forward-line (1- line))
    (min (+ (point) (max 0 (1- column))) (line-end-position))))

(defun sai-flymake (report-fn &rest _args)
  "Flymake backend running `sai check' on the buffer; report with REPORT-FN.
For a script, the buffer's contents are checked; for a file in a package
\(a directory with `sai.toml'), the package is checked as saved on disk."
  (unless (executable-find sai-program)
    (error "Cannot find `%s'" sai-program))
  (when (process-live-p sai--flymake-process)
    (kill-process sai--flymake-process))
  (let* ((source (current-buffer))
         (root (and buffer-file-name
                    (locate-dominating-file buffer-file-name "sai.toml")))
         (temp (unless root (make-temp-file "flymake-sai-" nil ".sai")))
         (target (if root (expand-file-name root) temp))
         (self (file-truename (if root buffer-file-name temp))))
    (when temp
      (save-restriction
        (widen)
        (let ((coding-system-for-write 'utf-8-unix))
          (write-region nil nil temp nil 'silent))))
    (setq sai--flymake-process
          (make-process
           :name "sai-flymake"
           :noquery t
           :connection-type 'pipe
           :buffer (generate-new-buffer " *sai-flymake*")
           :command (list sai-program "check" target)
           :sentinel
           (lambda (proc _event)
             (when (memq (process-status proc) '(exit signal))
               (unwind-protect
                   (when (and (buffer-live-p source)
                              (eq proc (buffer-local-value 'sai--flymake-process source)))
                     (let ((output (with-current-buffer (process-buffer proc)
                                     (buffer-string))))
                       (with-current-buffer source
                         (funcall
                          report-fn
                          (delq nil
                                (mapcar
                                 (pcase-lambda (`(,file ,line ,col ,msg ,type))
                                   (when (equal (file-truename
                                                 (expand-file-name file (or root default-directory)))
                                                self)
                                     (let ((beg (sai--char-column-position line col)))
                                       (flymake-make-diagnostic
                                        source beg
                                        (save-excursion
                                          (goto-char beg)
                                          (if (looking-at (rx (or (+ (any alnum "_")) any)))
                                              (match-end 0)
                                            (min (1+ beg) (point-max))))
                                        type msg))))
                                 (sai--parse-diagnostics output)))))))
                 (kill-buffer (process-buffer proc))
                 (when temp (ignore-errors (delete-file temp))))))))))

;;;; REPL

(defvar sai-repl-buffer-name "*sai*"
  "Name of the buffer of the Sai REPL.")

(defvar sai-repl-prompt-regexp (rx line-start (or "sai > " "  ... "))
  "Regexp matching the prompts of the Sai REPL.")

(define-derived-mode sai-repl-mode comint-mode "Sai-REPL"
  "Major mode for the Sai REPL started by `run-sai'."
  :syntax-table sai-mode-syntax-table
  (setq-local comint-prompt-regexp sai-repl-prompt-regexp)
  (setq-local comint-prompt-read-only t)
  (setq-local comment-start "// ")
  (setq-local font-lock-defaults '(sai-font-lock-keywords))
  (setq-local syntax-propertize-function #'sai-syntax-propertize))

(defun sai-repl-process ()
  "The process of the Sai REPL, starting it if needed."
  (let ((buffer (get-buffer sai-repl-buffer-name)))
    (unless (comint-check-proc buffer)
      (save-window-excursion (run-sai))
      (setq buffer (get-buffer sai-repl-buffer-name)))
    (get-buffer-process buffer)))

;;;###autoload
(defun run-sai ()
  "Start the Sai REPL, or switch to it if it is already running."
  (interactive)
  (let* ((root (and buffer-file-name
                    (locate-dominating-file buffer-file-name "sai.toml")))
         (default-directory (if root (expand-file-name root) default-directory))
         (buffer (get-buffer-create sai-repl-buffer-name)))
    (unless (comint-check-proc buffer)
      (apply #'make-comint-in-buffer "sai" buffer sai-program nil
             "repl" sai-repl-arguments)
      (with-current-buffer buffer (sai-repl-mode)))
    (pop-to-buffer buffer)))

(defvar sai--repl-files nil
  "Temporary files handed to the REPL with `:load'.")

(defun sai--delete-repl-files ()
  "Delete the temporary files handed to the REPL."
  (mapc (lambda (file) (ignore-errors (delete-file file))) sai--repl-files)
  (setq sai--repl-files nil))

(add-hook 'kill-emacs-hook #'sai--delete-repl-files)

(defun sai--splits-in-repl-p (code)
  "Return non-nil if the REPL would submit only a first part of CODE.
It submits as soon as a line ends with every bracket closed, which happens
before a `{' on a line of its own, after a decorator and so on."
  (with-temp-buffer
    (set-syntax-table sai-mode-syntax-table)
    (setq-local syntax-propertize-function #'sai-syntax-propertize)
    (setq-local parse-sexp-lookup-properties t)
    (insert (string-trim code))
    (syntax-propertize (point-max))
    (goto-char (point-min))
    (let (split)
      (while (and (not split) (= (forward-line 1) 0) (not (eobp)))
        (let ((ppss (save-excursion (syntax-ppss (1- (point))))))
          (setq split (and (<= (car ppss) 0)
                           ;; Not inside a block comment.
                           (not (nth 4 (save-excursion (syntax-ppss))))
                           ;; Leading comments on their own do no harm.
                           (save-excursion
                             (let ((end (point)))
                               (goto-char (point-min))
                               (forward-comment (buffer-size))
                               (< (point) end)))))))
      split)))

(defun sai-send-region (start end)
  "Send the code between START and END to the Sai REPL.
Code that the REPL would split up is loaded from a temporary file with
`:load', as one submission."
  (interactive "r")
  (let ((code (buffer-substring-no-properties start end))
        (process (sai-repl-process)))
    (if (sai--splits-in-repl-p code)
        (let ((file (make-temp-file "sai-repl-" nil ".sai"))
              (coding-system-for-write 'utf-8-unix))
          (push file sai--repl-files)
          ;; A file, unlike typed input, needs its last `;'.
          (write-region (concat code "\n;\n") nil file nil 'silent)
          (comint-send-string process (format ":load %s\n" file)))
      (comint-send-string process
                          (if (string-suffix-p "\n" code) code (concat code "\n"))))
    (display-buffer (process-buffer process))))

(defun sai-send-buffer ()
  "Send the whole buffer to the Sai REPL."
  (interactive)
  (sai-send-region (point-min) (point-max)))

(defun sai-send-defun ()
  "Send the top-level definition at point to the Sai REPL."
  (interactive)
  (save-excursion
    (end-of-line)
    (let ((end (progn (beginning-of-defun) (save-excursion (end-of-defun) (point)))))
      (sai-send-region (point) end))))

(defun sai-send-line ()
  "Send the current line to the Sai REPL."
  (interactive)
  (sai-send-region (line-beginning-position) (line-end-position)))

;;;; Mode

(defvar sai-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'sai-run)
    (define-key map (kbd "C-c C-k") #'sai-check)
    (define-key map (kbd "C-c C-b") #'sai-build)
    (define-key map (kbd "C-c C-e") #'sai-emit)
    (define-key map (kbd "C-c C-t") #'sai-test)
    (define-key map (kbd "C-c C-f") #'sai-format-buffer)
    (define-key map (kbd "C-c C-z") #'run-sai)
    (define-key map (kbd "C-c C-r") #'sai-send-region)
    (define-key map (kbd "C-c C-l") #'sai-send-buffer)
    (define-key map (kbd "C-M-x") #'sai-send-defun)
    map)
  "Keymap for `sai-mode'.")

(easy-menu-define sai-mode-menu sai-mode-map
  "Menu for `sai-mode'."
  '("Sai"
    ["Run" sai-run]
    ["Check" sai-check]
    ["Build..." sai-build]
    ["Test" sai-test]
    ["Format buffer" sai-format-buffer]
    ["Emit HIR / LLVM IR..." sai-emit]
    "---"
    ["Start REPL" run-sai]
    ["Send region" sai-send-region :active mark-active]
    ["Send definition" sai-send-defun]
    ["Send buffer" sai-send-buffer]))

;;;###autoload
(define-derived-mode sai-mode prog-mode "Sai"
  "Major mode for editing Sai code.

\\{sai-mode-map}"
  :syntax-table sai-mode-syntax-table
  (setq-local comment-start "// ")
  (setq-local comment-end "")
  (setq-local comment-start-skip (rx (or "//" "/*") (* "/") (* space)))
  (setq-local comment-multi-line t)
  (setq-local font-lock-defaults
              '(sai-font-lock-keywords
                nil nil nil nil
                (font-lock-syntactic-face-function . sai--syntactic-face)))
  (setq-local syntax-propertize-function #'sai-syntax-propertize)
  (setq-local indent-line-function #'sai-indent-line)
  (setq-local indent-tabs-mode nil)
  (setq-local electric-indent-chars
              (append '(?\{ ?\} ?\) ?\]) electric-indent-chars))
  (setq-local beginning-of-defun-function #'sai-beginning-of-defun)
  (setq-local end-of-defun-function #'sai-end-of-defun)
  (setq-local imenu-generic-expression sai-imenu-generic-expression)
  (setq-local imenu-case-fold-search nil)
  (add-hook 'flymake-diagnostic-functions #'sai-flymake nil t))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.sai\\'" . sai-mode))

(provide 'sai-mode)

;;; sai-mode.el ends here
