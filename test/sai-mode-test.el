;;; sai-mode-test.el --- Tests for sai-mode -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with `make test' (or `emacs -batch -L . -l test/sai-mode-test.el
;; -f ert-run-tests-batch-and-exit').

;;; Code:

(require 'ert)
(require 'sai-mode)
(require 'imenu)

(defmacro sai-test-with-buffer (content &rest body)
  "Run BODY in a `sai-mode' buffer holding CONTENT, fontified."
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,content)
     (sai-mode)
     (font-lock-ensure)
     (goto-char (point-min))
     ,@body))

(defun sai-test-face-at (needle &optional nth)
  "The face at the start of the NTH (default 1st) occurrence of NEEDLE."
  (goto-char (point-min))
  (dotimes (_ (or nth 1)) (search-forward needle))
  (let ((face (get-text-property (match-beginning 0) 'face)))
    (if (consp face) (car face) face)))

(defun sai-test-reindent (code)
  "CODE with every line's indentation removed, then indented by `sai-mode'."
  (with-temp-buffer
    (insert (replace-regexp-in-string "^[ \t]+" "" code))
    (sai-mode)
    (indent-region (point-min) (point-max))
    (buffer-string)))

(defmacro sai-test-indent (code)
  "Check that CODE is indented the way `sai-mode' indents it."
  `(should (equal (sai-test-reindent ,code) ,code)))

;;;; Indentation

(ert-deftest sai-indent-blocks ()
  (sai-test-indent "\
func f(x: int) -> int {
    if x > 0 {
        let y = x * 2;
        return y;
    } else {
        return 0;
    }
}
"))

(ert-deftest sai-indent-struct-enum-impl ()
  (sai-test-indent "\
pub struct Point {
    pub mut x: float;
    y: float;
}

enum Shape {
    Circle(r: float),
    Rect(w: float, h: float),
    Empty,
}

impl Display for Point {
    func to_string(self) -> string => $\"({self.x}, {self.y})\";
}

extern \"c\" {
    func malloc(size: u64) -> Ptr<unit>;
}
"))

(ert-deftest sai-indent-match ()
  (sai-test-indent "\
let area = match s {
    Shape::Circle(r) => 3.14 * r * r,
    Shape::Rect(w, h) if w > 0.0 => {
        let a = w * h;
        a
    }
    Shape::Empty =>
        0.0,
};
"))

(ert-deftest sai-indent-arguments ()
  (sai-test-indent "\
let v = foo(1,
            2,
            bar(3,
                4));
let w = foo(
    1,
    2,
);
xs.map((a: int) => {
    a * 2
});
"))

(ert-deftest sai-indent-continuation ()
  (sai-test-indent "\
func g() -> int {
    let total = first
        + second
        + third;
    let ys = xs
        .map((x: int) => x + 1)
        .filter((x: int) => x > 2);
    return total;
}
func h() -> int
    => 1;
"))

(ert-deftest sai-indent-comments ()
  (sai-test-indent "\
// A comment.
for i in range(0, 3) {
    /// Inner.
    for j in range(0, 3) {
        if j == 1 {
            continue; // trailing
        }
    }
}
/* block
 * comment
 */
let x = 1;
"))

(ert-deftest sai-indent-braces-on-own-lines ()
  (sai-test-indent "\
struct P
{
    x: int;
}
impl Display for P
{
    func to_string(self) -> string
    {
        if self.x > 0
        {
            \"+\"
        }
        else if self.x < 0 // why
        {
            \"-\"
        }
        else
        {
            match self.x
            {
                0 =>
                {
                    \"0\"
                }
                _ => \"?\",
            }
        }
    }
}
func f(a: int,
       b: int) -> int
{
    let g = (x: int) =>
    {
        x
    };
    {
        g(a)
    }
    return b;
}
"))

(ert-deftest sai-indent-multi-line-headers ()
  ;; The layout of `sai fmt', with the brace in either place.
  (dolist (brace '(" {" "\n{"))
    (let ((code (concat "\
func f(
    a: int,
    b: int,
) -> int" brace "
    if a > 0
        && b > 0" (if (equal brace " {") brace "\n    {") "
        return 1;
    }
    let v = match a
        + b
        + 1" (if (equal brace " {") brace "\n    {") "
        0 => 1,
        _ => 2,
    };
    return v;
}
")))
      (sai-test-indent code))))

(ert-deftest sai-indent-values-on-their-own-line ()
  (sai-test-indent "\
let x =
    match y {
        1 => 2,
        _ =>
            if z {
                3
            } else {
                4
            },
    };
"))

(ert-deftest sai-indent-decorators-and-async ()
  (sai-test-indent "\
@test
@should_panic(\"x\")
func t()
{
    panic(\"x\");
}

@memo
pub async func g(n: int) -> int => await h(n);
extern \"c\" {
    @link_name(\"abs\")
    func c_abs(x: i32) -> i32;
}
"))

(ert-deftest sai-indent-ignores-braces-in-strings ()
  (sai-test-indent "\
func f() {
    print(\"{ ( [\");
    print($\"{x} }} {{ {f(\"}\")}\");
    let c = '{';
    print(\"ok\");
}
"))

(ert-deftest sai-indent-line-keeps-point-in-text ()
  (with-temp-buffer
    (insert "func f() {\nlet x = 1;\n}\n")
    (sai-mode)
    (goto-char (point-min))
    (forward-line 1)
    (search-forward "x")
    (sai-indent-line)
    (should (equal (buffer-substring (line-beginning-position) (line-end-position))
                   "    let x = 1;"))
    (should (looking-at-p " = 1"))))

;;;; Syntax

(ert-deftest sai-syntax-comments ()
  (sai-test-with-buffer "let a = 1; // c1\n/* c2 */ let b = 2;"
    (search-forward "c1")
    (should (nth 4 (syntax-ppss)))
    (search-forward "c2")
    (should (nth 4 (syntax-ppss)))
    (search-forward "let b")
    (should-not (nth 8 (syntax-ppss)))))

(ert-deftest sai-syntax-interpolated-string ()
  (sai-test-with-buffer "let s = $\"a {f(\"x\")} b\"; let t = 1;"
    ;; The quotes around `x' don't end the string.
    (search-forward "b\"")
    (backward-char 2)
    (should (nth 3 (syntax-ppss)))
    (search-forward "let t")
    (should-not (nth 8 (syntax-ppss)))))

(ert-deftest sai-syntax-nested-interpolation ()
  (sai-test-with-buffer "let s = $\"<{$\"[{x}]\"}>\"; let t = 1;"
    (search-forward "let t")
    (should-not (nth 8 (syntax-ppss)))))

(ert-deftest sai-syntax-plain-string-braces ()
  (sai-test-with-buffer "let s = \"{x}\"; let t = 1;"
    (should-not (text-property-any (point-min) (point-max) 'sai-interpolation t))
    (search-forward "let t")
    (should-not (nth 8 (syntax-ppss)))))

(ert-deftest sai-syntax-char-literals ()
  (sai-test-with-buffer "let a = '\\''; let b = '\"'; let c = 1;"
    (search-forward "let c")
    (should-not (nth 8 (syntax-ppss)))))

;;;; Font lock

(ert-deftest sai-font-lock-keywords-and-definitions ()
  (sai-test-with-buffer "\
pub func area(self, scale: float) -> float => 1.5f32;
struct Point { x: int; }
mut count: i64 = 0x_FF;
let ok = true;
m.with(f);
std::io::print(x);
let n = CLOCK_MONOTONIC;
"
    (should (eq (sai-test-face-at "pub") 'font-lock-keyword-face))
    (should (eq (sai-test-face-at "func") 'font-lock-keyword-face))
    (should (eq (sai-test-face-at "area") 'font-lock-function-name-face))
    (should (eq (sai-test-face-at "self") 'font-lock-keyword-face))
    (should (eq (sai-test-face-at "scale") 'font-lock-variable-name-face))
    (should (eq (sai-test-face-at "float") 'font-lock-type-face))
    (should (eq (sai-test-face-at "1.5f32") 'font-lock-number-face))
    (should (eq (sai-test-face-at "Point") 'font-lock-type-face))
    (should (eq (sai-test-face-at "count") 'font-lock-variable-name-face))
    (should (eq (sai-test-face-at "i64") 'font-lock-type-face))
    (should (eq (sai-test-face-at "0x_FF") 'font-lock-number-face))
    (should (eq (sai-test-face-at "true") 'font-lock-constant-face))
    (should-not (eq (sai-test-face-at "with") 'font-lock-keyword-face))
    (should (eq (sai-test-face-at "std") 'font-lock-constant-face))
    (should (eq (sai-test-face-at "print") 'font-lock-builtin-face))
    (should (eq (sai-test-face-at "CLOCK_MONOTONIC") 'font-lock-constant-face))))

(ert-deftest sai-font-lock-calls-and-bindings ()
  (sai-test-with-buffer "\
for item in xs {}
impl Display for Point {}
let p = Point(1, 2);
let r = compute(3);
"
    (should (eq (sai-test-face-at "item") 'font-lock-variable-name-face))
    (should (eq (sai-test-face-at "Point") 'font-lock-type-face))
    (should (eq (sai-test-face-at "compute") 'font-lock-function-call-face))))

(ert-deftest sai-font-lock-async-decorators-and-docs ()
  (sai-test-with-buffer "\
//! module
/// doc
//// plain
@test
async func t() { await f(); }
interface I { final func type(self) -> int => 1; }
let final = x.type;
assert_eq(1, 1);
"
    (should (eq (sai-test-face-at "module") 'font-lock-doc-face))
    (should (eq (sai-test-face-at "doc") 'font-lock-doc-face))
    (should (eq (sai-test-face-at "plain") 'font-lock-comment-face))
    (should (eq (sai-test-face-at "@test") 'font-lock-preprocessor-face))
    (should (eq (sai-test-face-at "async") 'font-lock-keyword-face))
    (should (eq (sai-test-face-at "await") 'font-lock-keyword-face))
    (should (eq (sai-test-face-at "final") 'font-lock-keyword-face))
    (should (eq (sai-test-face-at "type") 'font-lock-function-name-face))
    (should-not (eq (sai-test-face-at "final" 2) 'font-lock-keyword-face))
    (should-not (eq (sai-test-face-at "type" 2) 'font-lock-keyword-face))
    (should (eq (sai-test-face-at "assert_eq") 'font-lock-builtin-face))))

(ert-deftest sai-font-lock-strings ()
  (sai-test-with-buffer "let s = $\"a\\n{x + 1}b\"; // let\nlet t = \"{y}\";"
    (should (eq (sai-test-face-at "a\\n") 'font-lock-string-face))
    (should (eq (sai-test-face-at "\\n") 'font-lock-escape-face))
    (should (eq (sai-test-face-at "{x") 'sai-interpolation-delimiter-face))
    (should (eq (sai-test-face-at "x + 1") 'sai-interpolation-face))
    (should (eq (sai-test-face-at "b\"") 'font-lock-string-face))
    (should (eq (sai-test-face-at "// let") 'font-lock-comment-delimiter-face))
    (should (eq (sai-test-face-at "{y}") 'font-lock-string-face))))

;;;; Navigation

(defconst sai-test-defuns "\
use std::io;

func one() -> int => 1;

pub struct P {
    x: int;
}

func two(x: int) -> int {
    let s = \"func not_a_defun\";
    return x;
}
")

(ert-deftest sai-defun-navigation ()
  (sai-test-with-buffer sai-test-defuns
    (search-forward "return x")
    (beginning-of-defun)
    (should (looking-at-p "func two"))
    (beginning-of-defun)
    (should (looking-at-p "pub struct P"))
    (end-of-defun)
    (should (looking-at-p "\nfunc two"))
    (goto-char (point-min))
    (search-forward "=> 1")
    (beginning-of-defun)
    (should (looking-at-p "func one"))
    (end-of-defun)
    (should (looking-at-p "\npub struct"))))

(ert-deftest sai-defun-navigation-with-decorators ()
  (sai-test-with-buffer "\
@test
@should_panic
func a()
{
}

@memo
pub async func b() => 1;
"
    (search-forward "=> 1")
    (beginning-of-defun)
    (should (looking-at-p "@memo"))
    (beginning-of-defun)
    (should (looking-at-p "@test"))
    (end-of-defun)
    (should (looking-at-p "\n@memo"))
    (goto-char (point-min))
    (beginning-of-defun -1)
    (should (looking-at-p "@memo"))))

(ert-deftest sai-repl-split ()
  (should-not (sai--splits-in-repl-p "func f() {\n    g();\n}\n"))
  (should-not (sai--splits-in-repl-p "// c\nfunc f() {\n}"))
  (should-not (sai--splits-in-repl-p "let s = \"{\";"))
  (should (sai--splits-in-repl-p "func f()\n{\n}"))
  (should (sai--splits-in-repl-p "@test\nfunc f() {}"))
  (should (sai--splits-in-repl-p "let a = 1;\nlet b = 2;")))

(ert-deftest sai-format ()
  (skip-unless (executable-find sai-program))
  (with-temp-buffer
    (insert "func f()\n{\nlet x=1;\n}\n")
    (sai-mode)
    (sai-format-buffer)
    (should (equal (buffer-string) "func f() {\n    let x = 1;\n}\n"))))

(ert-deftest sai-imenu ()
  (sai-test-with-buffer (concat sai-test-defuns "impl Display for P {\n}\n")
    (let ((index (imenu--make-index-alist t)))
      (should (equal (mapcar #'car (cdr (assoc "Functions" index))) '("one" "two")))
      (should (equal (mapcar #'car (cdr (assoc "Types" index))) '("P")))
      (should (equal (mapcar #'car (cdr (assoc "Impls" index))) '("Display for P"))))))

;;;; Diagnostics

(ert-deftest sai-parse-diagnostics ()
  (should (equal (sai--parse-diagnostics "\
error: /tmp/x.sai:1:14
type mismatch: expected int, found string
 1 | let x: int = \"a\";
   |              ^
error: /tmp/x.sai:2:9
the variable 'z' doesn't exist
")
                 '(("/tmp/x.sai" 1 14 "type mismatch: expected int, found string" :error)
                   ("/tmp/x.sai" 2 9 "the variable 'z' doesn't exist" :error)))))

(ert-deftest sai-compilation-regexps ()
  (with-temp-buffer
    (insert "error: src/a.sai:3:7\nmsg\n  at f (src/a.sai:2:3)\n")
    (compilation-mode)
    (compilation--ensure-parse (point-max))
    (let ((loc (lambda (line)
                 (goto-char (point-min))
                 (forward-line (1- line))
                 (let ((msg (get-text-property (point) 'compilation-message)))
                   (and msg
                        (let ((l (compilation--message->loc msg)))
                          (list (caar (compilation--loc->file-struct l))
                                (compilation--loc->line l)
                                (compilation--loc->col l)
                                (compilation--message->type msg))))))))
      (should (equal (funcall loc 1) '("src/a.sai" 3 7 2)))
      (should-not (funcall loc 2))
      (should (equal (funcall loc 3) '("src/a.sai" 2 3 0))))))

(ert-deftest sai-flymake-integration ()
  (skip-unless (executable-find sai-program))
  (let ((dir (make-temp-file "sai-mode-test-" t)))
    (unwind-protect
        (with-current-buffer (find-file-noselect (expand-file-name "x.sai" dir))
          (insert "let x: int = \"a\";\nlet y = z;\n")
          (let (reported)
            (sai-flymake (lambda (diags &rest _) (setq reported diags)))
            (with-timeout (30 (error "Timed out waiting for sai check"))
              (while (not reported) (accept-process-output nil 0.1)))
            (should (equal (mapcar (lambda (d)
                                     (list (line-number-at-pos (flymake-diagnostic-beg d))
                                           (flymake-diagnostic-text d)))
                                   reported)
                           '((1 "type mismatch: expected int, found string")
                             (2 "the variable 'z' doesn't exist")))))
          (set-buffer-modified-p nil)
          (kill-buffer))
      (delete-directory dir t))))

(provide 'sai-mode-test)

;;; sai-mode-test.el ends here
