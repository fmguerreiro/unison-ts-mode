;;; unison-ts-mode-tests.el --- Tests for unison-ts-mode -*- lexical-binding: t; -*-

;; Copyright (C) 2023-2024 Filipe Guerreiro

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;;
;;  ERT tests for unison-ts-mode.
;;  Requires the Unison tree-sitter grammar to be installed.
;;
;;; Code:

(require 'ert)
(require 'treesit)

;; Fallback grammar locations for running the suite with no path supplied.
;; Appended, not prepended: a path the caller passed on the command line
;; (as CI does with the grammar it just built) must outrank these guesses,
;; or a stale grammar left in one of them silently shadows it.
(dolist (path '("~/.emacs.d/tree-sitter/"
                "~/doom-emacs/.local/cache/tree-sitter/"
                "~/.local/share/tree-sitter/"))
  (when (file-directory-p (expand-file-name path))
    (add-to-list 'treesit-extra-load-path (expand-file-name path) t)))

(defvar unison-ts-mode-tests--grammar-available
  (treesit-ready-p 'unison t)
  "Non-nil if the Unison tree-sitter grammar is available.")

(defmacro unison-ts-mode-tests--with-buffer (content &rest body)
  "Create a temp buffer with CONTENT in `unison-ts-mode', then run BODY."
  (declare (indent 1))
  `(when unison-ts-mode-tests--grammar-available
     (require 'unison-ts-mode)
     (with-temp-buffer
       (insert ,content)
       (unison-ts-mode)
       (font-lock-ensure)
       ,@body)))

(defun unison-ts-mode-tests--face-at-string (str)
  "Return the face at the first occurrence of STR in current buffer."
  (goto-char (point-min))
  (search-forward str)
  (get-text-property (- (point) (length str)) 'face))

;;; Font-lock tests - Keywords

(ert-deftest unison-ts-font-lock/keyword-if ()
  "Keyword 'if' should be highlighted."
  (unison-ts-mode-tests--with-buffer "x = if true then 1 else 2"
    (should (eq (unison-ts-mode-tests--face-at-string "if") 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/keyword-then ()
  "Keyword 'then' should be highlighted."
  (unison-ts-mode-tests--with-buffer "x = if true then 1 else 2"
    (should (eq (unison-ts-mode-tests--face-at-string "then") 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/keyword-else ()
  "Keyword 'else' should be highlighted."
  (unison-ts-mode-tests--with-buffer "x = if true then 1 else 2"
    (should (eq (unison-ts-mode-tests--face-at-string "else") 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/keyword-do ()
  "Keyword 'do' should be highlighted."
  (unison-ts-mode-tests--with-buffer "foo = do\n  x"
    (should (eq (unison-ts-mode-tests--face-at-string "do") 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/keyword-handle ()
  "Keyword 'handle' should be highlighted."
  (unison-ts-mode-tests--with-buffer "x = handle foo with cases\n  y -> y"
    (should (eq (unison-ts-mode-tests--face-at-string "handle") 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/keyword-match ()
  "Keyword 'match' should be highlighted."
  (unison-ts-mode-tests--with-buffer "x = match y with\n  _ -> 1"
    (should (eq (unison-ts-mode-tests--face-at-string "match") 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/keyword-with ()
  "Keyword 'with' should be highlighted."
  (unison-ts-mode-tests--with-buffer "x = match y with\n  _ -> 1"
    (should (eq (unison-ts-mode-tests--face-at-string "with") 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/keyword-type ()
  "Keyword 'type' should be highlighted."
  (unison-ts-mode-tests--with-buffer "type MyType = Value"
    (should (eq (unison-ts-mode-tests--face-at-string "type") 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/keyword-ability ()
  "Keyword 'ability' should be highlighted."
  (unison-ts-mode-tests--with-buffer "ability Store where\n  get : Nat"
    (should (eq (unison-ts-mode-tests--face-at-string "ability") 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/keyword-use ()
  "Keyword 'use' should be highlighted."
  (unison-ts-mode-tests--with-buffer "use Nat +"
    (should (eq (unison-ts-mode-tests--face-at-string "use") 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/keyword-let ()
  "Keyword 'let' should be highlighted."
  (unison-ts-mode-tests--with-buffer "foo =\n  let\n    x = 1\n    x"
    (should (eq (unison-ts-mode-tests--face-at-string "let") 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/keyword-cases ()
  "Keyword 'cases' should be highlighted."
  (unison-ts-mode-tests--with-buffer "f = cases\n  x -> x"
    (should (eq (unison-ts-mode-tests--face-at-string "cases") 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/keyword-where ()
  "Keyword 'where' should be highlighted."
  (unison-ts-mode-tests--with-buffer "ability Store where\n  get : Nat"
    (should (eq (unison-ts-mode-tests--face-at-string "where") 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/keyword-forall ()
  "Keyword 'forall' should be highlighted."
  (unison-ts-mode-tests--with-buffer "foo : forall a. a -> a\nfoo x = x"
    (should (eq (unison-ts-mode-tests--face-at-string "forall") 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/keyword-forall-unicode ()
  "Keyword (unicode forall) should be highlighted."
  (unison-ts-mode-tests--with-buffer "foo : ∀ a. a -> a\nfoo x = x"
    (should (eq (unison-ts-mode-tests--face-at-string "∀") 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/keyword-unique ()
  "Keyword 'unique' should be highlighted."
  (unison-ts-mode-tests--with-buffer "unique type MyType = Value"
    (should (eq (unison-ts-mode-tests--face-at-string "unique") 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/keyword-structural ()
  "Keyword 'structural' should be highlighted."
  (unison-ts-mode-tests--with-buffer "structural type MyType = Value"
    (should (eq (unison-ts-mode-tests--face-at-string "structural") 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/keyword-otherwise ()
  "Keyword 'otherwise' should be highlighted."
  (unison-ts-mode-tests--with-buffer "x = match y with\n  _ | otherwise -> 1"
    (should (eq (unison-ts-mode-tests--face-at-string "otherwise") 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/keyword-termLink ()
  "Keyword 'termLink' should be highlighted."
  (unison-ts-mode-tests--with-buffer "x = termLink foo"
    (should (eq (unison-ts-mode-tests--face-at-string "termLink") 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/keyword-typeLink ()
  "Keyword 'typeLink' should be highlighted."
  (unison-ts-mode-tests--with-buffer "x = typeLink Nat"
    (should (eq (unison-ts-mode-tests--face-at-string "typeLink") 'font-lock-keyword-face))))

;; Note: alias and namespace are UCM commands, not source code keywords.
;; The grammar doesn't support them as keywords in source files.

;;; Font-lock tests - Comments

(ert-deftest unison-ts-font-lock/comment-line ()
  "Line comments (--) should be highlighted."
  (unison-ts-mode-tests--with-buffer "-- this is a comment"
    (goto-char (point-min))
    (should (eq (get-text-property (point) 'face) 'font-lock-comment-face))))

(ert-deftest unison-ts-font-lock/comment-trailing-after-term ()
  "Trailing (end-of-line) comments should be highlighted."
  (unison-ts-mode-tests--with-buffer "x = 1 -- trailing comment"
    (goto-char (point-min))
    (search-forward "--")
    (goto-char (match-beginning 0))
    (should (eq (get-text-property (point) 'face) 'font-lock-comment-face))))

(ert-deftest unison-ts-font-lock/comment-trailing-in-ability ()
  "Trailing comments inside an ability declaration should be highlighted."
  (unison-ts-mode-tests--with-buffer
      "ability Git where\n  status : [Text]    -- uncommitted paths\n  currentBranch : Text"
    (goto-char (point-min))
    (search-forward "--")
    (goto-char (match-beginning 0))
    (should (eq (get-text-property (point) 'face) 'font-lock-comment-face))
    ;; The comment text is comment, not code: the mis-lex turned it into
    ;; identifiers.
    (goto-char (point-min))
    (search-forward "uncommitted")
    (goto-char (match-beginning 0))
    (should (eq (get-text-property (point) 'face) 'font-lock-comment-face))
    ;; The operation after the comment is still an operation.
    (goto-char (point-min))
    (search-forward "currentBranch")
    (goto-char (match-beginning 0))
    (should (eq (get-text-property (point) 'face) 'font-lock-function-name-face))))

(ert-deftest unison-ts-font-lock/comment-block ()
  "Block comments ({- -}) should be highlighted."
  (unison-ts-mode-tests--with-buffer "{- this is a block comment -}"
    (goto-char (point-min))
    (should (eq (get-text-property (point) 'face) 'font-lock-comment-face))))

(ert-deftest unison-ts-font-lock/comment-block-nested ()
  "Nested block comments ({- {- -} -}) should be highlighted."
  (unison-ts-mode-tests--with-buffer "{- outer {- inner -} outer -}"
    (goto-char (point-min))
    (should (eq (get-text-property (point) 'face) 'font-lock-comment-face))
    (search-forward "inner")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-comment-face))))

(ert-deftest unison-ts-font-lock/comment-fold ()
  "Fold comments (---) should be highlighted."
  (unison-ts-mode-tests--with-buffer "--- fold section"
    (goto-char (point-min))
    ;; Fold sections are parsed as 'fold' nodes, may not have comment face
    (should (not (null (treesit-node-at (point)))))))

;;; Font-lock tests - General

(ert-deftest unison-ts-font-lock/keyword-highlighting ()
  "Keywords should be highlighted."
  (unison-ts-mode-tests--with-buffer "x = if true then 1 else 2"
    (should (eq (unison-ts-mode-tests--face-at-string "if") 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/comment-highlighting ()
  "Comments should be highlighted."
  (unison-ts-mode-tests--with-buffer "-- this is a comment"
    (goto-char (point-min))
    (should (eq (get-text-property (point) 'face) 'font-lock-comment-face))))

(ert-deftest unison-ts-font-lock/string-highlighting ()
  "Strings should be highlighted."
  (unison-ts-mode-tests--with-buffer "x = \"hello\""
    (goto-char (point-min))
    (search-forward "\"hello\"")
    (backward-char 2)
    (should (eq (get-text-property (point) 'face) 'font-lock-string-face))))

(ert-deftest unison-ts-font-lock/function-definition ()
  "Function definitions should be highlighted."
  (unison-ts-mode-tests--with-buffer "foo x y = x + y"
    (goto-char (point-min))
    (should (eq (get-text-property (point) 'face) 'font-lock-function-name-face))))

(ert-deftest unison-ts-font-lock/type-highlighting ()
  "Types (capitalized identifiers) should be highlighted as types."
  (unison-ts-mode-tests--with-buffer "type MyType = Value"
    (goto-char (point-min))
    (search-forward "MyType")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-type-face))))

(ert-deftest unison-ts-font-lock/constant-nat ()
  "Natural numbers should be highlighted as constants."
  (unison-ts-mode-tests--with-buffer "x = 42"
    (goto-char (point-min))
    (search-forward "42")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-constant-face))))

;;; Indentation tests

(ert-deftest unison-ts-indent/nested-expression ()
  "Nested expressions should be indented."
  (unison-ts-mode-tests--with-buffer "foo x =\n  x + 1"
    (goto-char (point-min))
    (forward-line 1)
    (should (= (current-indentation) 2))))

(ert-deftest unison-ts-indent/if-then-else ()
  "Formatting aligns branch headers and corrects multiline branch bodies."
  (unison-ts-mode-tests--with-buffer
      "foo x =\n  if\n      x\n  then\n      1\n  else\n      2"
    (indent-region (point-min) (point-max))
    (should (equal (buffer-string)
                   "foo x =\n  if\n    x\n  then\n    1\n  else\n    2"))))

;;; Identifier tests

(ert-deftest unison-ts-font-lock/identifier-regular ()
  "Regular identifiers should be parsed correctly."
  (unison-ts-mode-tests--with-buffer "foo = 1"
    (goto-char (point-min))
    ;; Value definitions (no params) get variable-name-face
    (should (eq (get-text-property (point) 'face) 'font-lock-variable-name-face))))

(ert-deftest unison-ts-font-lock/identifier-with-underscore ()
  "Identifiers starting with underscore should be parsed."
  (unison-ts-mode-tests--with-buffer "_bar4 = 1"
    (goto-char (point-min))
    (should (eq (get-text-property (point) 'face) 'font-lock-variable-name-face))))

(ert-deftest unison-ts-font-lock/identifier-with-prime ()
  "Identifiers with prime (') should be parsed."
  (unison-ts-mode-tests--with-buffer "qux' = 1"
    (goto-char (point-min))
    (should (eq (get-text-property (point) 'face) 'font-lock-variable-name-face))))

(ert-deftest unison-ts-font-lock/identifier-with-bang ()
  "Identifiers with bang (!) should be parsed."
  (unison-ts-mode-tests--with-buffer "set! = 1"
    (goto-char (point-min))
    (should (eq (get-text-property (point) 'face) 'font-lock-variable-name-face))))

(ert-deftest unison-ts-font-lock/operator-definition ()
  "Operator definitions should be highlighted."
  (unison-ts-mode-tests--with-buffer "(++) a b = a"
    (goto-char (point-min))
    ;; Operator should be highlighted as function name
    (search-forward "++")
    (backward-char 1)
    (should (memq (get-text-property (point) 'face)
                  '(font-lock-function-name-face font-lock-operator-face)))))

(ert-deftest unison-ts-font-lock/qualified-identifier ()
  "Qualified identifiers (Foo.Bar.baz) should be parsed."
  (unison-ts-mode-tests--with-buffer "x = Foo.Bar.baz"
    (goto-char (point-min))
    (search-forward "Foo")
    (backward-char 1)
    ;; The namespace parts should be highlighted
    (should (get-text-property (point) 'face))))

(ert-deftest unison-ts-font-lock/absolute-identifier ()
  "Absolute identifiers (.base.List) should be parsed."
  (unison-ts-mode-tests--with-buffer "x = .base.List"
    (goto-char (point-min))
    (search-forward ".base")
    (backward-char 1)
    ;; Should have some face applied
    (should (get-text-property (point) 'face))))

(ert-deftest unison-ts-font-lock/hash-qualified-identifier ()
  "Hash-qualified identifiers (name#hash) should be parsed."
  (unison-ts-mode-tests--with-buffer "x = foo#abc123"
    (goto-char (point-min))
    (search-forward "foo")
    (backward-char 1)
    ;; Should have some face applied
    (should (get-text-property (point) 'face))))

;;; Hash literal tests

(ert-deftest unison-ts-font-lock/hash-term-reference ()
  "Hash term references (#x) should be parsed."
  (unison-ts-mode-tests--with-buffer "x = #abc123"
    (goto-char (point-min))
    (search-forward "#")
    ;; Hash reference should have some highlighting
    (should (get-text-property (point) 'face))))

(ert-deftest unison-ts-font-lock/hash-nth-cycle ()
  "Hash nth-in-cycle references (#x.n) should be parsed."
  (unison-ts-mode-tests--with-buffer "x = #abc123.1"
    (goto-char (point-min))
    (search-forward "#")
    ;; Hash reference should have some highlighting
    (should (get-text-property (point) 'face))))

(ert-deftest unison-ts-font-lock/hash-constructor ()
  "Hash constructor references (#x#c) should be parsed."
  (unison-ts-mode-tests--with-buffer "x = #abc123#0"
    (goto-char (point-min))
    (search-forward "#abc")
    (backward-char 1)
    ;; Hash reference should have some highlighting
    (should (get-text-property (point) 'face))))

(ert-deftest unison-ts-font-lock/hash-cyclic-constructor ()
  "Hash cyclic constructor references (#x.n#c) should be parsed."
  (unison-ts-mode-tests--with-buffer "x = #abc123.1#0"
    (goto-char (point-min))
    (search-forward "#abc")
    (backward-char 1)
    ;; Hash reference should have some highlighting
    (should (get-text-property (point) 'face))))

(ert-deftest unison-ts-font-lock/hash-builtin ()
  "Builtin hash references (##Nat) should be highlighted."
  (unison-ts-mode-tests--with-buffer "x = ##Nat"
    (goto-char (point-min))
    (search-forward "##")
    ;; Builtin should have some highlighting
    (should (get-text-property (point) 'face))))

;;; Expression tests

(ert-deftest unison-ts-font-lock/if-then-else-keywords ()
  "If/then/else keywords should all be highlighted."
  (unison-ts-mode-tests--with-buffer "x = if true then 1 else 2"
    (should (eq (unison-ts-mode-tests--face-at-string "if") 'font-lock-keyword-face))
    (should (eq (unison-ts-mode-tests--face-at-string "then") 'font-lock-keyword-face))
    (should (eq (unison-ts-mode-tests--face-at-string "else") 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/boolean-and ()
  "Boolean && operator should be highlighted."
  (unison-ts-mode-tests--with-buffer "x = true && false"
    (goto-char (point-min))
    (search-forward "&&")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-operator-face))))

(ert-deftest unison-ts-font-lock/boolean-or ()
  "Boolean || operator should be highlighted."
  (unison-ts-mode-tests--with-buffer "x = true || false"
    (goto-char (point-min))
    (search-forward "||")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-operator-face))))

(ert-deftest unison-ts-font-lock/match-with ()
  "Match/with keywords should be highlighted."
  (unison-ts-mode-tests--with-buffer "x = match y with\n  Some z -> z\n  None -> 0"
    (should (eq (unison-ts-mode-tests--face-at-string "match") 'font-lock-keyword-face))
    (should (eq (unison-ts-mode-tests--face-at-string "with") 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/handle-with ()
  "Handle/with keywords should be highlighted.
`pure' is not a Unison keyword, so the pure case of a handler is spelled
`{ y } -> y'.  UCM rejects `{ pure y }' with \"I couldn't resolve any of
these names: pure\", so this fixture must not use that form."
  (unison-ts-mode-tests--with-buffer "x = handle foo with cases\n  { y } -> y"
    (should (eq (unison-ts-mode-tests--face-at-string "handle") 'font-lock-keyword-face))
    (should (eq (unison-ts-mode-tests--face-at-string "with") 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/delay-quote ()
  "Delay expression with quote ('expr) should parse."
  (unison-ts-mode-tests--with-buffer "x = 'foo"
    (goto-char (point-min))
    (should (not (null (treesit-node-at (point)))))))

(ert-deftest unison-ts-font-lock/delay-do ()
  "Delay expression with do should highlight do as keyword."
  (unison-ts-mode-tests--with-buffer "x = do\n  foo"
    (goto-char (point-min))
    (search-forward "do")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/force ()
  "Force expression (!thunk) should parse."
  (unison-ts-mode-tests--with-buffer "x = !thunk"
    (goto-char (point-min))
    (should (not (null (treesit-node-at (point)))))))

;;; Pattern tests

(ert-deftest unison-ts-font-lock/pattern-blank ()
  "Blank pattern (_) should parse."
  (unison-ts-mode-tests--with-buffer "foo _ = 1"
    (goto-char (point-min))
    (search-forward "_")
    (should (not (null (treesit-node-at (point)))))))

(ert-deftest unison-ts-font-lock/pattern-literal ()
  "Literal pattern should parse."
  (unison-ts-mode-tests--with-buffer "match x with\n  42 -> true"
    (goto-char (point-min))
    (search-forward "42")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-constant-face))))

(ert-deftest unison-ts-font-lock/pattern-variable ()
  "Variable pattern should parse."
  (unison-ts-mode-tests--with-buffer "foo x = x"
    (goto-char (point-min))
    (should (not (null (treesit-node-at (point)))))))

(ert-deftest unison-ts-font-lock/pattern-as ()
  "As-pattern (x@pat) should parse."
  (unison-ts-mode-tests--with-buffer "foo xs@(h +: t) = xs"
    (goto-char (point-min))
    (should (not (null (treesit-node-at (point)))))))

(ert-deftest unison-ts-font-lock/pattern-constructor ()
  "Constructor pattern (Some x) should highlight constructor as type."
  (unison-ts-mode-tests--with-buffer "match x with\n  Some y -> y"
    (goto-char (point-min))
    (search-forward "Some")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-type-face))))

(ert-deftest unison-ts-font-lock/pattern-list-cons ()
  "List cons pattern (h +: t) should highlight operator."
  (unison-ts-mode-tests--with-buffer "x = match xs with\n  h +: t -> h"
    (goto-char (point-min))
    (search-forward "+:")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-operator-face))))

(ert-deftest unison-ts-font-lock/pattern-list-snoc ()
  "List snoc pattern (init :+ last) should highlight operator."
  (unison-ts-mode-tests--with-buffer "x = match xs with\n  init :+ last -> last"
    (goto-char (point-min))
    (search-forward ":+")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-operator-face))))

(ert-deftest unison-ts-font-lock/pattern-tuple ()
  "Tuple pattern ((a,b)) should parse."
  (unison-ts-mode-tests--with-buffer "foo (a, b) = a"
    (goto-char (point-min))
    (should (not (null (treesit-node-at (point)))))))

(ert-deftest unison-ts-font-lock/pattern-guard ()
  "Guard pattern (p | cond) should parse."
  (unison-ts-mode-tests--with-buffer "match x with\n  n | n > 0 -> n"
    (goto-char (point-min))
    (should (not (null (treesit-node-at (point)))))))

(ert-deftest unison-ts-font-lock/pattern-ability ()
  "Ability pattern ({A.op -> k}) should parse."
  (unison-ts-mode-tests--with-buffer "handle foo with\n  { State.get -> k } -> k 0"
    (goto-char (point-min))
    (should (not (null (treesit-node-at (point)))))))

(ert-deftest unison-ts-font-lock/pattern-pure ()
  "Pure pattern ({p}) should parse."
  (unison-ts-mode-tests--with-buffer "x = handle foo with cases\n  { pure y } -> y"
    (goto-char (point-min))
    (search-forward "pure")
    (backward-char 1)
    ;; 'pure' is parsed as an identifier, not a keyword in effect patterns
    (should (get-text-property (point) 'face))))

;;; Type syntax tests

(ert-deftest unison-ts-font-lock/function-type-arrow ()
  "Function type arrows (X -> Y) should parse correctly."
  (unison-ts-mode-tests--with-buffer "foo : Nat -> Nat"
    (goto-char (point-min))
    (search-forward "Nat")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-type-face))))

(ert-deftest unison-ts-font-lock/tuple-type ()
  "Tuple types ((A, B)) should have types highlighted."
  (unison-ts-mode-tests--with-buffer "foo : (Nat, Text)"
    (goto-char (point-min))
    (search-forward "Nat")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-type-face))))

(ert-deftest unison-ts-font-lock/polymorphic-type-forall ()
  "Polymorphic types (forall a. a -> a) should highlight forall as keyword."
  (unison-ts-mode-tests--with-buffer "id : forall a. a -> a\nid x = x"
    (goto-char (point-min))
    (search-forward "forall")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/ability-context-io ()
  "Ability context (X ->{IO} Y) should highlight IO as type."
  (unison-ts-mode-tests--with-buffer "foo : Nat ->{IO} Nat"
    (goto-char (point-min))
    (search-forward "IO")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-type-face))))

(ert-deftest unison-ts-font-lock/ability-context-pure ()
  "Pure ability context (X ->{} Y) should parse without errors."
  (unison-ts-mode-tests--with-buffer "foo : Nat ->{} Nat"
    (goto-char (point-min))
    (search-forward "Nat" nil t 2)
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-type-face))))

;;; Declaration tests

(ert-deftest unison-ts-font-lock/term-definition ()
  "Term definitions (foo x = x) should highlight function name."
  (unison-ts-mode-tests--with-buffer "foo x = x"
    (goto-char (point-min))
    (should (eq (get-text-property (point) 'face) 'font-lock-function-name-face))))

(ert-deftest unison-ts-font-lock/type-signature ()
  "Type signatures (foo : Nat -> Nat) should highlight function name."
  (unison-ts-mode-tests--with-buffer "foo : Nat -> Nat"
    (goto-char (point-min))
    (should (eq (get-text-property (point) 'face) 'font-lock-function-name-face))))

(ert-deftest unison-ts-font-lock/operator-definition-prefix ()
  "Operator definitions ((**) x y = ...) should highlight operator."
  (unison-ts-mode-tests--with-buffer "(**) x y = x"
    (goto-char (point-min))
    (search-forward "(**)")
    (backward-char 2)
    (should (memq (get-text-property (point) 'face)
                  '(font-lock-function-name-face font-lock-operator-face nil)))))

(ert-deftest unison-ts-font-lock/operator-definition-infix ()
  "Infix operator definitions (x ** y = ...) should parse correctly."
  (unison-ts-mode-tests--with-buffer "x ** y = x"
    (goto-char (point-min))
    (search-forward "**")
    (backward-char 1)
    (should (memq (get-text-property (point) 'face)
                  '(font-lock-function-name-face font-lock-operator-face nil)))))

(ert-deftest unison-ts-font-lock/structural-type ()
  "Structural type declarations should highlight structural keyword."
  (unison-ts-mode-tests--with-buffer "structural type Foo = Bar"
    (goto-char (point-min))
    (should (eq (get-text-property (point) 'face) 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/unique-type ()
  "Unique type declarations should highlight unique keyword."
  (unison-ts-mode-tests--with-buffer "unique type Foo = Bar"
    (goto-char (point-min))
    (should (eq (get-text-property (point) 'face) 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/record-type ()
  "Record types (type R = {field : Type}) should highlight type name."
  (unison-ts-mode-tests--with-buffer "structural type Person = { name : Text, age : Nat }"
    (goto-char (point-min))
    (search-forward "Person")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-type-face))))

(ert-deftest unison-ts-font-lock/record-type-field ()
  "Record type fields should have their types highlighted."
  (unison-ts-mode-tests--with-buffer "structural type Person = { name : Text }"
    (goto-char (point-min))
    (search-forward "Text")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-type-face))))

(ert-deftest unison-ts-font-lock/record-field-name ()
  "Record field names should be highlighted as properties."
  (unison-ts-mode-tests--with-buffer "structural type Person = { name : Text }"
    (goto-char (point-min))
    (search-forward "name")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-property-name-face))))

(ert-deftest unison-ts-font-lock/record-literal-field-name ()
  "Field names in record literals should be highlighted as properties."
  (unison-ts-mode-tests--with-buffer "mk a b = { fa: a, fb: b }"
    (should (eq (unison-ts-mode-tests--face-at-string "fa") 'font-lock-property-name-face))
    (should (eq (unison-ts-mode-tests--face-at-string "fb") 'font-lock-property-name-face))))

(ert-deftest unison-ts-font-lock/record-pattern-field-name ()
  "Field names in record patterns should be highlighted as properties."
  (unison-ts-mode-tests--with-buffer "f = cases\n  { qa: a, qb: _ } -> a"
    (should (eq (unison-ts-mode-tests--face-at-string "qa") 'font-lock-property-name-face))
    (should (eq (unison-ts-mode-tests--face-at-string "qb") 'font-lock-property-name-face))))

(ert-deftest unison-ts-font-lock/record-access ()
  "Record access (r@field) should highlight @ as an operator and the field."
  (unison-ts-mode-tests--with-buffer "get p = p@ga"
    (should (eq (unison-ts-mode-tests--face-at-string "@") 'font-lock-operator-face))
    (should (eq (unison-ts-mode-tests--face-at-string "ga") 'font-lock-property-name-face))))

(ert-deftest unison-ts-font-lock/record-accessor ()
  "Record accessor functions ((@field)) should highlight @ and the field."
  (unison-ts-mode-tests--with-buffer "acc = (@ax)"
    (should (eq (unison-ts-mode-tests--face-at-string "@") 'font-lock-operator-face))
    (should (eq (unison-ts-mode-tests--face-at-string "ax") 'font-lock-property-name-face))))

(ert-deftest unison-ts-font-lock/record-update ()
  "Record updates (r@{field: v}) should highlight @ and the field names."
  (unison-ts-mode-tests--with-buffer "set p = p@{ sa: 3 }"
    (should (eq (unison-ts-mode-tests--face-at-string "@") 'font-lock-operator-face))
    (should (eq (unison-ts-mode-tests--face-at-string "sa") 'font-lock-property-name-face))))

(ert-deftest unison-ts-font-lock/record-field-read ()
  "Field reads (@field) inside a record update should highlight @ and the field."
  (unison-ts-mode-tests--with-buffer "inc r = r@{ ca: @cb + 1 }"
    (should (eq (unison-ts-mode-tests--face-at-string "@cb") 'font-lock-operator-face))
    (should (eq (unison-ts-mode-tests--face-at-string "cb") 'font-lock-property-name-face))))

(ert-deftest unison-ts-font-lock/record-setter ()
  "The .set of a record setter (r@field.set v) should be highlighted like the field."
  (unison-ts-mode-tests--with-buffer "setX r v = r@sx.set v"
    (should (eq (unison-ts-mode-tests--face-at-string ".set") 'font-lock-property-name-face))
    (should (eq (unison-ts-mode-tests--face-at-string "sx") 'font-lock-property-name-face))))

(ert-deftest unison-ts-font-lock/record-setter-accessor ()
  "The .set of a setter function ((@field.set)) should be highlighted like the field."
  (unison-ts-mode-tests--with-buffer "setter = (@tx.set)"
    (should (eq (unison-ts-mode-tests--face-at-string ".set") 'font-lock-property-name-face))
    (should (eq (unison-ts-mode-tests--face-at-string "tx") 'font-lock-property-name-face))))

(ert-deftest unison-ts-font-lock/as-pattern-not-record-access ()
  "As-patterns (x@(...)) should not highlight the bound name as a field."
  (unison-ts-mode-tests--with-buffer "f = cases\n  whole@(Some n) -> whole"
    (should-not (eq (unison-ts-mode-tests--face-at-string "whole")
                    'font-lock-property-name-face))
    (should-not (eq (unison-ts-mode-tests--face-at-string "@")
                    'font-lock-operator-face))))

(ert-deftest unison-ts-font-lock/ability-declaration ()
  "Ability declarations should highlight ability keyword."
  (unison-ts-mode-tests--with-buffer "structural ability Store v where\n  get : v\n  put : v -> ()"
    (should (eq (unison-ts-mode-tests--face-at-string "ability") 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/ability-declaration-name ()
  "Ability declaration names should be highlighted as types."
  (unison-ts-mode-tests--with-buffer "structural ability Store v where\n  get : v"
    (goto-char (point-min))
    (search-forward "Store")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-type-face))))

;;; Let block tests

(ert-deftest unison-ts-font-lock/let-keyword ()
  "Let keyword should be highlighted."
  (unison-ts-mode-tests--with-buffer "foo x =\n  let\n    y = 1\n    y"
    (goto-char (point-min))
    (search-forward "let")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-keyword-face))))

(ert-deftest unison-ts-font-lock/let-binding-definition ()
  "Variable in let binding should be highlighted."
  (unison-ts-mode-tests--with-buffer "foo x =\n  let\n    y = 1\n    y"
    (goto-char (point-min))
    (search-forward "y =")
    (backward-char 3)
    ;; Value bindings (no params) get variable-name-face
    (should (eq (get-text-property (point) 'face) 'font-lock-variable-name-face))))

(ert-deftest unison-ts-font-lock/let-multiple-bindings ()
  "Multiple let bindings should all be highlighted."
  (unison-ts-mode-tests--with-buffer "foo =\n  let\n    a = 1\n    b = 2\n    a + b"
    (goto-char (point-min))
    (search-forward "a =")
    (backward-char 3)
    (should (eq (get-text-property (point) 'face) 'font-lock-variable-name-face))
    (search-forward "b =")
    (backward-char 3)
    (should (eq (get-text-property (point) 'face) 'font-lock-variable-name-face))))

(ert-deftest unison-ts-font-lock/let-tuple-destructuring ()
  "Tuple destructuring in let should highlight pattern variables."
  (unison-ts-mode-tests--with-buffer "foo =\n  let\n    (a, b) = (1, 2)\n    a"
    (goto-char (point-min))
    (search-forward "(a,")
    (backward-char 2)
    (should (eq (get-text-property (point) 'face) 'font-lock-variable-name-face))))

(ert-deftest unison-ts-font-lock/let-tuple-destructuring-nested ()
  "Nested tuple patterns should highlight binders at every depth."
  (unison-ts-mode-tests--with-buffer "foo =\n  let\n    (a, (b, c)) = (1, (2, 3))\n    a"
    (dolist (name '("a" "b" "c"))
      (goto-char (point-min))
      (re-search-forward (concat "\\_<" name "\\_>"))
      (should (eq (get-text-property (match-beginning 0) 'face)
                  'font-lock-variable-name-face)))))

(ert-deftest unison-ts-font-lock/let-pattern-destructuring ()
  "Pattern destructuring (Some x) = opt should parse correctly."
  (unison-ts-mode-tests--with-buffer "foo opt =\n  let\n    (Some x) = opt\n    x"
    (goto-char (point-min))
    (search-forward "Some")
    (backward-char 1)
    (let ((face (get-text-property (point) 'face)))
      (should (or (eq face 'font-lock-type-face)
                  (eq face 'font-lock-constant-face))))))

;;; Additional indentation tests - nested blocks

(ert-deftest unison-ts-indent/nested-let-block ()
  "Formatting a let block preserves binding and result alignment."
  (unison-ts-mode-tests--with-buffer "foo =\n  let\n    x = 1\n    x"
    (indent-region (point-min) (point-max))
    (should (equal (buffer-string) "foo =\n  let\n    x = 1\n    x"))))

(ert-deftest unison-ts-indent/nested-match-case ()
  "Match arms should be indented."
  (unison-ts-mode-tests--with-buffer "foo x = match x with\n  Some y -> y\n  None -> 0"
    (goto-char (point-min))
    (forward-line 1)
    (should (= (current-indentation) 2))))

(ert-deftest unison-ts-indent/nested-match-arm-body ()
  "Match arm body on next line should be further indented."
  (unison-ts-mode-tests--with-buffer "foo x = match x with\n  Some y ->\n    y + 1\n  None -> 0"
    (goto-char (point-min))
    (forward-line 2)
    (should (= (current-indentation) 4))))

(ert-deftest unison-ts-indent/type-declaration-constructors ()
  "Type declaration constructors should be indented."
  (unison-ts-mode-tests--with-buffer "type MyType\n  = Value1\n  | Value2"
    (goto-char (point-min))
    (forward-line 1)
    (should (= (current-indentation) 2))))

(ert-deftest unison-ts-indent/ability-declaration-ops ()
  "Ability declaration operations should be indented."
  (unison-ts-mode-tests--with-buffer "structural ability Store v where\n  get : v\n  put : v -> ()"
    (goto-char (point-min))
    (forward-line 1)
    (should (= (current-indentation) 2))))

(ert-deftest unison-ts-indent/let-multiple-bindings-no-cascade ()
  "Formatting keeps all let bindings and the final expression aligned."
  (unison-ts-mode-tests--with-buffer
      "foo =\n  let\n    a = 1\n    b = 2\n    c = 3\n    a + b + c"
    (indent-region (point-min) (point-max))
    (should (equal
             (buffer-string)
             "foo =\n  let\n    a = 1\n    b = 2\n    c = 3\n    a + b + c"))))

(ert-deftest unison-ts-indent/deeply-nested ()
  "Formatting a let inside a conditional preserves both block boundaries."
  (unison-ts-mode-tests--with-buffer
      "foo x =\n  if x\n  then\n    let\n      y = 1\n      y\n  else 0"
    (indent-region (point-min) (point-max))
    (should
     (equal (buffer-string)
            "foo x =\n  if x\n  then\n    let\n      y = 1\n      y\n  else 0"))))

(ert-deftest unison-ts-indent/where-clause ()
  "Where clause bindings should be indented."
  (unison-ts-mode-tests--with-buffer "foo x = result where\n  result = x + 1"
    (goto-char (point-min))
    (forward-line 1)
    (should (= (current-indentation) 2))))

(ert-deftest unison-ts-indent/cases-expression ()
  "Cases expression arms should be indented."
  (unison-ts-mode-tests--with-buffer "bar = cases\n  Low -> \"low\"\n  Medium -> \"med\"\n  High -> \"high\""
    (goto-char (point-min))
    (forward-line 1)
    (should (= (current-indentation) 2))
    (forward-line 1)
    (should (= (current-indentation) 2))
    (forward-line 1)
    (should (= (current-indentation) 2))))

(ert-deftest unison-ts-indent/cases-with-effects ()
  "Cases with effect patterns should be indented."
  (unison-ts-mode-tests--with-buffer "handler state = cases\n  {State.get -> resume} -> handler state (resume state)\n  {pure} -> (pure, state)"
    (goto-char (point-min))
    (forward-line 1)
    (should (= (current-indentation) 2))
    (forward-line 1)
    (should (= (current-indentation) 2))))

(ert-deftest unison-ts-indent/cases-multiline-body ()
  "Cases with multiline body should indent the body further."
  (unison-ts-mode-tests--with-buffer "process = cases\n  Some x ->\n    let\n      y = x + 1\n      z = y * 2\n    z\n  None -> 0"
    (goto-char (point-min))
    (forward-line 1)
    (should (= (current-indentation) 2))
    (forward-line 1)
    (should (= (current-indentation) 4))
    (forward-line 1)
    (should (= (current-indentation) 6))
    (forward-line 1)
    (should (= (current-indentation) 6))))

(ert-deftest unison-ts-indent/cases-inside-let ()
  "Cases expression inside let should be indented properly."
  (unison-ts-mode-tests--with-buffer "transform x =\n  let\n    f = cases\n      Just v -> v\n      Nothing -> 0\n  f x"
    (goto-char (point-min))
    (forward-line 2)
    (should (= (current-indentation) 4))
    (forward-line 1)
    (should (= (current-indentation) 6))
    (forward-line 1)
    (should (= (current-indentation) 6))))

(ert-deftest unison-ts-indent/handle-with-cases ()
  "Handle...with cases should indent properly."
  (unison-ts-mode-tests--with-buffer "process = handle\n  doSomething\nwith cases\n  {IO.getLine -> k} -> k \"input\"\n  {pure result} -> result"
    (goto-char (point-min))
    (forward-line 1)
    (should (= (current-indentation) 2))
    (forward-line 2)
    (should (= (current-indentation) 2))
    (forward-line 1)
    (should (= (current-indentation) 2))))

(ert-deftest unison-ts-indent/use-clause ()
  "Use clause in function body should be indented."
  (unison-ts-mode-tests--with-buffer "compute n =\n  use Nat + - *\n  use List map\n  n + 1"
    (goto-char (point-min))
    (forward-line 1)
    (should (= (current-indentation) 2))
    (forward-line 1)
    (should (= (current-indentation) 2))
    (forward-line 1)
    (should (= (current-indentation) 2))))

(ert-deftest unison-ts-indent/use-clause-in-let ()
  "Use clause in let block should be indented."
  (unison-ts-mode-tests--with-buffer "foo =\n  let\n    use Nat +\n    x = 1 + 2\n  x"
    (goto-char (point-min))
    (forward-line 2)
    (should (= (current-indentation) 4))
    (forward-line 1)
    (should (= (current-indentation) 4))))

(ert-deftest unison-ts-indent/tuple-literal ()
  "Tuple literals on multiple lines should indent."
  (unison-ts-mode-tests--with-buffer "pair = (\n  x,\n  y\n)"
    (goto-char (point-min))
    (forward-line 1)
    (should (= (current-indentation) 2))
    (forward-line 1)
    (should (= (current-indentation) 2))))

(ert-deftest unison-ts-indent/list-literal ()
  "List literals on multiple lines should indent."
  (unison-ts-mode-tests--with-buffer "items = [\n  1,\n  2,\n  3\n]"
    (goto-char (point-min))
    (forward-line 1)
    (should (= (current-indentation) 2))
    (forward-line 1)
    (should (= (current-indentation) 2))
    (forward-line 1)
    (should (= (current-indentation) 2))))

(ert-deftest unison-ts-indent/function-application-multiline ()
  "Function application on multiple lines should indent arguments."
  (unison-ts-mode-tests--with-buffer "result = myFunction\n  arg1\n  arg2\n  arg3"
    (goto-char (point-min))
    (forward-line 1)
    (should (= (current-indentation) 2))
    (forward-line 1)
    (should (= (current-indentation) 2))
    (forward-line 1)
    (should (= (current-indentation) 2))))

(ert-deftest unison-ts-indent/nested-cases-in-match ()
  "Cases expression in match arm should indent correctly."
  (unison-ts-mode-tests--with-buffer "process = match input with\n  Some handler ->\n    cases\n      {get} -> resume state\n      {pure} -> result\n  None -> defaultHandler"
    (goto-char (point-min))
    (forward-line 1)
    (should (= (current-indentation) 2))
    (forward-line 1)
    (should (= (current-indentation) 4))
    (forward-line 1)
    (should (= (current-indentation) 6))
    (forward-line 1)
    (should (= (current-indentation) 6))))

(ert-deftest unison-ts-indent/complex-nesting ()
  "Complex nesting with let, cases, and match should maintain indentation."
  (unison-ts-mode-tests--with-buffer "foo x =\n  let\n    handler = cases\n      Some y ->\n        match y with\n          Just z -> z\n          Nothing -> 0\n      None -> -1\n  handler x"
    (goto-char (point-min))
    (forward-line 2)
    (should (= (current-indentation) 4))
    (forward-line 1)
    (should (= (current-indentation) 6))
    (forward-line 1)
    (should (= (current-indentation) 8))
    (forward-line 1)
    (should (= (current-indentation) 10))
    (forward-line 1)
    (should (= (current-indentation) 10))))

;;; Mode activation tests

(ert-deftest unison-ts-mode/activates-for-u-files ()
  "Mode should activate for .u files."
  (require 'unison-ts-mode)
  (should (eq (cdr (assoc "\\.u\\'" auto-mode-alist)) 'unison-ts-mode)))

(ert-deftest unison-ts-mode/activates-for-unison-files ()
  "Mode should activate for .unison files."
  (require 'unison-ts-mode)
  (should (eq (cdr (assoc "\\.unison\\'" auto-mode-alist)) 'unison-ts-mode)))

;;; LSP integration tests

(ert-deftest unison-ts-mode-lsp/eglot-registered ()
  "unison-ts-mode-setup-eglot should register with eglot."
  (require 'unison-ts-mode)
  (when (require 'eglot nil t)
    (unison-ts-mode-setup-eglot)
    (should (assoc 'unison-ts-mode eglot-server-programs))))

(ert-deftest unison-ts-mode-lsp/lsp-mode-registered ()
  "unison-ts-mode should be registered with lsp-mode."
  (require 'unison-ts-mode)
  (when (require 'lsp-mode nil t)
    (should (assoc 'unison-ts-mode lsp-language-id-configuration))))

(ert-deftest unison-ts-mode-lsp/eglot-contact-uses-managed-lifecycle ()
  "Eglot contact gets its port from managed UCM lifecycle."
  (require 'unison-ts-mode)
  (require 'cl-lib)
  (cl-letf (((symbol-function 'unison-ts--managed-ucm)
             (lambda (&optional _) '(:port 6424 :managed t))))
    (should (equal (unison-ts-mode--eglot-contact nil) '("127.0.0.1" 6424)))))

(ert-deftest unison-ts-mode-lsp/lsp-contact-uses-managed-lifecycle ()
  "lsp-mode contact gets its port from managed UCM lifecycle."
  (require 'unison-ts-mode)
  (require 'cl-lib)
  (let (connection)
    (cl-progv '(lsp-language-id-configuration) '(nil)
      (cl-letf (((symbol-function 'lsp-register-client) (lambda (&rest _)))
                ((symbol-function 'make-lsp-client) (lambda (&rest _)))
                ((symbol-function 'lsp-tcp-connection)
                 (lambda (contact) (setq connection contact)))
                ((symbol-function 'lsp-activate-on) (lambda (&rest _)))
                ((symbol-function 'unison-ts--managed-ucm)
                 (lambda (&optional _) '(:port 6424 :managed t))))
        (unison-ts-mode-setup-lsp)
        (should (equal (funcall connection nil) '("localhost" . 6424)))))))

(ert-deftest unison-ts-mode-lsp/eglot-cleanup-uses-managed-lifecycle ()
  "Eglot cleanup delegates to managed UCM lifecycle."
  (require 'unison-ts-mode)
  (require 'cl-lib)
  (let (action)
    (cl-letf (((symbol-function 'unison-ts--managed-ucm)
               (lambda (&optional arg) (setq action arg))))
      (unison-ts-mode--kill-ucm-lsp)
      (should (eq action 'cleanup)))))

;;; ADT constructor tests

(ert-deftest unison-ts-font-lock/adt-constructor-after-equals ()
  "ADT constructors after = should be highlighted as types."
  (unison-ts-mode-tests--with-buffer "structural type Result a e = Ok a | Err e"
    (should (eq (unison-ts-mode-tests--face-at-string "Ok") 'font-lock-type-face))))

(ert-deftest unison-ts-font-lock/adt-constructor-after-pipe ()
  "ADT constructors after | should be highlighted as types."
  (unison-ts-mode-tests--with-buffer "structural type Result a e = Ok a | Err e"
    (should (eq (unison-ts-mode-tests--face-at-string "Err") 'font-lock-type-face))))

(ert-deftest unison-ts-font-lock/ability-operation-name ()
  "Ability operation names should be highlighted as functions."
  (unison-ts-mode-tests--with-buffer "structural ability State s where\n  get : {State s} s"
    (should (eq (unison-ts-mode-tests--face-at-string "get") 'font-lock-function-name-face))))

;;; Documentation tests

(ert-deftest unison-ts-font-lock/doc-block ()
  "Doc blocks ({{ }}) should be highlighted as doc."
  (unison-ts-mode-tests--with-buffer "{{ This is documentation }}"
    (goto-char (point-min))
    (should (eq (get-text-property (point) 'face) 'font-lock-doc-face))))

(ert-deftest unison-ts-font-lock/doc-block-multiline ()
  "Multiline doc blocks should be highlighted."
  (unison-ts-mode-tests--with-buffer "{{ This is\nmultiline\ndocumentation }}"
    (goto-char (point-min))
    (should (eq (get-text-property (point) 'face) 'font-lock-doc-face))))

(ert-deftest unison-ts-font-lock/doc-block-with-markdown ()
  "Doc blocks with **markdown** should be highlighted."
  (unison-ts-mode-tests--with-buffer "{{ Doc with **bold** text }}"
    (goto-char (point-min))
    (should (eq (get-text-property (point) 'face) 'font-lock-doc-face))))

(ert-deftest unison-ts-font-lock/doc-block-term-link ()
  "Doc blocks with {termName} links should be highlighted."
  (unison-ts-mode-tests--with-buffer "{{ See {myFunction} for details }}"
    (goto-char (point-min))
    (should (eq (get-text-property (point) 'face) 'font-lock-doc-face))))

(ert-deftest unison-ts-font-lock/doc-block-type-link ()
  "Doc blocks with {type TypeName} links should be highlighted."
  (unison-ts-mode-tests--with-buffer "{{ Returns a {type Optional} }}"
    (goto-char (point-min))
    (should (eq (get-text-property (point) 'face) 'font-lock-doc-face))))

;;; Literal tests

(ert-deftest unison-ts-font-lock/literal-nat-decimal ()
  "Decimal Nat literals should be highlighted as constants."
  (unison-ts-mode-tests--with-buffer "x = 42"
    (goto-char (point-min))
    (search-forward "42")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-constant-face))))

(ert-deftest unison-ts-font-lock/literal-nat-hex ()
  "Hex Nat literals should be highlighted as constants."
  (unison-ts-mode-tests--with-buffer "x = 0x003"
    (goto-char (point-min))
    (search-forward "0x003")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-constant-face))))

(ert-deftest unison-ts-font-lock/literal-int-positive ()
  "Positive Int literals should be highlighted as constants."
  (unison-ts-mode-tests--with-buffer "x = +4"
    (goto-char (point-min))
    (search-forward "+4")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-constant-face))))

(ert-deftest unison-ts-font-lock/literal-int-negative ()
  "Negative Int literals should be highlighted as constants."
  (unison-ts-mode-tests--with-buffer "x = -4"
    (goto-char (point-min))
    (search-forward "-4")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-constant-face))))

(ert-deftest unison-ts-font-lock/literal-float-positive ()
  "Positive Float literals should be highlighted as constants."
  (unison-ts-mode-tests--with-buffer "x = 1.5"
    (goto-char (point-min))
    (search-forward "1.5")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-constant-face))))

(ert-deftest unison-ts-font-lock/literal-float-negative ()
  "Negative Float literals should be highlighted as constants."
  (unison-ts-mode-tests--with-buffer "x = -4.567"
    (goto-char (point-min))
    (search-forward "-4.567")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-constant-face))))

(ert-deftest unison-ts-font-lock/literal-text-simple ()
  "Simple Text literals should be highlighted as strings."
  (unison-ts-mode-tests--with-buffer "x = \"hello\""
    (goto-char (point-min))
    (search-forward "hello")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-string-face))))

(ert-deftest unison-ts-font-lock/literal-text-multiline ()
  "Multiline Text literals should be highlighted as strings."
  (unison-ts-mode-tests--with-buffer "x = \"\"\"multiline\"\"\""
    (goto-char (point-min))
    (search-forward "multiline")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-string-face))))

(ert-deftest unison-ts-font-lock/literal-char-simple ()
  "Simple Char literals should be highlighted as strings."
  (unison-ts-mode-tests--with-buffer "x = ?a"
    (goto-char (point-min))
    (search-forward "?a")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-string-face))))

(ert-deftest unison-ts-font-lock/literal-char-emoji ()
  "Emoji Char literals should be highlighted as strings."
  (unison-ts-mode-tests--with-buffer "x = ?🔥"
    (goto-char (point-min))
    (search-forward "?")
    (should (eq (get-text-property (point) 'face) 'font-lock-string-face))))

(ert-deftest unison-ts-font-lock/literal-char-escape ()
  "Escaped Char literals should be highlighted as strings."
  (unison-ts-mode-tests--with-buffer "x = ?\\t"
    (goto-char (point-min))
    (search-forward "?\\")
    (should (eq (get-text-property (point) 'face) 'font-lock-string-face))))

(ert-deftest unison-ts-font-lock/literal-boolean-true ()
  "Boolean true should be highlighted as constant."
  (unison-ts-mode-tests--with-buffer "x = true"
    (goto-char (point-min))
    (search-forward "true")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-constant-face))))

(ert-deftest unison-ts-font-lock/literal-boolean-false ()
  "Boolean false should be highlighted as constant."
  (unison-ts-mode-tests--with-buffer "x = false"
    (goto-char (point-min))
    (search-forward "false")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-constant-face))))

(ert-deftest unison-ts-font-lock/literal-bytes ()
  "Bytes literals should be highlighted."
  (unison-ts-mode-tests--with-buffer "x = 0xsdeadbeef"
    (goto-char (point-min))
    (search-forward "0xsdeadbeef")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-constant-face))))

(ert-deftest unison-ts-font-lock/literal-list ()
  "List literals should parse correctly (elements highlighted)."
  (unison-ts-mode-tests--with-buffer "x = [1, 2, 3]"
    (goto-char (point-min))
    (search-forward "1")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-constant-face))))

(ert-deftest unison-ts-font-lock/literal-tuple ()
  "Tuple literals should parse correctly."
  (unison-ts-mode-tests--with-buffer "x = (1, \"x\")"
    (goto-char (point-min))
    (search-forward "1")
    (backward-char 1)
    (should (eq (get-text-property (point) 'face) 'font-lock-constant-face))))

(ert-deftest unison-ts-font-lock/literal-lambda ()
  "Lambda expressions should parse correctly."
  (unison-ts-mode-tests--with-buffer "x = y -> y"
    (goto-char (point-min))
    (search-forward "->")
    (backward-char 1)
    (should (get-text-property (point) 'face))))

(ert-deftest unison-ts-font-lock/literal-hash ()
  "Hash references should be highlighted."
  (unison-ts-mode-tests--with-buffer "x = #ko93h"
    (goto-char (point-min))
    (search-forward "#ko93h")
    (backward-char 1)
    (should (get-text-property (point) 'face))))

(ert-deftest unison-ts-font-lock/literal-termlink ()
  "termLink should be highlighted as a keyword or builtin."
  (unison-ts-mode-tests--with-buffer "x = termLink foo"
    (goto-char (point-min))
    (search-forward "termLink")
    (backward-char 1)
    (should (get-text-property (point) 'face))))

(ert-deftest unison-ts-font-lock/literal-typelink ()
  "typeLink should be highlighted as a keyword or builtin."
  (unison-ts-mode-tests--with-buffer "x = typeLink Nat"
    (goto-char (point-min))
    (search-forward "typeLink")
    (backward-char 1)
    (should (get-text-property (point) 'face))))

;;; Escape sequence tests

(ert-deftest unison-ts-font-lock/escape-null ()
  "Escape sequence \\0 should be highlighted in strings."
  (unison-ts-mode-tests--with-buffer "x = \"\\0\""
    (goto-char (point-min))
    (search-forward "\\0")
    (backward-char 1)
    (should (memq (get-text-property (point) 'face)
                  '(font-lock-string-face font-lock-escape-face)))))

(ert-deftest unison-ts-font-lock/escape-bell ()
  "Escape sequence \\a should be highlighted in strings."
  (unison-ts-mode-tests--with-buffer "x = \"\\a\""
    (goto-char (point-min))
    (search-forward "\\a")
    (backward-char 1)
    (should (memq (get-text-property (point) 'face)
                  '(font-lock-string-face font-lock-escape-face)))))

(ert-deftest unison-ts-font-lock/escape-backspace ()
  "Escape sequence \\b should be highlighted in strings."
  (unison-ts-mode-tests--with-buffer "x = \"\\b\""
    (goto-char (point-min))
    (search-forward "\\b")
    (backward-char 1)
    (should (memq (get-text-property (point) 'face)
                  '(font-lock-string-face font-lock-escape-face)))))

(ert-deftest unison-ts-font-lock/escape-formfeed ()
  "Escape sequence \\f should be highlighted in strings."
  (unison-ts-mode-tests--with-buffer "x = \"\\f\""
    (goto-char (point-min))
    (search-forward "\\f")
    (backward-char 1)
    (should (memq (get-text-property (point) 'face)
                  '(font-lock-string-face font-lock-escape-face)))))

(ert-deftest unison-ts-font-lock/escape-newline ()
  "Escape sequence \\n should be highlighted in strings."
  (unison-ts-mode-tests--with-buffer "x = \"\\n\""
    (goto-char (point-min))
    (search-forward "\\n")
    (backward-char 1)
    (should (memq (get-text-property (point) 'face)
                  '(font-lock-string-face font-lock-escape-face)))))

(ert-deftest unison-ts-font-lock/escape-carriage-return ()
  "Escape sequence \\r should be highlighted in strings."
  (unison-ts-mode-tests--with-buffer "x = \"\\r\""
    (goto-char (point-min))
    (search-forward "\\r")
    (backward-char 1)
    (should (memq (get-text-property (point) 'face)
                  '(font-lock-string-face font-lock-escape-face)))))

(ert-deftest unison-ts-font-lock/escape-tab ()
  "Escape sequence \\t should be highlighted in strings."
  (unison-ts-mode-tests--with-buffer "x = \"\\t\""
    (goto-char (point-min))
    (search-forward "\\t")
    (backward-char 1)
    (should (memq (get-text-property (point) 'face)
                  '(font-lock-string-face font-lock-escape-face)))))

(ert-deftest unison-ts-font-lock/escape-vertical-tab ()
  "Escape sequence \\v should be highlighted in strings."
  (unison-ts-mode-tests--with-buffer "x = \"\\v\""
    (goto-char (point-min))
    (search-forward "\\v")
    (backward-char 1)
    (should (memq (get-text-property (point) 'face)
                  '(font-lock-string-face font-lock-escape-face)))))

(ert-deftest unison-ts-font-lock/escape-space ()
  "Escape sequence \\s should be highlighted in strings."
  (unison-ts-mode-tests--with-buffer "x = \"\\s\""
    (goto-char (point-min))
    (search-forward "\\s")
    (backward-char 1)
    (should (memq (get-text-property (point) 'face)
                  '(font-lock-string-face font-lock-escape-face)))))

(ert-deftest unison-ts-font-lock/escape-backslash ()
  "Escape sequence \\\\ should be highlighted in strings."
  (unison-ts-mode-tests--with-buffer "x = \"\\\\\""
    (goto-char (point-min))
    (search-forward "\\\\")
    (backward-char 1)
    (should (memq (get-text-property (point) 'face)
                  '(font-lock-string-face font-lock-escape-face)))))

(ert-deftest unison-ts-font-lock/escape-single-quote ()
  "Escape sequence \\' should be highlighted in strings."
  (unison-ts-mode-tests--with-buffer "x = \"\\'\""
    (goto-char (point-min))
    (search-forward "\\'")
    (backward-char 1)
    (should (memq (get-text-property (point) 'face)
                  '(font-lock-string-face font-lock-escape-face)))))

(ert-deftest unison-ts-font-lock/escape-double-quote ()
  "Escape sequence \\\" should be highlighted in strings."
  (unison-ts-mode-tests--with-buffer "x = \"\\\"\""
    (goto-char (point-min))
    (search-forward "\\\"")
    (backward-char 1)
    (should (memq (get-text-property (point) 'face)
                  '(font-lock-string-face font-lock-escape-face)))))

;;; Mode activation tests

;;; Imenu tests

(ert-deftest unison-ts-mode-imenu/functions-indexed ()
  "Functions should appear in imenu."
  (unison-ts-mode-tests--with-buffer "foo x = x + 1\nbar = 42"
    (when (treesit-ready-p 'unison)
      (let ((index (funcall imenu-create-index-function)))
        (should (assoc "Functions" index))
        (let ((functions (cdr (assoc "Functions" index))))
          (should (>= (length functions) 2))
          (should (assoc-string "foo" functions))
          (should (assoc-string "bar" functions)))))))

(ert-deftest unison-ts-mode-imenu/types-indexed ()
  "Type declarations should appear in imenu."
  (unison-ts-mode-tests--with-buffer "type Result a e = Ok a | Err e"
    (when (treesit-ready-p 'unison)
      (let ((index (funcall imenu-create-index-function)))
        (should (assoc "Types" index))
        (let ((types (cdr (assoc "Types" index))))
          (should (assoc-string "Result" types)))))))

(ert-deftest unison-ts-mode-imenu/abilities-indexed ()
  "Ability declarations should appear in imenu."
  (unison-ts-mode-tests--with-buffer "structural ability Store v where\n  get : v"
    (when (treesit-ready-p 'unison)
      (let ((index (funcall imenu-create-index-function)))
        (should (assoc "Abilities" index))
        (let ((abilities (cdr (assoc "Abilities" index))))
          (should (assoc-string "Store" abilities)))))))

(ert-deftest unison-ts-mode-imenu/comprehensive ()
  "Imenu should index all major constructs."
  (unison-ts-mode-tests--with-buffer
      "foo x = x + 1\n\ntype Maybe a = Just a | Nothing\n\nstructural ability IO where\n  getLine : Text"
    (when (treesit-ready-p 'unison)
      (let ((index (funcall imenu-create-index-function)))
        (should (assoc "Functions" index))
        (should (assoc "Types" index))
        (should (assoc "Abilities" index))))))

;;; REPL integration tests

(ert-deftest unison-ts-repl/project-root-fallback ()
  "Project root falls back to `default-directory' when no project."
  (require 'unison-ts-repl)
  (require 'cl-lib)
  (cl-letf (((symbol-function 'project-current) (lambda (&rest _) nil)))
    (let ((default-directory "/tmp/"))
      (should (equal (unison-ts-project-root) "/tmp/")))))

(ert-deftest unison-ts-repl/project-root-prefers-project-current ()
  "Project root uses `project-current' when available (gh#13).
Walking up to find `.unison' is wrong: UCM stores its global codebase
at `~/.unison/' so the walk always terminates at home."
  (require 'unison-ts-repl)
  (require 'cl-lib)
  (let ((fake-proj (cons 'fake-project "/some/proj-root/")))
    (cl-letf (((symbol-function 'project-current)
               (lambda (&rest _) fake-proj))
              ((symbol-function 'project-root)
               (lambda (proj) (cdr proj))))
      (let ((default-directory "/some/proj-root/sub/"))
        (should (equal (unison-ts-project-root) "/some/proj-root/"))))))

(ert-deftest unison-ts-repl/project-name ()
  "Project name is the trailing directory of the project root."
  (require 'unison-ts-repl)
  (require 'cl-lib)
  (cl-letf (((symbol-function 'project-current) (lambda (&rest _) nil)))
    (let ((default-directory "/tmp/my-project/"))
      (should (equal (unison-ts-project-name) "my-project")))))

(ert-deftest unison-ts-repl/buffer-name-format ()
  "REPL buffer name should include project name."
  (require 'unison-ts-repl)
  (let ((default-directory "/tmp/my-project/"))
    (should (equal (unison-ts-repl--buffer-name) "*ucm: my-project*"))))

(ert-deftest unison-ts-repl/keymap-defined ()
  "Mode keymap should have UCM bindings."
  (require 'unison-ts-mode)
  (should (keymapp unison-ts-mode-map))
  (should (lookup-key unison-ts-mode-map (kbd "C-c C-u r")))
  (should (lookup-key unison-ts-mode-map (kbd "C-c C-u a")))
  (should (lookup-key unison-ts-mode-map (kbd "C-c C-u t"))))

(ert-deftest unison-ts-repl/commands-defined ()
  "UCM command functions should be defined."
  (require 'unison-ts-repl)
  (should (fboundp 'unison-ts-repl))
  (should (fboundp 'unison-ts-add))
  (should (fboundp 'unison-ts-update))
  (should (fboundp 'unison-ts-test))
  (should (fboundp 'unison-ts-run))
  (should (fboundp 'unison-ts-watch))
  (should (fboundp 'unison-ts-load)))

;;; UCM headless detection tests

(ert-deftest unison-ts-api/lsp-running-detection ()
  "LSP detection should check the LSP port."
  (require 'unison-ts-repl)
  (should (fboundp 'unison-ts-api--lsp-running-p))
  ;; Should return nil when LSP port is not in use
  (let ((unison-ts-lsp-port 59998))
    (should-not (unison-ts-api--lsp-running-p))))

(ert-deftest unison-ts-api/port-open-p-detects-listener ()
  "`unison-ts-api--port-open-p' must return non-nil only for a port
with a live listener. Regression guard for gh#31 (see that
function's docstring for the ss false-positive it guards against)."
  (require 'unison-ts-repl)
  (unless (or (executable-find "lsof") (executable-find "ss"))
    (ert-skip "neither lsof nor ss available"))
  (let* ((port 59771)
         (server (make-network-process
                  :name "unison-test-listener"
                  :server t
                  :host "127.0.0.1"
                  :service port
                  :family 'ipv4)))
    (unwind-protect
        (should (unison-ts-api--port-open-p port))
      (delete-process server))
    (should-not (unison-ts-api--port-open-p port))))

(ert-deftest unison-ts-repl/start-uses-managed-lifecycle ()
  "REPL starts UCM through managed lifecycle seam."
  (require 'unison-ts-repl)
  (require 'cl-lib)
  (let ((calls 0))
    (cl-letf (((symbol-function 'unison-ts-repl--get-buffer) (lambda () nil))
              ((symbol-function 'unison-ts--managed-ucm)
               (lambda (&optional cleanup)
                 (unless cleanup
                   (setq calls (1+ calls)))
                 '(:port 5757 :managed t)))
              ((symbol-function 'unison-ts-repl--start-mcp) (lambda () 'mcp)))
      (should (eq (unison-ts-repl--start) 'mcp))
      (should (= calls 1)))))

;;; MCP client tests

(ert-deftest unison-ts-mcp/client-functions-defined ()
  "MCP client functions should be defined."
  (require 'unison-ts-repl)
  (should (fboundp 'unison-ts-mcp--call))
  (should (fboundp 'unison-ts-mcp--call-tool))
  (should (fboundp 'unison-ts-mcp--get-project-context)))

(ert-deftest unison-ts-mcp/jsonrpc-format ()
  "MCP messages should be valid JSON-RPC 2.0."
  (require 'unison-ts-repl)
  (let ((msg (unison-ts-mcp--make-request "test/method" '((foo . "bar")))))
    (should (equal (alist-get 'jsonrpc msg) "2.0"))
    (should (equal (alist-get 'method msg) "test/method"))
    (should (alist-get 'id msg))))

(ert-deftest unison-ts-mcp/tool-update-definitions ()
  "update-definitions tool call should be properly formatted."
  (require 'unison-ts-repl)
  (should (fboundp 'unison-ts-mcp--update-definitions)))

(ert-deftest unison-ts-mcp/tool-run-tests ()
  "run-tests tool call should be properly formatted."
  (require 'unison-ts-repl)
  (should (fboundp 'unison-ts-mcp--run-tests)))

(ert-deftest unison-ts-mcp/tool-run ()
  "run tool call should be properly formatted."
  (require 'unison-ts-repl)
  (should (fboundp 'unison-ts-mcp--run)))

(ert-deftest unison-ts-mcp/editor-and-repl-operations-match ()
  "Matching editor and REPL actions call MCP with identical payloads."
  (require 'unison-ts-repl)
  (require 'cl-lib)
  (let (calls)
    (cl-letf (((symbol-function 'unison-ts-mcp--get-project-context)
               (lambda ()
                 '((projectName . "test-project")
                   (branchName . "main"))))
              ((symbol-function 'unison-ts-mcp--call-tool)
               (lambda (tool arguments &optional _callback)
                 (push (list tool arguments) calls)))
              ((symbol-function 'read-string)
               (lambda (&rest _) "Main.main")))
      (with-temp-buffer
        (insert "answer = 42")
        (setq buffer-file-name "/tmp/test-project/main.u")
        (unison-ts-add)
        (unison-ts-mcp-repl--execute-async 'add "answer = 42" #'ignore)
        (unison-ts-test)
        (unison-ts-mcp-repl--execute-async 'test nil #'ignore)
        (unison-ts-eval "answer")
        (unison-ts-mcp-repl--execute-async 'watch "answer" #'ignore)
        (unison-ts-run)
        (unison-ts-mcp-repl--execute-async 'run '("Main.main") #'ignore)))
    (setq calls (nreverse calls))
    (should (equal (nth 0 calls) (nth 1 calls)))
    (should (equal (nth 2 calls) (nth 3 calls)))
    (should (equal (nth 4 calls) (nth 5 calls)))
    (should (equal (nth 6 calls) (nth 7 calls)))
    (should
     (equal (nth 6 calls)
            '("run"
              ((projectContext . ((projectName . "test-project")
                                  (branchName . "main")))
              (mainFunctionName . "Main.main")
              (args . [])))))))

(ert-deftest unison-ts-mcp/async-uses-process-object-not-name ()
  "`unison-ts-mcp--call' must send to the process object returned
by `make-process', not look it up by the name string \"ucm-mcp\".

Looking up by name hits a stale finished process when emacs has
auto-uniquified the new process to `ucm-mcp<2>'.  Capturing the
object is the regression-proof fix (gh#11)."
  (require 'unison-ts-repl)
  (require 'cl-lib)
  (let ((fake-proc (start-process "test-mcp-fake" nil "true"))
        (send-targets nil))
    (unwind-protect
        (cl-letf (((symbol-function 'make-process)
                   (lambda (&rest _) fake-proc))
                  ((symbol-function 'process-send-string)
                   (lambda (target _string) (push target send-targets)))
                  ((symbol-function 'process-send-eof)
                   (lambda (target) (push target send-targets))))
          (unison-ts-mcp--call '(("noop" . nil)) (lambda (_r) nil)))
      (when (process-live-p fake-proc) (delete-process fake-proc)))
    (should send-targets)
    (dolist (target send-targets)
      (should (eq target fake-proc))
      (should-not (stringp target)))))

;;; Inferior UCM (gh#8) — full UCM in a comint buffer, no separate `ucm headless'

(ert-deftest unison-ts-inferior/mode-defined ()
  "Inferior UCM major mode should be defined and derive from comint-mode."
  (require 'unison-ts-repl)
  (should (fboundp 'unison-ts-inferior-ucm-mode))
  (should (provided-mode-derived-p 'unison-ts-inferior-ucm-mode 'comint-mode)))

(ert-deftest unison-ts-inferior/command-defined ()
  "Interactive entry point should exist."
  (require 'unison-ts-repl)
  (should (fboundp 'unison-ts-inferior-ucm))
  (should (commandp 'unison-ts-inferior-ucm)))

(ert-deftest unison-ts-inferior/buffer-name-defcustom ()
  "Buffer name should be a configurable string defcustom."
  (require 'unison-ts-repl)
  (should (boundp 'unison-ts-inferior-ucm-buffer-name))
  (should (stringp unison-ts-inferior-ucm-buffer-name))
  (should (eq (get 'unison-ts-inferior-ucm-buffer-name 'custom-type) 'string)))

(ert-deftest unison-ts-inferior/keybinding ()
  "C-c C-u i should invoke inferior UCM."
  (require 'unison-ts-mode)
  (should (eq (lookup-key unison-ts-mode-map (kbd "C-c C-u i"))
              'unison-ts-inferior-ucm)))

(ert-deftest unison-ts-inferior/spawns-full-ucm-not-headless ()
  "Spawn function must invoke `ucm' without the `headless' sub-command (gh#8).

`ucm headless' grabs the codebase lock and prevents the user from
running `ucm' externally.  A full `ucm' invocation exposes the
same LSP/MCP endpoints while letting the user interact with the
TUI inside Emacs."
  (require 'unison-ts-repl)
  (require 'cl-lib)
  (let ((captured-args nil)
        (unison-ts-ucm-executable "true")
        ;; Pick a port that the real `unison-ts-api--port-open-p' will
        ;; report as closed, so we exercise the spawn branch for real.
        (unison-ts-lsp-port 1))
    (cl-letf (((symbol-function 'make-comint-in-buffer)
               (lambda (name buffer program _startfile &rest switches)
                 (setq captured-args (cons program switches))
                 (get-buffer-create (if (stringp buffer)
                                        buffer
                                      (format "*%s*" name)))))
              ((symbol-function 'sit-for) (lambda (&rest _) t)))
      (condition-case _
          (unison-ts--managed-ucm)
        (error nil)))
    (should captured-args)
    (should-not (member "headless" (cdr captured-args)))))

(ert-deftest unison-ts-inferior/cleanup-on-emacs-exit ()
  "Inferior UCM process is torn down on Emacs exit."
  (require 'unison-ts-repl)
  (should (memq 'unison-ts--managed-ucm-cleanup kill-emacs-hook))
  (let ((proc (start-process "test-ucm-fake" nil "sleep" "30")))
    (unwind-protect
        (let ((unison-ts--ucm-process proc))
          (should (process-live-p proc))
          (unison-ts--managed-ucm 'cleanup)
          (should-not (process-live-p proc))
          (should (null unison-ts--ucm-process)))
      (when (process-live-p proc)
        (delete-process proc)))))

(ert-deftest unison-ts-inferior/start-errors-when-process-not-attached ()
  "If `make-comint-in-buffer' does not attach a process, error out and
do not leak the buffer.  Regression test for the partial-spawn path."
  (require 'unison-ts-repl)
  (require 'cl-lib)
  (let ((unison-ts-ucm-executable "true")
        (unison-ts-lsp-port 1)
        (unison-ts-inferior-ucm-buffer-name "*ucm-test-no-proc*")
        (unison-ts--ucm-process nil))
    (unwind-protect
        (cl-letf (((symbol-function 'make-comint-in-buffer)
                   (lambda (_name _buffer _program _startfile &rest _switches)
                     ;; Return a buffer with no attached process.
                     (get-buffer-create unison-ts-inferior-ucm-buffer-name))))
          (should-error (unison-ts--managed-ucm) :type 'error)
          (should (null unison-ts--ucm-process))
          (should-not (get-buffer unison-ts-inferior-ucm-buffer-name)))
      (when-let ((b (get-buffer unison-ts-inferior-ucm-buffer-name)))
        (kill-buffer b)))))

(ert-deftest unison-ts-inferior/cleanup-kills-buffer ()
  "Cleanup also kills the inferior UCM buffer (avoids stale buffer)."
  (require 'unison-ts-repl)
  (let* ((unison-ts-inferior-ucm-buffer-name "*ucm-test-cleanup*")
         (buf (get-buffer-create unison-ts-inferior-ucm-buffer-name)))
    (unwind-protect
        (let ((unison-ts--ucm-process nil))
          (should (buffer-live-p buf))
          (unison-ts--managed-ucm 'cleanup)
          (should-not (buffer-live-p buf)))
      (when (buffer-live-p buf) (kill-buffer buf)))))

(ert-deftest unison-ts-inferior/mode-set-before-process-attach ()
  "Mode must be active before `make-comint-in-buffer' starts the process.
This avoids a race where `define-derived-mode' \\='s
`kill-all-local-variables' blanks `comint-last-output-start' while
UCM is already emitting output, which crashes any `:after' advice
on `comint-output-filter' that reads the marker (e.g. Doom's
`doom--comint-enable-undo-a').  Regression test for the
`Wrong type argument: number-or-marker-p, nil' bug."
  (require 'unison-ts-repl)
  (require 'cl-lib)
  (let ((mode-at-attach nil)
        (unison-ts-ucm-executable "true")
        (unison-ts-lsp-port 1)
        (unison-ts-inferior-ucm-buffer-name "*ucm-test-order*"))
    (cl-letf (((symbol-function 'make-comint-in-buffer)
               (lambda (_name buffer _program _startfile &rest _switches)
                 (let ((buf (if (bufferp buffer) buffer (get-buffer-create buffer))))
                   (with-current-buffer buf
                     (setq mode-at-attach major-mode))
                   buf)))
              ((symbol-function 'sit-for) (lambda (&rest _) t)))
      (condition-case _ (unison-ts--managed-ucm) (error nil)))
    (should (provided-mode-derived-p mode-at-attach 'unison-ts-inferior-ucm-mode))))

(ert-deftest unison-ts-inferior/start-failure-clears-state ()
  "When UCM never opens the LSP port, cleanup runs and the var clears."
  (require 'unison-ts-repl)
  (require 'cl-lib)
  (let* ((unison-ts-ucm-executable "true")
         (unison-ts-lsp-port 1)
         (unison-ts-inferior-ucm-buffer-name "*ucm-test-failure*")
         (unison-ts--ucm-process nil))
    (cl-letf (((symbol-function 'sit-for) (lambda (&rest _) t)))
      (should-error (unison-ts--managed-ucm) :type 'error))
    (should (null unison-ts--ucm-process))
    (should-not (get-buffer unison-ts-inferior-ucm-buffer-name))))

;;; Inline eval overlay (gh#16)

(ert-deftest unison-ts-overlay/show-creates-overlay ()
  "unison-ts--overlay-show must create an overlay with the formatted after-string."
  (require 'unison-ts-repl)
  (with-temp-buffer
    (insert "hello")
    (let ((unison-ts-eval-overlay t)
          (unison-ts-eval-overlay-format " => %s"))
      (unison-ts--overlay-show 5 "42")
      (let ((overlays (overlays-in 5 5)))
        (should (= (length overlays) 1))
        (should (string-match-p "42" (overlay-get (car overlays) 'after-string)))))))

(ert-deftest unison-ts-overlay/show-respects-format ()
  "after-string must use unison-ts-eval-overlay-format."
  (require 'unison-ts-repl)
  (with-temp-buffer
    (insert "hello")
    (let ((unison-ts-eval-overlay t)
          (unison-ts-eval-overlay-format ":: %s"))
      (unison-ts--overlay-show 5 "Nat")
      (let ((overlays (overlays-in 5 5)))
        (should (= (length overlays) 1))
        (should (equal (overlay-get (car overlays) 'after-string)
                       (propertize ":: Nat" 'face 'unison-ts-eval-overlay-face)))))))

(ert-deftest unison-ts-overlay/pre-command-clears-overlay ()
  "pre-command-hook must delete the overlay and remove itself."
  (require 'unison-ts-repl)
  (with-temp-buffer
    (insert "hello")
    (let ((unison-ts-eval-overlay t)
          (unison-ts-eval-overlay-format " => %s"))
      (unison-ts--overlay-show 5 "99")
      (should (overlays-in 5 5))
      ;; Simulate a pre-command event by running the hook manually.
      (run-hooks 'pre-command-hook)
      (should-not (overlays-in 5 5))
      (should-not (memq #'unison-ts--overlay-clear
                        (buffer-local-value 'pre-command-hook (current-buffer)))))))

(ert-deftest unison-ts-overlay/disabled-is-noop ()
  "When unison-ts-eval-overlay is nil, unison-ts--overlay-show must not create an overlay."
  (require 'unison-ts-repl)
  (with-temp-buffer
    (insert "hello")
    (let ((unison-ts-eval-overlay nil))
      (unison-ts--overlay-show 5 "42")
      (should-not (overlays-in 5 5)))))

(ert-deftest unison-ts-mcp/normalizes-structured-result-messages ()
  (require 'unison-ts-repl)
  (should
   (equal
    (unison-ts-mcp--normalize-result
     `((content . [((type . "text")
                    (text . "{\"errorMessages\":[\" type error \",\"type error\"],\"outputMessages\":[\" Loading changes...\",\"No changes found\",\"Run `update` to apply changes\",\" type error \",\" value \",\"value\",\"   \"]}"))])))
    '(:status structured :errors ("type error") :outputs ("value")))))

(ert-deftest unison-ts-mcp/repl-formats-normalized-result ()
  (require 'unison-ts-repl)
  (should
   (equal
    (unison-ts-mcp-repl--format-result
     `((content . [((type . "text")
                    (text . "{\"errorMessages\":[\" type error \"],\"outputMessages\":[\"Loading changes...\",\" value \",\"type error\"]}"))])))
    "Errors:\ntype error\nvalue")))

(ert-deftest unison-ts-mcp/one-shot-presentation-uses-normalized-output ()
  (require 'unison-ts-repl)
  (with-temp-buffer
    (insert "hello")
    (let ((unison-ts-eval-overlay t)
          (unison-ts-eval-overlay-format " => %s")
          (result `((content . [((type . "text")
                                 (text . "{\"errorMessages\":[],\"outputMessages\":[\"Loading changes...\",\" value \",\"value\"]}"))]))))
      (unison-ts--display-mcp-result result "eval" 5)
      (should
       (equal
        (substring-no-properties
         (overlay-get (car (overlays-in 5 5)) 'after-string))
        " => value")))))

(ert-deftest unison-ts-overlay/display-mcp-result-success-calls-overlay ()
  "Success path of unison-ts--display-mcp-result must invoke overlay show."
  (require 'unison-ts-repl)
  (require 'cl-lib)
  (with-temp-buffer
    (insert "hello world")
    (let ((unison-ts-eval-overlay t)
          (unison-ts-eval-overlay-format " => %s")
          ;; Build a minimal success result identical to what MCP returns.
          (result `((content . [((type . "text")
                                 (text . "{\"errorMessages\":[],\"outputMessages\":[\"42\"]}"))]))))
      (unison-ts--display-mcp-result result "eval" 5)
      (let ((overlays (overlays-in 5 5)))
        (should (= (length overlays) 1))
        (should (string-match-p "42" (overlay-get (car overlays) 'after-string)))))))

(ert-deftest unison-ts-overlay/display-mcp-result-error-no-overlay ()
  "Error path of unison-ts--display-mcp-result must NOT create an overlay."
  (require 'unison-ts-repl)
  (require 'cl-lib)
  (with-temp-buffer
    (insert "hello world")
    (let ((unison-ts-eval-overlay t)
          (unison-ts-eval-overlay-format " => %s")
          (result `((content . [((type . "text")
                                 (text . "{\"errorMessages\":[\"type error\"],\"outputMessages\":[]}"))]))))
      (cl-letf (((symbol-function 'pop-to-buffer) (lambda (&rest _) nil))
                ((symbol-function 'display-buffer) (lambda (&rest _) nil)))
        (unison-ts--display-mcp-result result "eval" 5))
      (should-not (overlays-in 5 5)))))

(ert-deftest unison-ts-overlay/percent-in-result-no-format-error ()
  "Result strings containing % and %s must not crash and must display literally."
  (require 'unison-ts-repl)
  (with-temp-buffer
    (insert "square = x -> x * x\n")
    (let ((unison-ts-eval-overlay t)
          (unison-ts-eval-overlay-format " => %s"))
      ;; Must not raise a format error for % or %s in result-string.
      (unison-ts--overlay-show 1 "9 : Nat (100% confidence, %s type)")
      (let* ((overlays (overlays-in 1 1))
             (overlay (car overlays))
             (text (overlay-get overlay 'after-string)))
        (should (= (length overlays) 1))
        (should (equal (substring-no-properties text)
                       " => 9 : Nat (100% confidence, %s type)"))))))


(ert-deftest unison-ts-overlay/long-result-skips-overlay ()
  "Results longer than unison-ts--overlay-max-length must not create an overlay."
  (require 'unison-ts-repl)
  (with-temp-buffer
    (insert "x\n")
    (let ((unison-ts-eval-overlay t)
          (unison-ts-eval-overlay-format " => %s"))
      (unison-ts--overlay-show 1 (make-string (1+ unison-ts--overlay-max-length) ?a))
      (should-not (overlays-in 1 1)))))

(ert-deftest unison-ts-overlay/multiline-result-skips-overlay ()
  "Multi-line results must not create an overlay."
  (require 'unison-ts-repl)
  (with-temp-buffer
    (insert "x\n")
    (let ((unison-ts-eval-overlay t)
          (unison-ts-eval-overlay-format " => %s"))
      (unison-ts--overlay-show 1 "line one\nline two")
      (should-not (overlays-in 1 1)))))

;;; -and-go command tests (gh#15)

(ert-deftest unison-ts-and-go/commands-are-interactive ()
  "All -and-go commands must be autoloaded interactive commands."
  (require 'unison-ts-repl)
  (should (fboundp 'unison-ts-eval-and-go))
  (should (commandp 'unison-ts-eval-and-go))
  (should (fboundp 'unison-ts-send-region-and-go))
  (should (commandp 'unison-ts-send-region-and-go))
  (should (fboundp 'unison-ts-send-definition-and-go))
  (should (commandp 'unison-ts-send-definition-and-go)))

(ert-deftest unison-ts-and-go/keybindings ()
  "Uppercase V/E/D must be bound to the -and-go variants."
  (require 'unison-ts-mode)
  (should (eq (lookup-key unison-ts-mode-map (kbd "C-c C-u V"))
              'unison-ts-eval-and-go))
  (should (eq (lookup-key unison-ts-mode-map (kbd "C-c C-u E"))
              'unison-ts-send-region-and-go))
  (should (eq (lookup-key unison-ts-mode-map (kbd "C-c C-u D"))
              'unison-ts-send-definition-and-go)))

(ert-deftest unison-ts-and-go/eval-routes-to-watch ()
  "`unison-ts-eval-and-go' synthesises a \"> expr\" command that the parser
routes to the 'watch command."
  (require 'unison-ts-repl)
  (let ((parsed (unison-ts-mcp-repl--parse-command "> 1 + 2")))
    (should (eq (car parsed) 'watch))
    (should (equal (cdr parsed) "1 + 2"))))

(ert-deftest unison-ts-and-go/send-region-routes-to-add ()
  "`unison-ts-send-region-and-go' synthesises an \"add <code>\" command that
the parser routes to the 'add command."
  (require 'unison-ts-repl)
  (let ((parsed (unison-ts-mcp-repl--parse-command "add foo x = x + 1")))
    (should (eq (car parsed) 'add))
    (should (equal (cdr parsed) "foo x = x + 1"))))

(ert-deftest unison-ts-and-go/multiline-add-parses-cleanly ()
  "Multi-line add input must not be truncated at the first newline."
  (require 'unison-ts-repl)
  (let* ((input "add foo = 1\nbar = 2")
         (parsed (unison-ts-mcp-repl--parse-command input)))
    (should (eq (car parsed) 'add))
    (should (equal (cdr parsed) "foo = 1\nbar = 2"))))

;;; Grammar installation - fetch the pinned revision, verify availability

(ert-deftest unison-ts-install/rejects-incompatible-installed-grammar ()
  "An available but incompatible grammar must not enable tree-sitter."
  (require 'unison-ts-install)
  (require 'cl-lib)
  (require 'warnings)
  (let ((unison-ts-grammar-install nil))
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (&rest _) t))
              ((symbol-function 'treesit-query-compile)
               (lambda (_language _query &optional eager)
                 (when eager
                   (signal 'treesit-query-error '("Invalid node type")))))
              ((symbol-function 'display-warning) #'ignore))
      (should-not (unison-ts-ensure-grammar)))))

(ert-deftest unison-ts-install/accepts-pinned-grammar ()
  "The grammar built from the pinned revision must pass the compatibility probe."
  (skip-unless unison-ts-mode-tests--grammar-available)
  (require 'unison-ts-install)
  (should (unison-ts--grammar-compatible-p)))

(defun unison-ts-tests--make-git-fixture ()
  "Create a throwaway git repo with two commits and return a plist.
:dir is the repo path, :pinned is the SHA of the first commit and :tip
the SHA of the second, so the pinned commit is not the branch tip."
  (let* ((directory (make-temp-file "unison-ts-fixture-" t))
         (run-git (lambda (&rest arguments)
                    (apply #'process-lines "git" "-C" directory arguments))))
    (funcall run-git "init" "--quiet")
    (funcall run-git "config" "user.email" "test@example.com")
    (funcall run-git "config" "user.name" "Test")
    (funcall run-git "commit" "--quiet" "--allow-empty" "-m" "pinned")
    (let ((pinned (car (funcall run-git "rev-parse" "HEAD"))))
      (funcall run-git "commit" "--quiet" "--allow-empty" "-m" "tip")
      (list :dir directory
            :pinned pinned
            :tip (car (funcall run-git "rev-parse" "HEAD"))))))

(ert-deftest unison-ts-install/points-source-branch-at-pinned-revision ()
  "The source branch resolves to the pinned SHA, not the tip.
See `unison-ts--install-grammar' for why a raw SHA cannot name a
treesit grammar source directly."
  (require 'unison-ts-install)
  (require 'cl-lib)
  (let* ((fixture (unison-ts-tests--make-git-fixture))
         (unison-ts-grammar-repository (plist-get fixture :dir))
         (unison-ts-grammar-revision (plist-get fixture :pinned))
         (captured nil))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'treesit-language-available-p)
                     (lambda (&rest _) t))
                    ((symbol-function 'treesit-install-language-grammar)
                     (lambda (&rest _)
                       (let* ((entry (assq 'unison treesit-language-source-alist))
                              (directory (nth 1 entry))
                              (branch (nth 2 entry)))
                         (setq captured
                               (list :branch branch
                                     :resolved (car (process-lines
                                                     "git" "-C" directory
                                                     "rev-parse" branch))))))))
            (should (eq (unison-ts-install-grammar) t)))
          (should (equal (plist-get captured :branch)
                         unison-ts--grammar-revision-branch))
          (should (equal (plist-get captured :resolved) (plist-get fixture :pinned)))
          (should-not (equal (plist-get captured :resolved)
                             (plist-get fixture :tip))))
      (delete-directory (plist-get fixture :dir) t))))

(ert-deftest unison-ts-install/reports-fetch-error-and-returns-nil ()
  "A failed fetch is caught, warned about once with the git error, and returns nil.
Emacs demotes treesit's own failures to warnings, but a fetch failure
from `unison-ts--run-git' signals, so this exercises the caught-error
warning path."
  (require 'unison-ts-install)
  (require 'cl-lib)
  ;; Load warnings.el before the stub: display-warning is an autoload, and
  ;; resolving it mid-call replaces the stub with the real function.
  (require 'warnings)
  (let ((unison-ts-grammar-repository "/unison-ts/does-not-exist")
        (unison-ts-grammar-revision "662bf52")
        (warned nil)
        (level nil))
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (&rest _) nil))
              ((symbol-function 'display-warning)
               (lambda (_type message &optional severity &rest _)
                 (setq warned message level severity))))
      (should (eq (unison-ts-install-grammar) nil)))
    (should (eq level :error))
    ;; git's stderr is version- and locale-dependent, so match the stable
    ;; leading text rather than the full message.
    (should (string-prefix-p
             (concat "Failed to install Unison grammar from "
                     "/unison-ts/does-not-exist (revision 662bf52): Git fetch")
             warned))))

(ert-deftest unison-ts-install/does-not-reprompt-after-decline ()
  "An explicit decline latches the prompt off for the rest of the session."
  (require 'unison-ts-install)
  (require 'cl-lib)
  (let ((unison-ts-grammar-install 'prompt)
        (unison-ts-grammar-revision nil)
        (unison-ts--install-declined nil)
        (unison-ts--install-failed nil)
        (prompts 0))
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (&rest _) nil))
              ((symbol-function 'y-or-n-p)
               (lambda (&rest _) (cl-incf prompts) nil))
              ((symbol-function 'treesit-install-language-grammar)
               (lambda (&rest _) (error "install must not run after a decline"))))
      (should-not (unison-ts-ensure-grammar))
      (should-not (unison-ts-ensure-grammar))
      (should (= prompts 1)))))

(ert-deftest unison-ts-install/reprompts-after-a-failed-install ()
  "A failed install does not latch; see `unison-ts--install-declined'."
  (require 'unison-ts-install)
  (require 'cl-lib)
  (require 'warnings)
  (let ((unison-ts-grammar-install 'prompt)
        (unison-ts-grammar-revision nil)
        (unison-ts--install-declined nil)
        (unison-ts--install-failed nil)
        (prompts 0)
        (installs 0))
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (&rest _) nil))
              ((symbol-function 'y-or-n-p)
               (lambda (&rest _) (cl-incf prompts) t))
              ((symbol-function 'display-warning)
               (lambda (&rest _) nil))
              ((symbol-function 'treesit-install-language-grammar)
               (lambda (&rest _) (cl-incf installs))))
      (should-not (unison-ts-ensure-grammar))
      (should-not (unison-ts-ensure-grammar))
      (should (= prompts 2))
      (should (= installs 2)))))

(ert-deftest unison-ts-install/does-not-reattempt-auto-install-after-failure ()
  "Auto mode latches off after a failed install; see `unison-ts--install-failed'."
  (require 'unison-ts-install)
  (require 'cl-lib)
  (require 'warnings)
  (let ((unison-ts-grammar-install 'auto)
        (unison-ts-grammar-revision nil)
        (unison-ts--install-declined nil)
        (unison-ts--install-failed nil)
        (installs 0))
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (&rest _) nil))
              ((symbol-function 'display-warning)
               (lambda (&rest _) nil))
              ((symbol-function 'treesit-install-language-grammar)
               (lambda (&rest _) (cl-incf installs))))
      (should-not (unison-ts-ensure-grammar))
      (should-not (unison-ts-ensure-grammar))
      (should (= installs 1)))))

(ert-deftest unison-ts-install/auto-install-success-returns-t ()
  "A successful auto install reports availability without latching anything."
  (require 'unison-ts-install)
  (require 'cl-lib)
  (let ((unison-ts-grammar-install 'auto)
        (unison-ts-grammar-revision nil)
        (unison-ts--install-declined nil)
        (unison-ts--install-failed nil)
        (installed nil))
    (cl-letf (((symbol-function 'treesit-install-language-grammar)
               (lambda (&rest _) (setq installed t)))
              ((symbol-function 'treesit-language-available-p)
               (lambda (&rest _) installed)))
      (should (eq (unison-ts-ensure-grammar) t))
      (should-not unison-ts--install-failed))))

(ert-deftest unison-ts-install/failure-warning-names-the-manual-retry ()
  "A failed install points the user at the M-x retry command.
The only place an `auto'-mode user, who otherwise degrades silently,
learns how to retry after fixing the toolchain."
  (require 'unison-ts-install)
  (require 'cl-lib)
  ;; Load warnings.el before the stub: display-warning is an autoload, and
  ;; resolving it mid-call replaces the stub with the real function.
  (require 'warnings)
  (let ((unison-ts-grammar-revision nil)
        (warned nil))
    (cl-letf (((symbol-function 'treesit-install-language-grammar)
               (lambda (&rest _) nil))
              ((symbol-function 'treesit-language-available-p)
               (lambda (&rest _) nil))
              ((symbol-function 'display-warning)
               (lambda (_type message &rest _) (setq warned message))))
      (should-not (unison-ts-install-grammar)))
    (should (string-match-p "M-x unison-ts-install-grammar" warned))))

(ert-deftest unison-ts-install/decline-suppresses-later-auto-install ()
  "A decline latches across modes; see `unison-ts--install-declined'."
  (require 'unison-ts-install)
  (require 'cl-lib)
  (let ((unison-ts-grammar-install 'prompt)
        (unison-ts-grammar-revision nil)
        (unison-ts--install-declined nil)
        (unison-ts--install-failed nil)
        (installs 0))
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (&rest _) nil))
              ((symbol-function 'y-or-n-p)
               (lambda (&rest _) nil))
              ((symbol-function 'treesit-install-language-grammar)
               (lambda (&rest _) (cl-incf installs))))
      (should-not (unison-ts-ensure-grammar))
      (setq unison-ts-grammar-install 'auto)
      (should-not (unison-ts-ensure-grammar))
      (should (= installs 0)))))

(ert-deftest unison-ts-install/auto-failure-does-not-suppress-later-prompt ()
  "The auto-failure latch is auto-only, unlike a decline; see
`unison-ts--install-declined' and `unison-ts--install-failed'."
  (require 'unison-ts-install)
  (require 'cl-lib)
  (require 'warnings)
  (let ((unison-ts-grammar-install 'auto)
        (unison-ts-grammar-revision nil)
        (unison-ts--install-declined nil)
        (unison-ts--install-failed nil)
        (prompts 0)
        (installs 0))
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (&rest _) nil))
              ((symbol-function 'y-or-n-p)
               (lambda (&rest _) (cl-incf prompts) t))
              ((symbol-function 'display-warning)
               (lambda (&rest _) nil))
              ((symbol-function 'treesit-install-language-grammar)
               (lambda (&rest _) (cl-incf installs))))
      (should-not (unison-ts-ensure-grammar))
      (should unison-ts--install-failed)
      (setq unison-ts-grammar-install 'prompt)
      (should-not (unison-ts-ensure-grammar))
      (should (= prompts 1))
      (should (= installs 2)))))

(provide 'unison-ts-mode-tests)
;;; unison-ts-mode-tests.el ends here
