# unison-ts-mode

Write and test [Unison](https://www.unison-lang.org/) without leaving Emacs. Evaluate expressions inline, typecheck the current file, and run your project's tests with the Unison Codebase Manager (UCM).

The mode uses tree-sitter for syntax highlighting and automatic indentation. Jump to functions, types, and abilities with `M-x imenu`, even without UCM.

<img width="431" alt="Syntax highlighting example 1" src="https://github.com/fmguerreiro/unison-ts-mode/assets/14042481/1ca84b2f-0cda-41d0-9885-6c3758fdd46c">
<img width="470" alt="Syntax highlighting example 2" src="https://github.com/fmguerreiro/unison-ts-mode/assets/14042481/ee2a6bfd-eafc-4e7f-9ee8-c29797f3876b">

## Installation

Use Emacs 29.1 or later with tree-sitter support. Emacs needs Git and a C compiler to build the [Unison grammar](https://github.com/kylegoetz/tree-sitter-unison) by @kylegoetz.

With `use-package` and `straight.el`, add this to your init file:

```elisp
(use-package unison-ts-mode
  :straight (:host github :repo "fmguerreiro/unison-ts-mode")
  :mode ("\\.u\\'" "\\.unison\\'"))
```

<details>
<summary>Other options: straight.el alone or Doom Emacs</summary>

With `straight.el` alone:

```elisp
(straight-use-package
  '(unison-ts-mode :type git :host github :repo "fmguerreiro/unison-ts-mode"))
```

For Doom Emacs, add this to `packages.el` and run `doom sync`:

```elisp
(package! unison-ts-mode :recipe (:host github :repo "fmguerreiro/unison-ts-mode"))
```

</details>

Restart Emacs, open a `.u` or `.unison` file, and accept the prompt to install the grammar. You should see syntax highlighting right away.

## Run code and tests

[Install UCM](https://www.unison-lang.org/docs/install-instructions/) and make sure Emacs can find `ucm` on your `PATH`. Emacs starts UCM when you need it.

In a Unison buffer, press `C-c C-u v` and enter `1 + 2`. Short results appear inline.

| After `C-c C-u` | Action |
| --- | --- |
| `v` | Evaluate an expression |
| `w` | Typecheck the current file |
| `t` | Run the project's tests |
| `x` | Run an IO action |
| `d` / `e` | Send the definition at point or the selected region to UCM |
| `a` / `u` | Add or update definitions from the current file |
| `l` | Load the current file into the codebase |
| `r` / `i` | Open the REPL or the full UCM terminal interface |

Use `V`, `D`, or `E` instead of `v`, `d`, or `e` to switch to the REPL after sending code.

## Language server

To connect to UCM's language server when you open a Unison file, add one of these snippets to your init file.

**Eglot** (built into Emacs):

```elisp
(with-eval-after-load 'unison-ts-mode
  (with-eval-after-load 'eglot
    (unison-ts-mode-setup-eglot)))
(add-hook 'unison-ts-mode-hook 'eglot-ensure)
```

<details>
<summary>lsp-mode</summary>

```elisp
(with-eval-after-load 'unison-ts-mode
  (with-eval-after-load 'lsp-mode
    (unison-ts-mode-setup-lsp)))
(add-hook 'unison-ts-mode-hook 'lsp-deferred)
```

</details>

On Windows, set `UNISON_LSP_ENABLED=true` before starting UCM. If you run UCM yourself, start it before connecting. Emacs checks port `5757` by default. Set `UNISON_LSP_PORT` to use a different port.

## Grammar upgrades

Emacs won't replace an incompatible grammar, even if `unison-ts-grammar-install` is set to `'auto`. Run `M-x unison-ts-install-grammar` and reopen the file. If the warning persists, restart Emacs and check `treesit-extra-load-path` for an older grammar.

[GPL-3.0](LICENSE)
