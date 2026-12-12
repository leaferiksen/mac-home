---
name: emacs-config
description: Configure or debug this user's Emacs when editing init.el, user-lisp/ or elpa packages, or keybindings. Use whenever the task touches ~/.config/emacs, package.el/package-vc, keymap-set/defvar-keymap, user-lisp/, or a package under elpa/.
---

# Emacs config

## Where things actually live
- **Emacs binary**: installed via the homebrew formula `emacs-plus-app`
  (d12frosted/homebrew-emacs-plus tap). The app bundle lives at
  `/Users/leaf/Applications/Emacs.app`; on PATH it's just `emacs` (via
  `/opt/homebrew/bin/emacs` → the bundle's `Contents/MacOS/bin/emacs`).
  **Script with `emacs`, not the full path.**
- **Config root:** `~/.config/emacs/` (XDG user-emacs-directory): one
  `init.el` (~790 lines), no early-init.el, plus `user-lisp/` and `elpa/`.
- **`use-package` is NOT used.** It still ships in the bundle but init.el
  has zero references to it — never introduce it. The idioms are plain
  functions; see "init.el layout".
- **Packages: native `package.el`.** MELPA appended; the installed set is
  `package-selected-packages` inside `custom-set-variables`, git-sourced
  packages are `package-vc-selected-packages`; installs land under
  `elpa/<name>-<version>/`.
- **`user-lisp/` is Emacs 31's auto-scraped package dir** (bundle
  `startup.el`: `user-lisp-directory`, `prepare-user-lisp`,
  `user-lisp-auto-scrape`). At startup Emacs prepends it to `load-path`,
  byte-compiles it, and scrapes autoloads into
  `.user-lisp-autoloads.el` (generated — never edit). Leaf's own packages
  live here: applemusic.el, macos-text-qol.el, markdown-ts-dnd.el,
  markdown-ts-csv-align.el. A new `;;;###autoload` cookie here is picked
  up at next startup with no init.el wiring; `M-x prepare-user-lisp` with
  a prefix arg forces a rebuild.
- **A live daemon usually runs** (emacs-ghostty-web's bin/shell cold-boots
  it). `emacsclient -q -e t` is the quiet ping, and `emacsclient -q -e
  '<expr>'` runs against the real config, load-path and all. init.el
  changes only take effect on daemon restart — never restart the user's
  daemon uninvited.
- **Version:** before making any change, confirm the current version with
  `emacs --batch --eval '(princ emacs-version)'` — the user tracks Emacs
  closely, so behavior may differ from what this skill was written
  against (31.1 when last checked).

## init.el layout
File order: package.el bootstrap → environment → GUI/daemon-guarded frame
setup → tty frame finishing → shared hooks and `defvar-keymap` repeat maps
→ per-package sections (`;; section` banners, lowercase, prose comments
that explain *why*) → `custom-set-variables` / `custom-set-faces` →
themes (modus-*-tinted via auto-dark) → `(provide 'init)`.

Idioms that replace what use-package would do:
- **Defer with `with-eval-after-load`** for a package's keys, hooks and
  faces. `require` only when deferring is impossible, with a comment
  saying why (see `exec-path-from-shell (no deferring hook/bind/mode, so
  load it now)`). Bare `autoload` forms exist for not-yet-installed modes
  (markdown-ts-mode).
- **Hooks:** direct `add-hook`; several modes or functions sharing one
  line use `(dolist (fn '(…)) (add-hook …))`.
- **Keys:** `keymap-global-set` / `keymap-set` (not `global-set-key`);
  command replacements via `<remap>` bindings; prefix keymaps as
  `defvar-keymap` variables bound with `(keymap-set global-map "C-c x"
  map)`; repeat maps are `defvar-keymap … :repeat t` (repeat-mode on).
- **Settings:** `setq` inline for section-local values; user-facing
  knobs go in `custom-set-variables`. The Custom blocks are
  machine-formatted — never hand-reindent them, and note elfmt
  deliberately skips them (see the apheleia section of init.el).
- **Functions:** personal commands are `my/`-prefixed; patches to a
  package's internals are defined in the package's own namespace inside
  its `with-eval-after-load`; upstream bugs get `advice-add` with a
  comment citing the bug.
- **Frame/daemon safety:** a daemon runs init before any frame exists —
  frame-touching setup is guarded with `(when (or (daemonp)
  (display-graphic-p)) …)` and deferred via `after-make-frame-functions`;
  `server-start` runs on `emacs-startup-hook`; macOS-only code lives in
  `(when (eq window-system 'ns) …)`.

## Formatting and indentation
- Whitespace in init.el is mixed: newer blocks indent with 2 spaces,
  older pockets use tabs at indent levels (AGENTS.md's "tabs for levels,
  spaces for alignment" matches the older style). Before editing, check
  the raw bytes of the neighborhood (`cat -e`) and match those — never
  count spaces in a rendered display.
- Saved Elisp is auto-formatted on save by apheleia + the in-process
  `elfmt` (`apheleia-elfmt` in init.el). Write code that already passes
  the formatter; never reformat `custom-set-*`.

## Fast test loop
`emacs --batch` does **not** load init.el (verified: `user-init-file` is
nil, so neither elpa/ nor user-lisp/ end up on `load-path`) — pass `-L`
for everything the expression needs:
```bash
emacs --batch -L ~/.config/emacs/user-lisp \
  -L ~/.config/emacs/elpa/<pkg-dir> \
  --eval '(<expr>)'
```
- Parse-check a whole file (signals on syntax error):
  ```elisp
  (with-temp-buffer
    (insert-file-contents "~/.config/emacs/init.el")
    (goto-char (point-min))
    (while (not (eobp)) (read (current-buffer)))
    t)
  ```
- Verify a binding or autoload landed — prefer the **live daemon**, which
  has the real load-path, autoloads and packages:
  `emacsclient -q -e '(lookup-key global-map (kbd "C-c m"))'`
- In batch against an elpa package: `(require '<pkg> nil t)` after adding
  its `-L`, then `(lookup-key <mode-map> (kbd "…"))`.

## Referencing bundle code
Emacs bundles change between patch releases, so never hardcode line
numbers in this skill or in code references. Cite by **function name** and
locate the file at runtime:
```bash
emacs --batch --eval '(princ (locate-library "startup"))'
# then grep for the defun in the printed file
```
Bundled lisp lives under
`/Users/leaf/Applications/Emacs.app/Contents/Resources/lisp/**` — Glob or
Grep over the workspace will not find it, use absolute paths. Prefer
`locate-library` over assuming any path; it stays correct after upgrades.

## Conventions
- **The user manages package installation themselves.** When a task
  touches packages, help with *customizing and debugging* installed ones
  — never suggest installing new packages, switching managers, or
  restructuring how packages are sourced.

## Known landmines (documented in init.el comments; re-read them before "fixing")
- `require`ing `eglot` during init can SIGBUS Emacs 31 on macOS
  (`char-displayable-p` before fonts are ready) — hook `eglot-ensure`
  only, never load eglot eagerly.
- Emacs 31.1 `markdown-ts--fontify-bare-uri` miscompares position 0 and
  turns bare URLs into `mailto:` — init.el advises around it; an upstream
  fix means the advice goes away.
- auto-dark under a daemon: AppKit's appearance hook never fires there,
  so init.el switches to polling; status reads fall back to `defaults`
  when `ns-system-appearance` is unset.
