;;; init.el --- Emacs 31 Initialization -*- lexical-binding: t; no-byte-compile: t; fill-column: 100;-*-

;; Author: Leaf Eriksen <leaferiksen@gmail.com>

;;; Commentary:

;;; Code:

(global-set-key (kbd "C-c m") #'applemusic-menu)

;; package.el
(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)

;; environment
(setenv "GIT_EDITOR" "emacsclient")

;; gui emacs
;; Padding, resizing and menu-bar trimming only concern Emacs once it
;; actually draws a frame; terminal frames have no pixel borders to pad, no
;; pixel metrics to resize by, and no menu bar to trim.  A daemon
;; (`--bg-daemon') runs its init file before any frame exists, so defer the
;; per-frame pieces to the first GUI frame.  `daemonp' is consulted first so
;; the selected-frame based checks below never run without one.
(when (or (daemonp) (display-graphic-p))
  (defun almost-maximize-frame ()
    "Borderless maximise with margins for tiling."
    (interactive)
    (set-frame-width (selected-frame) (- (display-pixel-width) 100) nil t))
  (defun my/finish-gui-frame (frame)
    "Tile the first GUI FRAME.
Runs from `after-make-frame-functions' when Emacs started as a daemon;
removes itself once it has seen a GUI frame, so later frames (and TTY
clients) keep their own geometry."
    (when (display-graphic-p frame)
      (remove-hook 'after-make-frame-functions #'my/finish-gui-frame)
      (with-selected-frame frame
        (almost-maximize-frame))))
  (add-to-list 'default-frame-alist '(internal-border-width . 20))
  (add-to-list 'default-frame-alist '(right-divider-width . 1))
  (add-to-list 'default-frame-alist '(bottom-divider-width . 1))
  ;; Hide menu-bar entries that are not from the global keymap
  (let ((map (make-sparse-keymap)))
    (add-to-list 'emulation-mode-map-alists `((t . ,map)))
    (add-hook 'menu-bar-update-hook
              (lambda ()
                (setcdr map nil)
                (dolist (m (remq map (current-active-maps)))
                  (let ((menu (lookup-key m [menu-bar])))
                    (when (keymapp menu)
                      (map-keymap
                       (lambda (key _)
                         (unless (memq key '(file edit options buffer tools help-menu))
                           (define-key map (vector 'menu-bar key) 'undefined)))
                       menu)))))))
  (if (daemonp)
      (add-hook 'after-make-frame-functions #'my/finish-gui-frame)
    (add-hook 'after-init-hook #'almost-maximize-frame)))

;; tty frames
;; The "File Edit ..." hints line wastes a row in a terminal frame.  The
;; menu bars stay as configured everywhere else: the system one under
;; ns and the trimmed GUI one.
(defun my/finish-tty-frame (frame)
  "Hide the menu-bar hints line on terminal FRAME."
  (unless (display-graphic-p frame)
    (set-frame-parameter frame 'menu-bar-lines 0)))
(dolist (frame (frame-list))
  (my/finish-tty-frame frame))
(add-hook 'after-make-frame-functions #'my/finish-tty-frame)

;; web terminal frames
;; emacs-ghostty-web (~/Git/emacs-ghostty-web) draws Emacs in a browser
;; tab and ships the OSC 52 glue its client talks to: tagged tab frames
;; get the terminal parameter xterm.el would have set, so kills leave as
;; OSC 52 and the tab lifts them onto the macOS clipboard.  NOERROR so a
;; missing checkout just skips it — tabs still open, kills stay in the
;; kill ring.
(load "~/Git/emacs-ghostty-web/emacs-ghostty-web.el" t)

;; emacs
(defun my/fill-or-unfill (&optional arg)
  "Fill the current region or paragraph. With ARG, unfill it."
  (interactive "P")
  (let ((fill-column (if arg (point-max) fill-column)))
    (if (use-region-p)
        (fill-region (region-beginning) (region-end))
      (fill-paragraph))))
(global-set-key [remap fill-paragraph] #'my/fill-or-unfill)
(add-hook 'emacs-startup-hook #'server-start)
(windmove-default-keybindings 'super)
(add-hook 'text-mode-hook #'visual-line-mode)
(add-hook 'prog-mode-hook #'visual-line-mode)
(setcdr visual-line-mode-map nil)
(add-hook 'after-init-hook #'nerd-icons-completion-mode)

(defvar-keymap my-icomplete-repeat-map
  :repeat t
  "p" #'icomplete-backward-completions
  "n" #'icomplete-forward-completions)

(defvar-keymap my-text-navigation-repeat-map
  :repeat t
  "p" #'previous-line
  "n" #'next-line
  "f" #'forward-char
  "b" #'backward-char
  "a" #'move-beginning-of-line
  "e" #'move-end-of-line
  "v" #'scroll-up-command
  "l" #'recenter-top-bottom)

(defvar-keymap my-grammar-navigation-repeat-map
  :repeat t
  "p" #'backward-paragraph
  "n" #'forward-paragraph
  "f" #'forward-word
  "b" #'backward-word
  "a" #'backward-sentence
  "e" #'forward-sentence
  "c" #'capitalize-word
  "u" #'upcase-word
  "l" #'downcase-word
  "v" #'scroll-down-command
  "<" #'beginning-of-buffer
  ">" #'end-of-buffer)

(defvar-keymap my-lisp-navigation-repeat-map
  :repeat t
  "f" #'forward-sexp
  "b" #'backward-sexp
  "n" #'forward-list
  "p" #'backward-list
  "d" #'down-list
  "u" #'backward-up-list
  "a" #'beginning-of-defun
  "e" #'end-of-defun
  "k" #'kill-sexp
  "t" #'transpose-sexps
  "SPC" #'mark-sexp)

(defvar-keymap my-window-layout-edit-repeat-map
  :repeat t
  "o" #'other-window
  "0" #'delete-window
  "1" #'delete-other-windows
  "2" #'split-window-below
  "3" #'split-window-right
  "}" #'enlarge-window-horizontally
  "{" #'shrink-window-horizontally)

;; auto-insert
(define-auto-insert "\\.html\\'" "insert.html")
(define-auto-insert "\\.js\\'" "insert.js")
(define-auto-insert "\\.ino\\'" "insert.ino")
(defun auto-insert-markdown-header ()
  "Insert a level-one heading matching the file name into new Markdown files."
  (when-let ((path (buffer-file-name)))
    (insert "# " (file-name-base path) "\n\n")))
(define-auto-insert '("\\.md\\'" . "Markdown Header") #'auto-insert-markdown-header)
(keymap-global-set "C-;" #'comment-box)
(keymap-global-set "M-p" #'backward-paragraph)
(keymap-global-set "M-n" #'forward-paragraph)

;; completion-preview-mode (built-in; keymap only exists once loaded)
(with-eval-after-load 'completion-preview
  (keymap-set completion-preview-active-mode-map "s-[" #'completion-preview-next-candidate)
  (keymap-set completion-preview-active-mode-map "s-]" #'completion-preview-prev-candidate))

;; editorconfig
(with-eval-after-load 'editorconfig (add-to-list 'editorconfig-indentation-alist '(js-json-mode js-indent-level)))

;; image-mode
(add-to-list 'imagemagick-enabled-types 'JXL)

;; ns (macOS)
;; Purely graphical settings only: rounded frames and fontsets.  Everything
;; else macOS-specific lives in the `system-type' block below, so daemon and
;; TTY sessions load it too.
(when (eq window-system 'ns)
  (add-to-list 'default-frame-alist '(undecorated-round . t))

  ;; fonts
  ;; Nerd Font Core Icons: Unicode Plane 0 (BMP)
  (set-fontset-font t '(#xE000 . #xF8FF) "Symbols Nerd Font")
  ;; Nerd Fonts Material Design Icons: Unicode Plane 15 (PUA-A)
  (set-fontset-font t '(#xF0001 . #xF1AF0) "Symbols Nerd Font")
  ;; SF Symbols: Unicode Plane 16 (PUA-B)
  (set-fontset-font t '(#x100000 . #x10FFFD) "SF Pro Display"))

;; macOS
;; Everything macOS that also works without a graphical frame.  Guard on
;; `system-type', not `window-system': a daemon or TTY session has none,
;; and that's where most of this is still wanted.
(when (eq system-type 'darwin)
  (defun dired-install-dmg ()
    "Mount a .dmg file at point, copy its .app to ~/Applications/, then eject and optionally delete .dmg."
    (interactive)
    (if-let* ((dmg (dired-get-filename))
	      (mount-output
	       (shell-command-to-string (format "yes | hdiutil attach -nobrowse %s" (shell-quote-argument dmg))))
	      ((string-match "/Volumes/[^\t\n]+" mount-output))
	      (volume (string-trim-right (match-string 0 mount-output)))
	      (app (car (file-expand-wildcards (concat volume "/*.app")))))
	(progn
	  (make-directory "~/Applications/" t)
	  (shell-command (format "cp -R %s ~/Applications/" (shell-quote-argument app)))
	  (shell-command (format "hdiutil detach %s" (shell-quote-argument volume)))
	  (when (y-or-n-p (format "Installed %s to ~/Applications/ — trash the DMG?" (file-name-nondirectory app)))
	    (shell-command (format "trash %s" (shell-quote-argument dmg)))
	    (revert-buffer)))
      (message "Installation failed: could not mount DMG or find .app bundle")))

  ;; xcode
  ;; https://danielde.dev/blog/emacs-for-swift-development
  ;; AppleScript needs an initialized NS display, so these error in a
  ;; daemon or tty-only session until the process has a graphical frame.
  (defun xcode--do (&rest verbs)
    (dolist (v verbs)
      (ns-do-applescript
       (format "tell application \"Xcode\" to if (count of workspace documents) > 0 then %s (active workspace document)" v))))
  (defun xcode-build () "Build the active workspace." (interactive) (xcode--do "build"))
  (defun xcode-run () "Stop and run the active workspace." (interactive) (xcode--do "stop" "run"))
  (defun xcode-test () "Stop and test the active workspace." (interactive) (xcode--do "stop" "test"))

  (keymap-global-set "s-z" #'undo-only)
  (keymap-global-set "s-Z" #'undo-redo)
  (keymap-global-set "C-M-y" #'yank-pop)
  ;; enable standard macOS emoji binding
  (keymap-global-set "H-e" #'ns-do-show-character-palette)
  (keymap-global-set "H-f" #'toggle-frame-fullscreen)

  ;; osx-dictionary
  (keymap-global-set "C-c d" #'osx-dictionary-search-word-at-point)
  (dolist (fn '(visual-fill-column-mode visual-wrap-prefix-mode variable-pitch-mode)) (add-hook 'osx-dictionary-mode-hook fn))

  ;; swift-mode
  ;; Swift ts-modes are reliant on unfinished tree sitters
  (add-to-list 'auto-mode-alist '("\\.swift\\'" . swift-mode))
  (add-hook 'swift-mode-hook #'eglot-ensure)
  (defvar-keymap xcode-prefix-map
    "b" #'xcode-build "r" #'xcode-run "t" #'xcode-test)
  (keymap-set global-map "C-c x" xcode-prefix-map)
  (with-eval-after-load 'eglot (add-to-list 'eglot-server-programs '(swift-mode . ("xcrun" "sourcekit-lsp"))))

  ;; exec-path-from-shell (no deferring hook/bind/mode, so load it now)
  (require 'exec-path-from-shell)
  (exec-path-from-shell-initialize)

  ;; themes
  ;; Follow macOS light/dark without polling or AppleScript: a
  ;; `dark-notify' child prints the current value at start and one line
  ;; per change after that, so the watcher alone applies the startup
  ;; theme and keeps following; the first frame may boot briefly
  ;; un-themed.  The watcher fires after init, so the modus-themes
  ;; settings in Custom below apply to its first theme load.
  (defun my/apply-theme (appearance)
    "Load the modus theme matching APPEARANCE, 'light or 'dark."
    (mapc #'disable-theme custom-enabled-themes)
    (load-theme (if (eq appearance 'dark)
                    'modus-vivendi-tinted
                  'modus-operandi-tinted)
                t))

  (defvar my/appearance-change-hook nil
    "Hook run with 'light or 'dark when macOS appearance changes.")

  (add-hook 'my/appearance-change-hook #'my/apply-theme)

  (defvar my/dark-notify-process nil)

  (defun my/start-appearance-watcher ()
    "Listen for macOS appearance events without polling."
    (when (and (executable-find "dark-notify")
               (not (process-live-p my/dark-notify-process)))
      (setq my/dark-notify-process
            (make-process
             :name "dark-notify"
             :command '("dark-notify")
             :noquery t
             :filter
             (lambda (_proc output)
               (dolist (mode (split-string output))
                 (pcase mode
                   ("dark" (run-hook-with-args 'my/appearance-change-hook 'dark))
                   ("light" (run-hook-with-args 'my/appearance-change-hook 'light)))))))))

  (add-hook 'emacs-startup-hook #'my/start-appearance-watcher))

;; project
(defun project-npm-run ()
  "Run an npm script from this project's package.json."
  (interactive)
  (let* ((default-directory (project-root (project-current t)))
	 (scripts
	  (with-temp-buffer
	    (unless (file-exists-p "package.json") (user-error "No package.json in %s" default-directory))
	    (insert-file-contents "package.json")
	    (mapcar #'car (alist-get 'scripts (json-parse-buffer :object-type 'alist)))))
	 (script (completing-read "npm run: " scripts nil t)))
    (compile (format "npm run %s" script))))
(keymap-set project-prefix-map "s" #'ghostel-project)
(keymap-set project-prefix-map "n" #'project-npm-run)

;; yt-dlp
(defun yt-dlp-download ()
  "Download the URL in the clipboard with yt-dlp, then jump to it in Dired."
  (interactive)
  (let* ((url (or (current-kill 0) (user-error "Nothing in clipboard")))
	 (video (y-or-n-p "Video? "))
	 (flags
          (concat
           (if video (and (y-or-n-p "Subs? ") "--write-subs") "-x")
           (and video (y-or-n-p "Backwards-compatible (h264)? ") " -S vcodec:h264")))
	 (command (format "yt-dlp --quiet %s %s --print after_move:filepath" flags (shell-quote-argument url))))
    (make-process
     :name "yt-dlp-download"
     :buffer (generate-new-buffer " *yt-dlp-output*")
     :command (list shell-file-name shell-command-switch command)
     :sentinel (lambda
		 (proc _event)
		 (when-let* (((eq (process-status proc) 'exit))
			     (buf (process-buffer proc)))
		   (if (/= (process-exit-status proc) 0)
		       (progn (message "yt-dlp failed") (display-buffer buf))
		     (if-let* ((filepath (string-trim (with-current-buffer buf (buffer-string))))
			       ((file-exists-p filepath)))
			 (progn (kill-buffer buf) (dired-jump nil filepath))
		       (message "yt-dlp: unexpected output: %s" filepath))))))
    (message "yt-dlp: downloading…")))
(keymap-global-set "C-c y" #'yt-dlp-download)

;; agent-shell
(dolist (fn '(variable-pitch-mode rainbow-mode)) (add-hook 'agent-shell-mode-hook fn))
(keymap-global-set "C-c c" #'agent-shell-new-temp-shell)
(keymap-set project-prefix-map "a" #'agent-shell)

;; apheleia / elfmt
(with-eval-after-load 'apheleia-mode
  (defconst apheleia-elfmt-skip-forms-re
    (rx bol "(custom-set-" (or "variables" "faces") symbol-end)
    "Top-level forms elfmt should leave untouched.
Custom owns the formatting of these and will rewrite them anyway.")
  (cl-defun apheleia-elfmt (&key buffer scratch callback &allow-other-keys)
    "Format SCRATCH with `elfmt', then invoke CALLBACK.
Indentation settings are copied from BUFFER so the result matches
what you'd get by typing TAB there. Skips `custom-set-variables'
and `custom-set-faces' forms, which Custom formats itself."
    (let ((fc (buffer-local-value 'fill-column buffer))
	  (tabs (buffer-local-value 'indent-tabs-mode buffer))
	  (indent-fn (buffer-local-value 'lisp-indent-function buffer))
	  (original (with-current-buffer scratch (buffer-string))))
      (with-current-buffer scratch
	(delay-mode-hooks (emacs-lisp-mode))
	(setq-local fill-column fc indent-tabs-mode tabs lisp-indent-function indent-fn)
	(condition-case err
            (let ((gc-cons-threshold most-positive-fixnum)
		  (inhibit-message t)
		  (message-log-max nil))
              (goto-char (point-max))
              (while (not (bobp))
		(backward-sexp)
		(unless (looking-at-p apheleia-elfmt-skip-forms-re) (elfmt--sexp))))
          (error
           (erase-buffer)
           (insert original)
           (message "elfmt: %s" (error-message-string err))))))
    (funcall callback))
  (setf
   (alist-get 'elfmt apheleia-formatters)
   #'apheleia-elfmt
   (alist-get 'emacs-lisp-mode apheleia-mode-alist)
   'elfmt))

;; arduino
(defun arduino-cli-serial-monitor ()
  "Open a serial monitor for the default board inside an `ansi-term` buffer."
  (interactive)
  (let ((buf (format "*arduino-monitor:%s*" arduino-cli-default-port)))
    (if (get-buffer buf)
        (switch-to-buffer buf)
      (let ((term-buf (make-term buf "arduino-cli" nil "monitor"
                                 "-p" arduino-cli-default-port
                                 "-b" arduino-cli-default-fqbn)))
        (with-current-buffer term-buf
          (term-mode)
          (term-char-mode))
        (switch-to-buffer term-buf)))))

(defun arduino-cli-add-serial-monitor-menu ()
  "Add Serial Monitor command directly into the Arduino-CLI menu bar item."
  (easy-menu-add-item arduino-cli-mode-map
                      '("menu-bar" "Arduino-CLI")
                      ["Serial Monitor" arduino-cli-serial-monitor]))

(add-hook 'arduino-cli-mode-hook #'arduino-cli-add-serial-monitor-menu)

(define-derived-mode arduino-ino-mode c++-ts-mode "Arduino"
  "Major mode for editing Arduino .ino files."
  (arduino-cli-mode 1))

(add-to-list 'auto-mode-alist '("\\.ino\\'" . arduino-ino-mode))

(setq arduino-cli-default-fqbn "arduino:avr:uno"
      arduino-cli-default-port "/dev/cu.usbmodem2101")

;; bibtex-completion

(with-eval-after-load 'bibtex-completion
  (setf (alist-get 'markdown-ts-mode bibtex-completion-format-citation-functions)
        #'bibtex-completion-format-citation-pandoc-citeproc))

(add-hook 'markdown-ts-mode-hook
          (lambda ()
            (let ((local-bib (expand-file-name "references.bib" default-directory)))
              (when (file-exists-p local-bib)
                (setq-local bibtex-completion-bibliography (list local-bib))))))

(defun my/insert-citation (&optional refresh)
  "Pick a BibTeX entry via `bibtex-completion' and insert its citation.
With prefix argument REFRESH, clear and reload the bibliography cache."
  (interactive "P")
  (require 'bibtex-completion)
  (when refresh (bibtex-completion-clear-cache))
  (bibtex-completion-init)
  (let* ((entries (bibtex-completion-candidates))
         (width (- (frame-width) 4))
         (labels (mapcar (lambda (e) (bibtex-completion-format-entry (cdr e) width)) entries))
         (pick (completing-read "Cite: " labels nil t))
         (idx (cl-position pick labels :test #'string=))
         (key (and idx (bibtex-completion-get-value "=key=" (nth idx entries)))))
    (when key
      (bibtex-completion-insert-citation (list key)))))

;; csv-mode
(add-hook 'csv-mode-hook #'csv-align-mode)

;; dired
;; Requires ls-lisp for directory sorting
(dolist (fn '(dired-omit-mode dired-hide-details-mode)) (add-hook 'dired-mode-hook fn))
(with-eval-after-load 'dired (require 'ls-lisp))

;; dwim-shell-command (demanded: loaded eagerly)
(require 'dwim-shell-command)
(defun dwim-file-mediainfo ()
  "Run mediainfo on the current buffer's file or marked Dired files."
  (interactive)
  (dwim-shell-command-on-marked-files "MediaInfo" "mediainfo '<<f>>'" :utils "mediainfo"))
(defun dwim-file-to-pdf ()
  "Convert marked files to PDF via pandoc and typst.
Prompts for a template: [m]LA, [r]esume, or [d]efault (no template).
Jump to the PDF in Dired when done, whether or not one was there before."
  (interactive)
  (let* ((choice (read-char-choice "Template: [m]LA, [r]esume, [d]efault? " '(?m ?r ?d)))
         (templates '((?m . "mla-template.typ") (?r . "resume.typ")))
         (template-flag
          (if-let* ((file (alist-get choice templates))
		    (path (expand-file-name file "~/.config/typst/")))
              (format " --template=%s" (shell-quote-argument path))
            ""))
         ;; pandoc's typst engine stages a copy of every resource the
         ;; document uses in a `media-<hash>' directory beside the source
         ;; file and deletes it when it finishes.  iCloud Drive sometimes
         ;; lets the files go but refuses the now-empty directories, so
         ;; sweep those husks before converting (it has released the
         ;; previous run's by then) and best-effort afterwards, without
         ;; letting the sweep hide pandoc's own exit status.
         (sweep "find . -maxdepth 1 -type d -regex './media-[0-9a-f]\\{16\\}' -exec rm -rf {} +")
         (script (format "%s; pandoc '<<f>>' -o '<<fne>>.pdf' --pdf-engine=typst%s; st=$?; %s 2>/dev/null; exit $st"
                         sweep template-flag sweep))
         ;; The same files `dwim-shell-command-on-marked-files' draws, as
         ;; the PDFs this command is about to write.
         (pdfs (mapcar (lambda (file)
                         (concat (file-name-sans-extension (expand-file-name file)) ".pdf"))
                       (dwim-shell-command--files))))
    (dwim-shell-command-on-marked-files
     "Converting to pdf"
     script
     ;; Replaces the default focus handling, which only jumps to files
     ;; that are new to the directory and so has nothing to show when a
     ;; conversion merely overwrites the PDF it made last time.
     :on-completion
     (lambda (buffer process)
       (if (/= 0 (process-exit-status process))
           (progn
             (switch-to-buffer buffer)
             (message "Converting to pdf failed"))
         (kill-buffer buffer)
         (when-let ((pdf (car (last pdfs))))
           ;; Revert any Dired buffer already showing the directory
           ;; before jumping: dired-jump's recovery for a stale
           ;; listing inserts a second copy of it.
           (require 'dired)
           (dolist (dired-buffer (dired-buffers-for-dir (file-name-directory pdf)))
             (with-current-buffer dired-buffer
               (revert-buffer t t)))
           (dired-jump nil pdf)))))))
(keymap-global-set "s-i" #'dwim-file-mediainfo)
(keymap-set global-map "<remap> <shell-command>" #'dwim-shell-command)
(keymap-global-set "C-c p" #'dwim-file-to-pdf)
(with-eval-after-load 'dired
  (keymap-set dired-mode-map "<remap> <dired-do-async-shell-command>" #'dwim-shell-command)
  (keymap-set dired-mode-map "<remap> <dired-do-shell-command>" #'dwim-shell-command)
  (keymap-set dired-mode-map "<remap> <dired-smart-shell-command>" #'dwim-shell-command)
  (keymap-set dired-mode-map "e" #'dwim-shell-commands-macos-open-with)
  (keymap-set dired-mode-map "i" #'dwim-file-mediainfo))

;; eglot
;; Flymake is called by eglot automatically
;; No eager `require': loading eglot during init calls `char-displayable-p' before the
;; frame's fonts are ready, which crashes Emacs 31 (SIGBUS in font_style_to_value)
;; about half the time on macOS.
(dolist (hook '(html-mode-hook css-ts-mode-hook js-ts-mode-hook markdown-ts-mode-hook)) (add-hook hook #'eglot-ensure))
(defvar-keymap eglot-actions-prefix-map
  "r" #'eglot-rename "a" #'eglot-code-actions "o" #'eglot-code-action-organize-imports "d" #'eldoc "f" #'eglot-format)
(keymap-global-set "C-c a" eglot-actions-prefix-map)
(with-eval-after-load 'eglot (add-to-list 'eglot-server-programs '(markdown-ts-mode . ("harper-ls" "--stdio"))))

;; elfeed
(keymap-global-set "C-c f" #'elfeed)
(with-eval-after-load 'elfeed (elfeed-org))

;; flymake
(add-hook 'emacs-lisp-mode-hook #'flymake-mode)
(keymap-set goto-map "f" #'flymake-goto-next-error)
(keymap-set goto-map "b" #'flymake-goto-prev-error)
(defvar-keymap my-flymake-repeat-map
  :doc "Keymap to repeat Flymake error navigation."
  :repeat t
  "f" #'flymake-goto-next-error
  "b" #'flymake-goto-prev-error)

;; google-translate
(keymap-global-set "C-c t" #'google-translate-smooth-translate)
(keymap-global-set "C-c T" #'google-translate-at-point)

;; hackernews
(keymap-global-set "C-c h" #'hackernews)

;; html-mode
;; mhtml-mode causes issues with apheleia
(add-to-list 'auto-mode-alist '("\\.html\\'" . html-ts-mode))
(dolist (fn '(visual-wrap-prefix-mode completion-preview-mode)) (add-hook 'html-mode-hook fn))

;; markdown-ts-mode
(defun markdown-h1-title ()
  "Insert an atx level 1 heading with the name of the file."
  (interactive)
  (insert "# " (file-name-base (buffer-file-name)) "\n"))

(defun markdown-h2-today ()
  "Insert a level 2 heading with today's date in iso format."
  (interactive)
  (insert "## " (format-time-string "%F") "\n"))

(defun markdown-mla-frontmatter ()
  "Insert frontmatter for an MLA heading."
  (interactive)
  (insert "---\nprofessor: \nclass: \nword-count: true\n---\n"))

(defun markdown-link-wrap-hook ()
  "Allow `visual-line-mode' to soft-wrap directly between ] and ( in Markdown."
  (set-category-table (copy-category-table))
  (modify-category-entry ?\] ?|))

(defvar-keymap markdown-actions-prefix-map
  "1" #'markdown-h1-title "2" #'markdown-h2-today "f" #'markdown-mla-frontmatter "c" #'my/insert-citation)

(autoload 'markdown-ts-mode "markdown-ts-mode" "Major mode for Markdown using tree-sitter." t)
(add-to-list 'auto-mode-alist '("\\.md\\'" . markdown-ts-mode))

(dolist (fn '(variable-pitch-mode
              visual-fill-column-mode
              visual-wrap-prefix-mode
              obsidian-cli-mode
              macos-text-qol-mode
	      markdown-ts-dnd-mode
              markdown-ts-csv-align-mode
              markdown-link-wrap-hook))
  (add-hook 'markdown-ts-mode-hook fn))

(with-eval-after-load 'markdown-ts-mode
  (keymap-set markdown-ts-mode-map "C-c <down>" markdown-actions-prefix-map)
  (keymap-set markdown-ts-mode-map "<tab>" #'markdown-ts-demote)
  (keymap-set markdown-ts-mode-map "<backtab>" #'markdown-ts-promote)
  (dotimes (i 6)
    (set-face-attribute (intern (format "markdown-ts-heading-%d" (1+ i))) nil
                        :inherit (intern (format "modus-themes-heading-%d" (1+ i)))))

  ;; Work around an Emacs 31.1 markdown-ts-mode bug in
  ;; `markdown-ts--fontify-bare-uri` where `(eq uri-start 0)` is false for
  ;; non-zero buffer positions, causing bare URLs to get a `mailto:` prefix
  ;; and open `message-mode` instead of `browse-url`.
  (defun my/markdown-ts-strip-mailto-http (args)
    (pcase args
      (`(,beg ,end ,url)
       (list beg end
             (if (and (stringp url)
                      (string-match-p "\\`mailto:https?://" url))
                 (replace-regexp-in-string "\\`mailto:" "" url)
               url)))
      (_ args)))
  ;; Links without a scheme, anchor, or extension point to other markdown files.
  (defun my/markdown-ts-append-md (orig-fn beg end url)
    (funcall orig-fn beg end
             (if (and (stringp url)
                      (string-match-p "\\`#\\|\\`[a-z]+:\\|\\.[a-zA-Z0-9]+\\'" url))
		 url
               (concat url ".md"))))
  ;; activate the fix above after appending .md
  (advice-add 'markdown-ts--make-link-button :filter-args
              #'my/markdown-ts-strip-mailto-http)
  (advice-add 'markdown-ts--make-link-button :around
              #'my/markdown-ts-append-md))

;; nov
(add-to-list 'auto-mode-alist '("\\.epub\\'" . nov-mode))
(dolist (hook '(variable-pitch-mode visual-fill-column-mode)) (add-hook 'nov-mode-hook hook))
(keymap-global-set "C-c s" #'read-aloud-buf)

;; prog-mode
;; does not cover languages that inherit from sgml
(dolist (fn '(visual-wrap-prefix-mode completion-preview-mode)) (add-hook 'prog-mode-hook fn))

;; typst-ts-mode
(add-to-list 'auto-mode-alist '("\\.typ\\'" . typst-ts-mode))
(with-eval-after-load 'typst-ts-mode
  (add-to-list 'treesit-language-source-alist '(typst "https://github.com/uben0/tree-sitter-typst")))

;; writegood-mode
(keymap-global-set "C-c g" #'writegood-mode)

(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(agent-shell-preferred-agent-config 'opencode)
 '(apheleia-global-mode t)
 '(auto-insert-directory "~/.config/emacs/templates/")
 '(auto-insert-mode t)
 '(auto-insert-query nil)
 '(auto-save-default nil)
 '(auto-save-visited-mode t)
 '(backward-delete-char-untabify-method nil)
 '(bibtex-completion-bibliography '("references.bib"))
 '(bibtex-completion-cite-prompt-for-optional-arguments nil)
 '(bibtex-completion-display-formats '((t . " ${year:4}  |  ${author:18}  |  ${title:*}")))
 '(column-number-mode t)
 '(completion-auto-help nil)
 '(completion-eager-display nil)
 '(completion-eager-update t)
 '(completion-ignore-case t t)
 '(completions-format 'one-column)
 '(completions-sort 'historical)
 '(confirm-kill-emacs 'y-or-n-p)
 '(context-menu-mode t)
 '(csv-align-max-width 72)
 '(csv-align-padding 3)
 '(cursor-type 'bar)
 '(delete-selection-mode t)
 '(dired-clean-confirm-killing-deleted-buffers nil)
 '(dired-create-destination-dirs 'ask)
 '(dired-dwim-target t)
 '(dired-mouse-drag-files t)
 '(dired-omit-files "^\\(\\.\\.?$\\|\\.DS_Store$\\|\\.localized$\\)")
 '(dired-omit-verbose nil)
 '(dired-recursive-copies 'always)
 '(disabled-command-function nil t)
 '(display-line-numbers-type 'relative)
 '(display-line-numbers-width-start 3)
 '(dwim-shell-commands-git-clone-dirs '("~/Git"))
 '(editorconfig-mode t)
 '(eglot-autoshutdown t)
 '(eglot-code-action-indications '(mode-line))
 '(eglot-code-action-indicator "*")
 '(eldoc-echo-area-prefer-doc-buffer t)
 '(eldoc-echo-area-use-multiline-p t)
 '(electric-pair-mode t)
 '(elfeed-search-date-format '("" -1 :left))
 '(fast-but-imprecise-scrolling t)
 '(fido-vertical-mode t)
 '(find-file-visit-truename t)
 '(flymake-fringe-indicator-position nil)
 '(frame-resize-pixelwise t)
 '(global-hl-line-mode t)
 '(global-nerd-icons-multimodal-mode t)
 '(google-translate-output-destination '(echo-area))
 '(google-translate-show-phonetic t)
 '(google-translate-translation-directions-alist '(("ja" . "en") ("en" . "ja")) t)
 '(ibuffer-human-readable-size t)
 '(imenu-auto-rescan t)
 '(imenu-flatten 'group)
 '(imenu-space-replacement " ")
 '(inhibit-startup-screen t)
 '(isearch-lazy-count t)
 '(large-file-warning-threshold 1000000000)
 '(ls-lisp-dirs-first t)
 '(ls-lisp-ignore-case t)
 '(ls-lisp-use-insert-directory-program nil)
 '(ls-lisp-use-localized-time-format t)
 '(make-backup-files nil)
 '(markdown-ts-dnd-prompt t)
 '(markdown-ts-inline-images t)
 '(mode-line-collapse-minor-modes '(not flymake-mode))
 '(modus-themes-common-palette-overrides
   '((fringe unspecified) (border bg-inactive) (border-mode-line-active unspecified)
     (border-mode-line-inactive unspecified) (underline-link unspecified)
     (underline-link-visited unspecified) (underline-link-symbolic unspecified)
     (fg-heading-0 fg-main) (fg-heading-1 fg-main) (fg-heading-2 fg-main) (fg-heading-3 fg-main)
     (fg-heading-4 fg-main) (fg-heading-5 fg-main) (fg-heading-6 fg-main) (fg-heading-7 fg-main)
     (fg-heading-8 fg-main)))
 '(modus-themes-italic-constructs t)
 '(modus-themes-mixed-fonts t)
 '(mouse-wheel-scroll-amount
   '(1 ((shift) . hscroll) ((meta)) ((control) . 1) ((control meta) . 1)))
 '(nov-text-width t)
 '(ns-alternate-modifier 'none)
 '(ns-function-modifier 'hyper)
 '(ns-right-alternate-modifier 'meta)
 '(obsidian-cli-note-extensions '("md" "tsv"))
 '(obsidian-cli-rename-on-save t)
 '(osx-dictionary-allowed-dictionaries
   '("New Oxford American Dictionary" "Oxford American Writer’s Thesaurus" "Wikipedia"))
 '(package-selected-packages
   '(agent-shell anglish apheleia arduino-cli-mode betweenle bibtex-completion clojure-mode consult
		 csv-mode dwim-shell-command elfeed elfeed-org elfmt exec-path-from-shell ghostel
		 google-translate hackernews lorem-ipsum markdown-indent-mode nerd-icons-completion
		 nerd-icons-multimodal nerd-icons-speedbar nov obsidian-cli osx-dictionary
		 rainbow-mode read-aloud remoto swift-mode typst-ts-mode visual-fill-column
		 writegood-mode))
 '(package-vc-allow-build-commands t)
 '(package-vc-register-as-project nil)
 '(package-vc-selected-packages
   '((consult-bibtex :vc-backend Git :url "https://github.com/mohkale/consult-bibtex")
     (ytr :vc-backend Git :url "https://github.com/xenodium/ytr")
     (nerd-icons-speedbar :vc-backend Git :url "https://github.com/Akane-6730/nerd-icons-speedbar")
     (betweenle :vc-backend Git :url "https://github.com/vikram-mandyam/betweenle.el")
     (nerd-icons-multimodal :vc-backend Git :url
			    "https://github.com/abougouffa/nerd-icons-multimodal")
     (obsidian-cli :url "git@github.com:leaferiksen/obsidian-cli.el.git")
     (elfmt :url "https://github.com/riscy/elfmt")
     (anglish :url "git@github.com:leaferiksen/anglish.el.git")))
 '(pixel-scroll-precision-mode t)
 '(pop-up-windows nil)
 '(project-mode-line t)
 '(read-aloud-engine "say" t)
 '(read-buffer-completion-ignore-case t)
 '(read-process-output-max (* 1024 1024) t)
 '(repeat-exit-key "SPC")
 '(repeat-mode t)
 '(ring-bell-function 'ignore)
 '(scroll-bar-mode nil)
 '(sentence-end-double-space nil)
 '(shr-max-image-proportion 0.6)
 '(shr-width 80)
 '(speedbar-directory-unshown-regexp "^\\(\\.\\.?$\\|\\.DS_Store$\\|\\.localized$\\)")
 '(speedbar-initial-expansion-list-name "files" t)
 '(speedbar-prefer-window t)
 '(speedbar-show-unknown-files t)
 '(speedbar-window-default-width 25)
 '(tool-bar-mode nil)
 '(treesit-auto-install-grammar 'always)
 '(treesit-enabled-modes t)
 '(use-short-answers t)
 '(user-full-name "Leaf Eriksen")
 '(user-mail-address "leaferiksen@gmail.com")
 '(vc-allow-rewriting-published-history t)
 '(vc-auto-revert-mode t)
 '(vc-dir-auto-hide-up-to-date 'revert)
 '(visual-fill-column-width 80)
 '(which-key-mode t)
 '(window-divider-default-bottom-width 4)
 '(window-divider-default-right-width 4)
 '(window-divider-mode t)
 '(word-wrap-by-category t))

(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(default ((t (:family "Maple Mono CN" :height 140))))
 '(fixed-pitch ((t (:family "Maple Mono CN" :height 140))))
 '(markdown-indent-mode-hide-hash ((t (:inherit shadow))))
 '(markdown-ts-code-block-markup-hidden ((t (:inherit markdown-ts-code-block))))
 '(markdown-ts-in-code-block ((t (:inherit fixed-pitch))))
 '(markdown-ts-list-marker ((t (:inherit (shadow fixed-pitch)))))
 '(mode-line-active ((t (:box (:line-width 5 :style flat-button)))))
 '(mode-line-inactive ((t (:box (:line-width 5 :style flat-button)))))
 '(speedbar-separator-face ((t (:box (:line-width 5 :style flat-button)))))
 '(variable-pitch ((t (:height 180 :family "Atkinson Hyperlegible Next")))))

(provide 'init)
;;; init.el ends here
