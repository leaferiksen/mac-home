;;; markdown-ts-dnd.el --- Drag and drop images into markdown-ts-mode -*- lexical-binding: t; -*-

;; Version: 0.1
;; Package-Requires: ((emacs "31.1"))
;; Keywords: markdown, convenience, files

;;; Commentary:

;; A buffer-local minor mode.  In buffers where it is enabled, dropping
;; an image file, or an image dragged from a web browser, copies or
;; downloads it into `markdown-ts-dnd-image-dir' (relative to the
;; Markdown file) and inserts a Markdown image link at point.  Drops
;; into other buffers behave as usual.
;;
;; Enable with:
;;
;;   (add-hook 'markdown-ts-mode-hook #'markdown-ts-dnd-mode)

;;; Code:

(require 'cl-lib)
(require 'dnd)
(require 'image-file)
(require 'subr-x)
(require 'url)
(require 'url-parse)
(require 'url-util)

(defgroup markdown-ts-dnd nil
  "Drag and drop images into `markdown-ts-mode' buffers."
  :group 'markdown
  :prefix "markdown-ts-dnd-")

(defcustom markdown-ts-dnd-image-dir "assets"
  "Directory, relative to the Markdown file, where dropped images are saved."
  :type 'string)

(defconst markdown-ts-dnd--handlers
  '(markdown-ts-dnd-file markdown-ts-dnd-url)
  "Handler functions installed in `dnd-protocol-alist'.")

(defvar markdown-ts-dnd-mode)

(defun markdown-ts-dnd--active-p ()
  "Non-nil if the current buffer should receive dropped images."
  (and markdown-ts-dnd-mode buffer-file-name))

(defun markdown-ts-dnd--fallback (uri action)
  "Call the next matching handler for URI, skipping ours."
  (when-let* ((entry (cl-find-if
                      (lambda (e)
                        (and (string-match-p (car e) uri)
                             (not (memq (cdr e) markdown-ts-dnd--handlers))))
                      dnd-protocol-alist)))
    (funcall (cdr entry) uri action)))

(defcustom markdown-ts-dnd-prompt nil
  "When to ask what to call the saved image.
nil means never, `conflict' means only when the name is already taken,
and t means always."
  :type '(choice (const :tag "Never" nil)
                 (const :tag "Only on name conflict" conflict)
                 (const :tag "Always" t)))

(defcustom markdown-ts-dnd-name-function nil
  "Function that maps the original file name to the name to save under.
It receives the name with no directory, for example \"Screenshot 1 (2).png\".
If nil, the original name is used, with whitespace replaced by underscores."
  :type '(choice (const :tag "Keep original name" nil) function))

(defun markdown-ts-dnd--clean (name)
  "Return NAME with no directory part and no whitespace."
  (replace-regexp-in-string "[ \t]+" "_" (file-name-nondirectory name)))

(defun markdown-ts-dnd--read-name (name ext prompt)
  "Ask for a file name, defaulting to NAME.  Keep EXT if none is typed."
  (let ((new (markdown-ts-dnd--clean (read-string prompt name))))
    (when (string-empty-p (file-name-sans-extension new))
      (user-error "Empty file name"))
    (if (file-name-extension new) new (concat new ext))))

(defun markdown-ts-dnd--uniquify (name dir)
  "Return NAME, or NAME with -1, -2, ... added, so it doesn't exist in DIR."
  (let ((base (file-name-sans-extension name))
        (ext (file-name-extension name t))
        (n 1)
        (candidate name))
    (while (file-exists-p (expand-file-name candidate dir))
      (setq candidate (format "%s-%d%s" base n ext)
            n (1+ n)))
    candidate))

(defun markdown-ts-dnd--dest (name)
  "Return the destination path for an image originally called NAME."
  (let* ((dir (expand-file-name markdown-ts-dnd-image-dir
                                (file-name-directory buffer-file-name)))
         (ext (file-name-extension name t))
         (name (markdown-ts-dnd--clean
                (if markdown-ts-dnd-name-function
                    (funcall markdown-ts-dnd-name-function name)
                  name))))
    (make-directory dir t)
    (when (eq markdown-ts-dnd-prompt t)
      (setq name (markdown-ts-dnd--read-name name ext "Save image as: ")))
    (if markdown-ts-dnd-prompt
        (while (file-exists-p (expand-file-name name dir))
          (setq name (markdown-ts-dnd--read-name
                      name ext (format "%s already exists, save as: " name))))
      (setq name (markdown-ts-dnd--uniquify name dir)))
    (expand-file-name name dir)))

(defun markdown-ts-dnd--insert-link (dest)
  "Insert a Markdown image link to DEST, relative to the current file."
  (let ((rel (file-relative-name dest (file-name-directory buffer-file-name))))
    (insert (format "![%s](%s)"
                    (file-name-base dest)
                    (replace-regexp-in-string " " "%20" rel)))))

(defun markdown-ts-dnd-file (uri action)
  "Handle a dropped local file URI.  ACTION is the drop action."
  (let ((file (ignore-errors (dnd-get-local-file-name uri t))))
    (if (and file
             (markdown-ts-dnd--active-p)
             (string-match-p (image-file-name-regexp) file))
        (let ((dest (markdown-ts-dnd--dest (file-name-nondirectory file))))
          (copy-file file dest)
          (markdown-ts-dnd--insert-link dest)
          'private)
      (markdown-ts-dnd--fallback uri action))))

(defun markdown-ts-dnd-url (uri action)
  "Handle a dropped http(s) URI, e.g. an image dragged from a browser.
ACTION is the drop action."
  (let* ((parsed (url-generic-parse-url uri))
         (path (car (url-path-and-query parsed))))
    (if (and (markdown-ts-dnd--active-p)
             path
             (string-match-p (image-file-name-regexp) path))
        (let* ((name (url-unhex-string (file-name-nondirectory path)))
               (dest (markdown-ts-dnd--dest name)))
          (message "Downloading %s ..." uri)
          (condition-case err
              (progn
                (url-copy-file uri dest)
                (markdown-ts-dnd--insert-link dest)
                (message "Saved %s" (file-relative-name dest))
                'private)
            (error
             (when (file-exists-p dest) (delete-file dest))
             (user-error "Could not download image: %s"
                         (error-message-string err)))))
      (markdown-ts-dnd--fallback uri action))))

(defun markdown-ts-dnd--install ()
  "Install our handlers at the front of `dnd-protocol-alist'."
  (markdown-ts-dnd--uninstall)
  (setq dnd-protocol-alist
        (append '(("^file:"   . markdown-ts-dnd-file)
                  ("^https?:" . markdown-ts-dnd-url))
                dnd-protocol-alist)))

(defun markdown-ts-dnd--uninstall ()
  "Remove our handlers from `dnd-protocol-alist'."
  (setq dnd-protocol-alist
        (cl-remove-if (lambda (e) (memq (cdr e) markdown-ts-dnd--handlers))
                      dnd-protocol-alist)))

;;;###autoload
(define-minor-mode markdown-ts-dnd-mode
  "Minor mode: drop images into this Markdown buffer.
Dropped image files and image URLs are saved under
`markdown-ts-dnd-image-dir' and linked with Markdown image syntax."
  :lighter nil
  :group 'markdown-ts-dnd
  (cond
   (markdown-ts-dnd-mode
    (markdown-ts-dnd--install))
   ;; Remove the handlers once no live buffer uses the mode.
   ((not (cl-some (lambda (b)
                    (buffer-local-value 'markdown-ts-dnd-mode b))
                  (buffer-list)))
    (markdown-ts-dnd--uninstall))))

(provide 'markdown-ts-dnd)
;;; markdown-ts-dnd.el ends here
