;;; ====================================================================================  -*- lexical-binding: t; -*-
;;; install-universal-packages.el
;;; Greg Silverstein
;;; ====================================================================================
;;; Set up package repositories and install any packages that are used regardless of host
;;; os since this config bridges Android, Macos and Linux
;;; ====================================================================================
(provide 'install-universal-packages)
(message "Installing Universal Packages")

;; Set up Package Repositories
(require 'package)
(setq package-archives
      '(("melpa" . "https://melpa.org/packages/")
	("nongnu" . "https://elpa.nongnu.org/nongnu/")
        ("gnu"   . "https://elpa.gnu.org/packages/")))


;; Create a list of non source controll installed packages and install them   
(defvar my/packages
  '(modus-themes
    ef-themes
    vertico
    orderless
    marginalia
    consult
    embark
    embark-consult
    use-package
    diminish
    htmlize
    corfu))

(dolist (pkg my/packages)
  (unless (package-installed-p pkg)
    (package-install pkg)))


;; Configure them

(unless package-archive-contents
  (package-refresh-contents))


(load-theme 'ef-cherie :no-confirm)
(setq modus-themes-italic-constructs t
      modus-themes-bold-constructs t)

(vertico-mode 1)
(savehist-mode 1)

(setq completion-styles '(orderless)
      completion-category-defaults nil
      completion-category-overrides '((file (styles partial-completion))))

(marginalia-mode 1)
(global-set-key (kbd "C-s") #'consult-line)
(global-set-key (kbd "M-y") #'consult-yank-pop)


(global-set-key (kbd "C-.") #'embark-act) ;; pick some keybinding
(global-set-key (kbd "C-;") #'embark-dwim)
(global-set-key (kbd "C-h B") #'embark-bindings)

(use-package consult
  :ensure t
  :bind (("C-c M-x" . consult-mode-command)
	 ("C-x b" . consult-buffer)
	  ("M-s d" . consult-find) 
	 ("M-s c" . consult-locate)
	 ("M-s g" . consult-grep)
	 ("M-s G" . consult-git-grep)
	 ("M-s r" . consult-ripgrep)
	 ("M-s l" . consult-line)
	 ("M-s L" . consult-line-multi))
  :hook (completion-list-mode . consult-preview-at-point-mode)
  :init
  (setq register-preview-delay 0.5
	register-preview-function #'consult-register-format)
  (advice-add #'register-preview :override #'consult-register-window)
  (setq xref-show-xrefs-function #'consult-xref
	xref-show-definitions-function #'consult-xref)
  :config
  (consult-customize
   consult-theme :preview-key '(:debounce 0.2 any)
   consult-ripgrep consult-git-grep consult-grep
   consult-bookmark consult-recent-file consult-xref
   :preview-key '(:debounce 0.4 any))
  (setq consult-narrow-key "<"))

(use-package eglot
  :defer t
  :bind (:map eglot-mode-map
	      ("C-c l a" . eglot-code-actions)
	      ("C-c l r" . eglot-rename)
	      ("C-c l f" . eglot-format)
	      ("C-c l d" . eldoc))
  :custom (eglot-report-progress nil)
  :config
  (setq read-process-output-max (* 1024 1024))
  (setq eglot-events-buffer-size 0)

  ;; Force Eglot to use Pyright for python-mode
  (add-to-list 'eglot-server-programs
	       `(python-mode . ("basedpyright-langserver" "--stdio")))
  (add-to-list 'eglot-server-programs
	       `(python-ts-mode . ("basedpyright-langserver" "--stdio")))

  (add-to-list 'eglot-server-programs
	       `(typescript-mode . ("typescript-language-server" "--stdio")))
  (add-to-list 'eglot-server-programs
	       `(js-mode . ("typescript-language-server" "--stdio"))))

(use-package eat
  :ensure t
  :custom
  (eat-term-scrollback-size 1000000)
  :config
  ;; Mouse-wheel scrolling through the terminal and its scrollback.
  (setq eat-enable-mouse t)
  (define-key eat-semi-char-mode-map (kbd "s-v") #'eat-yank)
  (define-key eat-semi-char-mode-map (kbd "C-S-v") #'eat-yank)
  (define-key eat-char-mode-map (kbd "s-v") #'eat-yank)
  (define-key eat-char-mode-map (kbd "C-S-v") #'eat-yank))

(with-eval-after-load 'embark
  (require 'embark-consult))

(setq corfu-auto t
      corfu-cycle t
      corfu-preview-current nil)
(global-corfu-mode 1)
(setq corfu-popupinfo-delay 0.2)
(corfu-popupinfo-mode 1)
(with-eval-after-load 'diminish
  (diminish 'corfu-mode)
  (diminish 'eldoc-mode))


(setq tab-always-indent 'complete)


(use-package magit
  :ensure t
  :bind (("C-x g" . magit-status)
	 ("C-x C-g" . magit-status))
  :custom
  (magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1))

(use-package markdown-mode
  :ensure t
  :mode ("README\\.md\\'" . gfm-mode)
  :init (setq markdown-command "multimarkdown")
  :bind (:map markdown-mode-map
	      ("C-c C-e" . markdown-do)))

(use-package sketch-mode
  :ensure t
  :defer t)

(use-package selected-window-accent-mode
  :ensure t 
  :config (selected-window-accent-mode 1)
  :custom
  (selected-window-accent-fringe-thickness 10)
  (selected-window-accent-custom-color "#CC5500")
  (selected-window-accent-mode-style 'subtle))


;; projectile basics
(use-package projectile
  :ensure t
  :diminish projectile-mode
  :config (projectile-mode)
  :bind-keymap
  ("C-c p" . projectile-command-map)
  :init
  ;; NOTE: Set this to the folder where you keep your Git repos!
  (when (file-directory-p "~/")
    (setq projectile-project-search-path '("~/")))
  (setq projectile-switch-project-action #'projectile-dired))


;; perspective mode
(use-package perspective
  :ensure t
  :bind
  ("C-x C-b" . persp-list-buffers)
  :custom
  (persp-mode-prefix-key (kbd "C-x C-p"))
  (persp-show-modestring nil)           ; disable built-in indicator; we provide our own
  :init
  (persp-mode)
  :config
  ;; Two-segment modeline indicator: name + buffer count. Each chunk is its
  ;; own single-tap target so the same UI works on touch (Android native
  ;; Emacs has no reliable mouse-3) and on desktop.
  ;;   [name]  -> mouse-1: switch perspective
  ;;   ≡N      -> mouse-1: popup of this perspective's buffers
  (defvar greg/persp-name-map
    (let ((map (make-sparse-keymap)))
      (define-key map [mode-line mouse-1] #'persp-switch)
      map))

  (defvar greg/persp-buf-map
    (let ((map (make-sparse-keymap)))
      (define-key map [mode-line mouse-1] #'greg/persp-buffer-menu)
      map))

  (defun greg/persp-buffer-menu (event)
    "Pop a menu of the current perspective's buffers and switch the
window whose modeline was clicked to the chosen buffer."
    (interactive "e")
    (let* ((window (posn-window (event-start event)))
           (names  (sort (persp-current-buffer-names) #'string<))
           (menu   (list "Perspective buffers"
                         (cons (persp-current-name)
                               (mapcar (lambda (n) (cons n n)) names))))
           (choice (x-popup-menu event menu)))
      (when choice
        (select-window window)
        (persp-switch-to-buffer choice))))

  (defun greg/persp-modeline-segment ()
    "Two-chunk modeline indicator for the current perspective."
    (when (and (bound-and-true-p persp-mode) (persp-curr))
      (concat
       (propertize (format " [%s] " (persp-current-name))
                   'face 'bold
                   'help-echo "Tap: switch perspective"
                   'mouse-face 'mode-line-highlight
                   'local-map greg/persp-name-map)
       (propertize (format " ≡%d " (length (persp-current-buffer-names)))
                   'face 'bold
                   'help-echo "Tap: list/switch buffers in this perspective"
                   'mouse-face 'mode-line-highlight
                   'local-map greg/persp-buf-map))))

  (add-to-list 'mode-line-misc-info '(:eval (greg/persp-modeline-segment)) t))

(use-package which-key
  :ensure t
  :init (which-key-mode)
  :diminish which-key-mode
  :config
  (setq which-key-idle-delay 1))
(setq ivy-initial-inputs-alist nil)

;; Org slides: present an Org file, with each heading as a slide. `M-x
;; org-tree-slide-mode' starts and ends the show; C-> and C-< move between
;; slides. Android also puts next and previous on the tool bar.
(use-package org-tree-slide
  :ensure t
  :custom (org-tree-slide-slide-in-effect nil))

(defun greg/slides-on ()
  "Make the current buffer readable as a slide."
  (display-line-numbers-mode -1)
  (text-scale-set 2))

(defun greg/slides-off ()
  "Undo `greg/slides-on'."
  (display-line-numbers-mode 1)
  (text-scale-set 0))

;; Each time org-tree-slide shows a slide it folds the slide's sub-headings
;; down to their titles, so expanding them before the show doesn't help.
;; Unfold them again once the slide is up.
(defun greg/slides-show-subtree ()
  "Show the current slide's sub-headings with their text."
  (save-excursion
    (goto-char (point-min))
    (when (org-at-heading-p)
      (org-fold-show-subtree))))

(add-hook 'org-tree-slide-play-hook #'greg/slides-on)
(add-hook 'org-tree-slide-stop-hook #'greg/slides-off)
(add-hook 'org-tree-slide-after-narrow-hook #'greg/slides-show-subtree)

;; SVG editing and preview
(add-to-list 'auto-mode-alist '("\\.svg\\'" . nxml-mode))


(defun preview-svg-buffer ()
  "Preview the current SVG file in a buffer below."
  (interactive)
  (let ((xml (buffer-string))
        (buf (get-buffer-create "*SVG Preview*")))
    (with-current-buffer buf
      (erase-buffer)
      (insert-image (create-image xml 'svg t))
      (goto-char (point-min)))
    (display-buffer buf '(display-buffer-below-selected))))

(add-hook 'nxml-mode-hook
          (lambda ()
            (when (and (buffer-file-name)
                       (string-suffix-p ".svg" (buffer-file-name)))
              (local-set-key (kbd "C-c p") #'preview-svg-buffer))))
