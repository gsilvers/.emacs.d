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

;; Consult bindings -- shared by every OS, Android included.
(use-package consult
  :ensure t
  ;; Replace bindings. Lazily loaded due by `use-package'.
  :bind (;; C-c bindings in `mode-specific-map'
	 ("C-c M-x" . consult-mode-command)
	 ("C-c h" . consult-history)
	 ("C-c k" . consult-kmacro)
	 ("C-c m" . consult-man)
	 ("C-c i" . consult-info)
	 ([remap Info-search] . consult-info)
	 ;; C-x bindings in `ctl-x-map'
	 ("C-x M-:" . consult-complex-command) ;; orig. repeat-complex-command
	 ("C-x b" . consult-buffer) ;; orig. switch-to-buffer
	 ("C-x 4 b" . consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
	 ("C-x 5 b" . consult-buffer-other-frame) ;; orig. switch-to-buffer-other-frame
	 ("C-x t b" . consult-buffer-other-tab) ;; orig. switch-to-buffer-other-tab
	 ("C-x r b" . consult-bookmark) ;; orig. bookmark-jump
	 ("C-x p b" . consult-project-buffer) ;; orig. project-switch-to-buffer
	 ;; Custom M-# bindings for fast register access
	 ("M-#" . consult-register-load)
	 ("M-'" . consult-register-store) ;; orig. abbrev-prefix-mark (unrelated)
	 ("C-M-#" . consult-register)
	 ;; Other custom bindings
	 ("M-y" . consult-yank-pop) ;; orig. yank-pop
	 ;; M-g bindings in `goto-map'
	 ("M-g e" . consult-compile-error)
	 ("M-g f" . consult-flymake) ;; Alternative: consult-flycheck
	 ("M-g g" . consult-goto-line) ;; orig. goto-line
	 ("M-g M-g" . consult-goto-line) ;; orig. goto-line
	 ("M-g o" . consult-outline) ;; Alternative: consult-org-heading
	 ("M-g m" . consult-mark)
	 ("M-g k" . consult-global-mark)
	 ("M-g i" . consult-imenu)
	 ("M-g I" . consult-imenu-multi)
	 ;; M-s bindings in `search-map'
	 ("M-s d" . consult-find) ;; Alternative: consult-fd
	 ("M-s c" . consult-locate)
	 ("M-s g" . consult-grep)
	 ("M-s G" . consult-git-grep)
	 ("M-s r" . consult-ripgrep)
	 ("M-s l" . consult-line)
	 ("M-s L" . consult-line-multi)
	 ("M-s k" . consult-keep-lines)
	 ("M-s u" . consult-focus-lines)
	 ;; Isearch integration
	 ("M-s e" . consult-isearch-history)
	 :map isearch-mode-map
	 ("M-e" . consult-isearch-history) ;; orig. isearch-edit-string
	 ("M-s e" . consult-isearch-history) ;; orig. isearch-edit-string
	 ("M-s l" . consult-line) ;; needed by consult-line to detect isearch
	 ("M-s L" . consult-line-multi) ;; needed by consult-line to detect isearch
	 ;; Minibuffer history
	 :map minibuffer-local-map
	 ("M-s" . consult-history) ;; orig. next-matching-history-element
	 ("M-r" . consult-history)) ;; orig. previous-matching-history-element

  ;; Enable automatic preview at point in the *Completions* buffer. This is
  ;; relevant when you use the default completion UI.
  :hook (completion-list-mode . consult-preview-at-point-mode)

  ;; The :init configuration is always executed (Not lazy)
  :init

  ;; Optionally configure the register formatting. This improves the register
  ;; preview for `consult-register', `consult-register-load',
  ;; `consult-register-store' and the Emacs built-ins.
  (setq register-preview-delay 0.5
	register-preview-function #'consult-register-format)

  ;; Optionally tweak the register preview window.
  ;; This adds thin lines, sorting and hides the mode line of the window.
  (advice-add #'register-preview :override #'consult-register-window)

  ;; Use Consult to select xref locations with preview
  (setq xref-show-xrefs-function #'consult-xref
	xref-show-definitions-function #'consult-xref)

  ;; Configure other variables and modes in the :config section,
  ;; after lazily loading the package.
  :config

  ;; Optionally configure preview. The default value
  ;; is 'any, such that any key triggers the preview.
  ;; (setq consult-preview-key 'any)
  ;; (setq consult-preview-key "M-.")
  ;; (setq consult-preview-key '("S-<down>" "S-<up>"))
  ;; For some commands and buffer sources it is useful to configure the
  ;; :preview-key on a per-command basis using the `consult-customize' macro.
  (consult-customize
   consult-theme :preview-key '(:debounce 0.2 any)
   consult-ripgrep consult-git-grep consult-grep
   consult-bookmark consult-recent-file consult-xref
    ;; :preview-key "M-."
   :preview-key '(:debounce 0.4 any))

  ;; Optionally configure the narrowing key.
  ;; Both < and C-+ work reasonably well.
  (setq consult-narrow-key "<") ;; "C-+"

  ;; Optionally make narrowing help available in the minibuffer.
  ;; You may want to use `embark-prefix-help-command' or which-key instead.
  ;; (define-key consult-narrow-map (vconcat consult-narrow-key "?") #'consult-narrow-help)

  ;; By default `consult-project-function' uses `project-root' from project.el.
  ;; Optionally configure a different project root function.
;;;; 1. project.el (the default)
  ;; (setq consult-project-function #'consult--default-project--function)
;;;; 2. vc.el (vc-root-dir)
  ;; (setq consult-project-function (lambda (_) (vc-root-dir)))
;;;; 3. locate-dominating-file
  ;; (setq consult-project-function (lambda (_) (locate-dominating-file "." ".git")))
;;;; 4. projectile.el (projectile-project-root)
  ;; (autoload 'projectile-project-root "projectile")
  ;; (setq consult-project-function (lambda (_) (projectile-project-root)))
;;;; 5. No project support
  ;; (setq consult-project-function nil)
  )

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

  ;; macOS Cmd-V (and C-S-v) should paste *into the terminal* via
  ;; `eat-yank', which sends the clipboard to the running process.
  ;; The default global `yank' tries to insert into Eat's output,
  ;; which is read-only and errors with "text is read-only".
  ;; (C-y already does the right thing in semi-char mode.)
  ;; On Linux, s-v is Super-V and C-S-v is the usual terminal paste.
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
