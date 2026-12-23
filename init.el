;;; ====================================================================================  -*- lexical-binding: t; -*-
;;; init.el Base Emacs Configuration
;;; Greg Silverstein
;;; ====================================================================================
;;; This emacs configuration is deisgned to work on both android phone and
;;; on my desktop / laptop.
;;; This code is broken up into items done regardless and then conditional sections
;;; which execute only based on the appropriate enviornment.
;;; ====================================================================================

;;; ====================================================================================
;;; Universal Setup
(defun greg/universal-setup-items ()
  "Items which are executed no matter what"
  (progn

    ;; Load SSH agent env so Magit can authenticate over SSH
    ;; Reads ~/.ssh/agent.env (written by the bash_profile singleton)
    (let ((agent-env (expand-file-name "~/.ssh/agent.env")))
      (when (file-exists-p agent-env)
        (with-temp-buffer
          (insert-file-contents agent-env)
          (goto-char (point-min))
          (while (re-search-forward "^\\(SSH_[A-Z_]+\\)=\\([^;]+\\)" nil t)
            (setenv (match-string 1) (match-string 2))))))

    (require 'server)
    (unless (server-running-p) (progn (setq server-name "gregs-emacs") (server-start)))
    
 
    ;; Local modules live in ~/.emacs.d/lisp. Kept separate from init.el so
    ;; they can be extracted into their own repositories later.
    (add-to-list 'load-path (expand-file-name "lisp" user-emacs-directory))

    (require 'package)
    
    (setq package-archives
	  '(("melpa" . "https://melpa.org/packages/")
	    ("nongnu" . "https://elpa.nongnu.org/nongnu/")
            ("gnu"   . "https://elpa.gnu.org/packages/")))

    (package-refresh-contents)
    (package-initialize)
    (setq make-backup-files nil)
    (setq auto-save-default nil)
    (setq create-lockfiles nil)
    (setq ring-bell-function 'ignore)
    (global-auto-revert-mode 1)
    (setq auto-revert-verbose nil)
    (add-hook 'org-mode-hook 'org-indent-mode)
    (add-hook 'org-mode-hook #'visual-line-mode)
    
    (defun read-the-law () 
      "This function just opens up my laws file for me to look at"
      (interactive)
      (find-file "~/Organization/00_Books_And_Reference/Logic/rules-laws-and-isms.org"))

    ;; Helper for Claude Code to open files in the current perspective.
    ;; Called directly when used interactively in the GUI, or via the
    ;; file queue when triggered externally (emacsclient -e cannot see
    ;; ns GUI frames on macOS).
    (defun greg/open-in-persp (file)
      "Open FILE in another window within the current perspective.
Reuses an existing non-vterm window, or splits above if only vterm is visible."
      (interactive "fFile: ")
      (let ((buf (find-file-noselect (expand-file-name file))))
        (persp-add-buffer buf)
        (display-buffer buf
          '((display-buffer-use-some-window display-buffer-in-direction)
            (direction . above)
            (window-height . 0.5)
            (inhibit-same-window . t)))))

    ;; File queue for opening files from external processes (e.g. Claude Code).
    ;; External callers write a path to this file; a file-notify watcher
    ;; running in the GUI context picks it up and calls greg/open-in-persp.
    (defvar greg/open-queue-file
      (expand-file-name "~/.emacs.d/.open-queue"))

    (defun greg/process-open-queue ()
      "Read the open queue file and open the requested file."
      (when (file-exists-p greg/open-queue-file)
        (let ((file (string-trim
                     (with-temp-buffer
                       (insert-file-contents greg/open-queue-file)
                       (buffer-string)))))
          (delete-file greg/open-queue-file)
          (when (and (not (string-empty-p file))
                     (file-exists-p file))
            (greg/open-in-persp file)))))

    (require 'filenotify)
    (file-notify-add-watch
     (file-name-directory greg/open-queue-file)
     '(change)
     (lambda (event)
       (when (and (member (nth 1 event) '(created changed))
                  (string= (nth 2 event) greg/open-queue-file))
         (greg/process-open-queue))))

    (unless package-archive-contents
      (package-refresh-contents))
    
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
       consult--source-bookmark consult--source-file-register
       consult--source-recent-file consult--source-project-recent-file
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

    ;; --------------------------------------------------------------------
    ;; Eat terminal -- primarily for running Claude Code.
    ;; Eat is pure Lisp (no compiled module), so unlike vterm (desktop setup)
    ;; it runs on Android too. It also resizes itself (no manual
    ;; window-size hook needed) and keeps a large scrollback buffer, so long
    ;; Claude Code answers can be scrolled back through and searched.
    (defvar greg/claude-code-shell "/bin/zsh"
      "Login shell that `greg/claude-code' runs Claude Code through.
macOS keeps this default; `greg/linux-setup-items' swaps in the account's
own login shell and `greg/android-setup-items' uses Termux's bash.")

    (use-package eat
      :ensure t
      :commands (eat greg/claude-code)
      :bind ("C-c c" . greg/claude-code)
      :custom
      ;; Generous scrollback (in characters) so long Claude answers stay
      ;; reviewable. Default is 131072; nil would mean unlimited.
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
      (define-key eat-char-mode-map (kbd "C-S-v") #'eat-yank)

      (defun greg/claude-code ()
        "Open or switch to an Eat terminal running Claude Code.
Each perspective gets its own Claude buffer, named \"*claude:PERSP*\",
so switching perspectives gives you a separate Claude session.
Launches in the current Projectile project root when available so Claude
starts in the right repository, and runs through a login shell
\(`greg/claude-code-shell') so the full PATH/env is picked up (same
approach as the vterm config in the desktop setup)."
        (interactive)
        (let* ((default-directory
                (or (and (fboundp 'projectile-project-root)
                         (ignore-errors (projectile-project-root)))
                    default-directory))
               (persp (and (bound-and-true-p persp-mode)
                           (persp-current-name)))
               (name (if persp (format "claude:%s" persp) "claude"))
               (bufname (format "*%s*" name))
               (existing (get-buffer bufname)))
          (if (and existing (process-live-p (get-buffer-process existing)))
              (pop-to-buffer existing)
            ;; `eat-make' names the buffer "*NAME*" from its first argument.
            (let ((buf (eat-make name greg/claude-code-shell nil "-l" "-c" "exec claude")))
              (when persp (persp-add-buffer buf))
              (pop-to-buffer buf))))))


    (column-number-mode)
    (global-display-line-numbers-mode 1)

    ;; Custom modeline. This mirrors the stock Emacs format but with two
    ;; changes:
    ;;   1. The `(vc-mode vc-mode)' Git/branch indicator is removed.
    ;;   2. `mode-line-modes' (which renders every minor-mode lighter) is
    ;;      replaced by just `mode-name', so only the MAJOR mode shows.
    ;; `mode-line-misc-info' is kept, so the perspective segment that the
    ;; `perspective' config adds still appears. `mode-line-process' is
    ;; retained because it reports major-mode process state (e.g. a shell
    ;; or compilation status), not a minor mode.
    (setq-default mode-line-format
		  '("%e" mode-line-front-space
		    (:propertize
		     ("" mode-line-mule-info mode-line-client
		      mode-line-modified mode-line-remote
		      mode-line-window-dedicated)
		     display (min-width (6.0)))
		    mode-line-frame-identification
		    mode-line-buffer-identification "   "
		    mode-line-position
		    (project-mode-line project-mode-line-format)
		    "  "
		    ;; Major mode only -- no minor-mode lighters.
		    " " mode-name mode-line-process " "
		    mode-line-misc-info mode-line-end-spaces))

    ;; Disable line numbers in terminal-like buffers (they're slow + visually noisy there)
    (defun greg/disable_line_numbers ()
      "Disable `display-line-numbers-mode' in the current buffer."
      (interactive)
      (display-line-numbers-mode -1))
    (add-hook 'vterm-mode-hook #'greg/disable_line_numbers)
    (add-hook 'eshell-mode-hook #'greg/disable_line_numbers)
    (add-hook 'eat-mode-hook #'greg/disable_line_numbers)

    ;; EWW: no line numbers, and text wrapped to the window. By default shr
    ;; hard-fills each paragraph to the window width at the moment the page
    ;; is drawn, so the text doesn't follow later width changes (rotating the
    ;; phone, splitting the window, text-scale). With `shr-fill-text' nil it
    ;; leaves paragraphs as long lines and `visual-line-mode' wraps them,
    ;; reflowing whenever the width changes.
    (setq shr-fill-text nil)
    (add-hook 'eww-mode-hook #'greg/disable_line_numbers)
    (add-hook 'eww-mode-hook #'visual-line-mode)
   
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

    (defun set-desktop-size ()
      "Sets fonts etc for desktop mode / size"
      (interactive
       (progn
	 (set-face-attribute 'default nil :height 80))))


    (defun set-mobile-size ()
      "Sets fonts etc for mobile mode / size"
      (interactive
       (progn
	 (set-face-attribute 'default nil :height 130))))

    (defun log-bike-ride (duration distance elevation)
      "Prompt for a bike ride log and append it to ~/bike_log.csv.
Prompts for DURATION, DISTANCE, and ELEVATION gained, and appends
a line to the file with today's date."
      (interactive
       (list
	(read-string "Duration (e.g., 1h30m): ")
	(read-string "Distance (km or mi): ")
	(read-string "Elevation gain (m or ft): ")))
      (let* ((date (format-time-string "%Y-%m-%d"))
             (line (format "%s,%s,%s,%s\n" date duration distance elevation))
             (file (expand-file-name "~/bike_log.csv")))
	(with-temp-buffer
	  (insert line)
	  (append-to-file (point-min) (point-max) file))
	(message "Logged ride on %s." date)))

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

    ))
;;; End Universal Setup
;;; ====================================================================================

;;; ====================================================================================
;;; Shared Language Setup (called by macOS, Linux and Android)
;;; Dart / Flutter support lives here rather than inside a single OS's setup
;;; so the exact same config runs everywhere. eglot resolves the language-server
;;; executable from `exec-path' at connect time, so this works anywhere `dart'
;;; is findable there: the login-shell PATH on macOS / Linux, or the Termux bin
;;; dir on Android (which `greg/android-setup-items' adds to `exec-path'/PATH first).
(defun greg/dart-setup-items ()
  "Install and configure Dart + Flutter with eglot.
Portable across environments -- see the section comment above."
  (use-package dart-mode
    :ensure t
    :mode "\\.dart\\'"
    :hook (dart-mode . eglot-ensure))

  (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs
                 '(dart-mode . ("dart" "language-server"
                                "--client-id" "emacs.eglot"))))

  (use-package flutter
    :ensure t
    :after dart-mode
    :bind (:map dart-mode-map
                ("C-c C-r" . flutter-run-or-hot-reload))))
;;; End Shared Language Setup
;;; ====================================================================================

;;; ====================================================================================
;;; Desktop Setup (called by both macOS and Linux)
;;; What the desktop / laptop machines share beyond the universal setup: vterm
;;; and the TypeScript / JS / Python modes. The macOS and Linux
;;; functions below only set the font (and, on Linux, the Claude Code shell)
;;; and then call this, so the two can't drift apart.

(defun greg/desktop-setup-items ()
  "Items shared by the desktop / laptop environments (macOS and Linux)."
  (progn
    (use-package vterm
      :ensure t
      :commands vterm
      :config
      (setq term-prompt-regexp ".*>\s\]")
      (setq vterm-max-scrollback 10000)
      (setq vterm-shell "/bin/bash --login")
      (setq vterm-bell-function #'ignore)
      :hook
      (vterm-mode . (lambda ()
                      ;; Re-sync terminal size whenever the window layout changes.
                      ;; Fixes line-length issues with CLI tools like claude-code.
                      (add-hook 'window-configuration-change-hook
                                (lambda ()
                                  (when (get-buffer-window (current-buffer))
                                    (let ((proc (get-buffer-process (current-buffer)))
                                          (width (window-body-width))
                                          (height (window-body-height)))
                                      (if (fboundp 'vterm-set-size)
                                          (vterm-set-size height width)
                                        (when (and proc (process-live-p proc))
                                          (set-process-window-size proc height width))))))
                                nil t))))

    (use-package typescript-mode
      :ensure t
      :mode "\\.ts\\'"
      :hook (typescript-mode . eglot-ensure))

    (use-package js
      :ensure t
      :mode "\\.js\\'"
      :hook (js-mode . eglot-ensure))

    (use-package python
      :ensure nil
      :init
      (setq major-mode-remap-alist
	    '((python-mode . python-ts-mode)))
      (setq treesit-language-source-alist
	    '((python "https://github.com/tree-sitter/tree-sitter-python")))
      :hook
      (python-ts-mode . eglot-ensure))


    (setq-default eglot-workspace-configuration
		  '(:pyright (:venvPath "."
					:venv ".venv"
					:pythonVersion "3.13")))

    ;; Dart / Flutter -- shared with Android (see greg/dart-setup-items).
    (greg/dart-setup-items)
    ))
;;; End Desktop Setup
;;; ====================================================================================

;;; ====================================================================================
;;; Macos Setup
(defun greg/macos-setup-items ()
  "Items to be executed when logged in on macos only"
  (progn
    (set-face-attribute 'default nil :family "SeriousShanns Nerd Font Mono" :height 160)
    (set-desktop-size)

    ;; vterm and the TypeScript / JS / Python modes (shared with Linux).
    (greg/desktop-setup-items)
    ))
;;; End Macos Setup
;;; ====================================================================================

;;; ====================================================================================
;;; Linux Setup
(defun greg/linux-setup-items ()
  "Items to be executed on a Linux desktop / laptop only.
Does the same thing as the macOS setup. The only differences are the two
things a Linux box can't be assumed to have: zsh and the Nerd Font."
  (progn
    ;; macOS pins Claude Code to /bin/zsh. Linux uses the account's own login
    ;; shell instead (where its PATH is set up), falling back to bash.
    (setq greg/claude-code-shell
          (or (getenv "SHELL") (executable-find "bash") "/bin/sh"))

    ;; Same font as macOS when it's installed (e.g. in ~/.local/share/fonts).
    ;; Skipped in a terminal frame (emacs -nw / over SSH), where the terminal
    ;; owns the font.
    (when (display-graphic-p)
      (if (find-font (font-spec :family "SeriousShanns Nerd Font Mono"))
          (set-face-attribute 'default nil :family "SeriousShanns Nerd Font Mono" :height 160)
        (message "SeriousShanns Nerd Font Mono is not installed; using the default font")))
    (set-desktop-size)

    ;; vterm and the TypeScript / JS / Python modes (shared with macOS).
    (greg/desktop-setup-items)
    ))
;;; End Linux Setup
;;; ====================================================================================

;;; ====================================================================================
;;; Android Setup
(defun greg/android-setup-items ()
  "Items to be executed on an androidj phone environment only"
  (progn
    (push "/data/data/com.termux/files/usr/bin" exec-path)
    (setenv "PATH" (format "%s:%s" "/data/data/com.termux/files/usr/bin"
			   (getenv "PATH")))

    ;; Eat (universal setup) runs Termux's bash: M-x eat for a terminal, and
    ;; C-c c for Claude Code if `claude' is installed in Termux.
    (let ((termux-bash "/data/data/com.termux/files/usr/bin/bash"))
      (setq eat-shell termux-bash
            greg/claude-code-shell termux-bash))

    ;; Dart / Flutter support (shared with macOS). Placed after the Termux
    ;; bin dir has been added to `exec-path'/PATH above, so eglot can find
    ;; the `dart' binary that Termux provides.
    (greg/dart-setup-items)

    (menu-bar-mode 1)
    (tool-bar-mode 1)
    (scroll-bar-mode 1)
    (modifier-bar-mode -1)          ; off: Alt now lives in the tool bar below
    (menu-bar-set-tool-bar-position `bottom)
    (set-face-attribute 'default nil :family "Comic Mono" :height 160)
    (set-mobile-size)
   

    
    (global-set-key (kbd "<volume-up>") 'scroll-down-command)
    (global-set-key (kbd "<volume-down>") 'scroll-up-command)

    ;; ---- Touch tool bar ----------------------------------------------------
    ;; One row of fourteen buttons (fifteen in Org buffers) is the whole touch
    ;; control surface: the modifier bar is off, so this bar is it. Icons come
    ;; from `material-pbm-icons' because PBM renders on the Android build of
    ;; Emacs, whereas the stock arrow icons ship only as SVG (unsupported there)
    ;; and silently show nothing.
    ;;
    ;; Three different mechanisms sit behind the buttons:
    ;;   Ctrl, Alt           -> `input-decode-map', reusing the modifier bar's
    ;;                          own event decoders. A tap applies C- or M- to
    ;;                          whatever is pressed next and pops the soft
    ;;                          keyboard so there is something to press.
    ;;   C-g, arrows, search -> `key-translation-map', so a tap emits a real key
    ;;                          and therefore also works in the minibuffer and
    ;;                          in isearch.
    ;;   Tab, Esc, the rest  -> plain commands. ESC especially must NOT be
    ;;                          key-translated: it is Emacs's meta *prefix* key
    ;;                          and would hang waiting for the rest of a
    ;;                          sequence.

    ;; Material Design icons in PBM form. Installed from GitHub the first time
    ;; Emacs starts here (needs network + git); a no-op afterwards.
    (unless (require 'material-pbm-icons nil t)
      (condition-case err
          (progn
            (package-vc-install "https://github.com/bohonghuang/material-pbm-icons")
            (require 'material-pbm-icons))
        (error (message "material-pbm-icons install failed: %s" err))))

    ;; Touch targets. The pack's glyphs are 24x24 PBMs, but Emacs scales them by
    ;; `image-scaling-factor', so button width is 24*scale + 2*margin + 2*relief.
    ;; At scale 3.2 and horizontal margin 4, the row of 14 needs a
    ;; `frame-pixel-width' of about 1220, and Org's row of 15 about 1300. If it
    ;; wraps, lower the scale from the quick menu (3.0 fits 15 in about 1230) or
    ;; drop the 4. Vertical only changes the height, so raising it is safe.
    (setq image-scaling-factor 3.2)
    (setq tool-bar-button-margin '(4 . 20))

    ;; Keep the global tool bar visible in modes that install their own local one.
    (defun greg/kill-local-tool-bar-map ()
      (kill-local-variable 'tool-bar-map))
    (dolist (h '(prog-mode-hook text-mode-hook special-mode-hook
                                compilation-mode-hook))
      (add-hook h #'greg/kill-local-tool-bar-map))

    ;; Tab: a genuine TAB press (works in the minibuffer, completion, etc.).
    (defun greg-emulate-tab ()
      "Emulate a physical Tab keypress via `execute-kbd-macro'."
      (interactive)
      (execute-kbd-macro (kbd "TAB")))

    ;; Esc: ESC is the meta prefix key, so `execute-kbd-macro'/key-translation
    ;; do nothing. Push the escape char onto `unread-command-events' so the
    ;; command loop reads it exactly like a real Escape press.
    (defun greg-emulate-esc ()
      "Emulate a physical Escape keypress."
      (interactive)
      (push ?\e unread-command-events))

    (defvar greg/android-keyboard-shown nil
      "Non-nil when the keyboard button last asked for the keyboard to show.")

    (defun greg/android-toggle-touch-screen-keyboard ()
      "Show or hide the Android on-screen keyboard."
      (interactive)
      (setq greg/android-keyboard-shown (not greg/android-keyboard-shown))
      (when (boundp 'touch-screen-display-keyboard)
        (setq touch-screen-display-keyboard greg/android-keyboard-shown))
      (frame-toggle-on-screen-keyboard (selected-frame)
                                       (not greg/android-keyboard-shown))
      (message "On-screen keyboard %s"
               (if greg/android-keyboard-shown "shown" "hidden")))

    (defun greg/toggle-line-wrap ()
      "Toggle all line wrapping in the current buffer.
Turns wrapping ON via `visual-line-mode' (word wrap, no truncation) or OFF
(long lines truncated); uses `visual-line-mode' as the on/off state."
      (interactive)
      (if visual-line-mode
          (progn (visual-line-mode -1)
                 (setq truncate-lines t)
                 (message "Line wrapping OFF (lines truncated)"))
        (setq truncate-lines nil)
        (visual-line-mode 1)
        (message "Line wrapping ON (word wrap)")))

    ;; The two numbered buttons are yours to program, e.g.
    ;;   (setq greg/android-tool-bar-custom-commands '(eshell greg/toggle-line-wrap))
    ;; They currently drive Org slides and are greyed out outside a show; see
    ;; "Org slides" below.
    (defcustom greg/android-tool-bar-custom-commands nil
      "Commands run by the numbered quick-action tool-bar buttons.
Slot N (1-based) is run by the numeric-N button.  A slot that is empty
or holds something that is no longer a command just says so when tapped."
      :type '(repeat function))
    (dotimes (i 2)
      (let ((n i))
        (defalias (intern (format "greg/android-tool-bar-custom-command-%d" (1+ n)))
          (lambda ()
            (interactive)
            (let ((command (nth n greg/android-tool-bar-custom-commands)))
              (if (commandp command)
                  (call-interactively command)
                (message "Tool-bar slot %d is unset (see `greg/android-tool-bar-custom-commands')"
                         (1+ n))))))))

    (defvar-local greg/org-headings-collapsed nil
      "Non-nil when `greg/org-toggle-all-headings' last collapsed this buffer.")

    (defun greg/org-toggle-all-headings ()
      "Collapse all Org headings, or expand them if the last tap collapsed them."
      (interactive)
      (if (setq greg/org-headings-collapsed (not greg/org-headings-collapsed))
          (org-cycle-overview)
        (org-fold-show-all)))

    (defun greg/android-adjust-image-scale (delta)
      "Change `image-scaling-factor' by DELTA and redraw images at the new size."
      ;; Round to one decimal so repeated taps don't accumulate float error.
      (setq image-scaling-factor
            (max 0.1 (/ (round (* 10 (+ image-scaling-factor delta))) 10.0)))
      ;; Cached images keep their old size, since the factor isn't part of the
      ;; cache key.
      (clear-image-cache t)
      (message "Image scale: %.1f" image-scaling-factor))

    (defun greg/android-image-scale-up ()
      "Increase `image-scaling-factor' by 0.1."
      (interactive)
      (greg/android-adjust-image-scale 0.1))

    (defun greg/android-image-scale-down ()
      "Decrease `image-scaling-factor' by 0.1."
      (interactive)
      (greg/android-adjust-image-scale -0.1))

    (defun greg/open-monthly-note ()
      "Open this month's note, ~/Organization/02_Documents/YYYY-MM.org.
Switches to its buffer if it is already open, and visits the file if it
exists. Otherwise it opens an empty buffer for it, and the file is
created on the first save."
      (interactive)
      (find-file (expand-file-name (format-time-string "%Y-%m.org")
                                   "~/Organization/02_Documents/")))

    (defvar greg/android-quick-menu-items
      '(("Open monthly note" . greg/open-monthly-note)
        ("IELM"              . ielm)
        ("Eshell"            . eshell)
        ("Font scale up"     . text-scale-increase)
        ("Font scale down"   . text-scale-decrease)
        ("Image scale up"    . greg/android-image-scale-up)
        ("Image scale down"  . greg/android-image-scale-down))
      "Label and command pairs always shown in the tool-bar quick menu.")

    (defvar greg/android-quick-menu-mode-items
      '((org-mode
         ("Org tree slide mode"       . org-tree-slide-mode)
         ("Show/hide previews"        . org-toggle-inline-images)
         ("Expand/shrink all headers" . greg/org-toggle-all-headings)))
      "Extra quick menu items, as (MODE (LABEL . COMMAND)...) entries.")

    (defun greg/android-quick-menu ()
      "Pop a tappable menu of commands for the current buffer and run the choice."
      (interactive)
      (let ((panes (list (cons "Commands" greg/android-quick-menu-items))))
        (pcase-dolist (`(,mode . ,items) greg/android-quick-menu-mode-items)
          (when (derived-mode-p mode)
            (push (cons (symbol-name mode) items) panes)))
        (let ((command (x-popup-menu (list '(20 20) (selected-window))
                                     (cons "Quick menu" panes))))
          (when command
            (call-interactively command)))))

    ;; The row, left to right. Each entry is (ICON COMMAND EVENT . PROPS): EVENT is the
    ;; tool-bar event symbol the translations below hang off. Where a button is
    ;; translated to a real key, COMMAND is what that key runs -- it documents
    ;; the button, but the translation is what actually fires.
    (defvar greg/android-tool-bar-items
      '(("keyboard-esc"             greg-emulate-esc          esc)
        ("keyboard-tab"             greg-emulate-tab          tab)
        ;; :enable greys a modifier button out while it is armed, which is the
        ;; only feedback that a modifier is pending.
        ("alpha-c-box-outline"      event-apply-control-modifier control
         :enable (modifier-bar-available-p 'control))
        ("alpha-a-box-outline"      event-apply-meta-modifier meta
         :enable (modifier-bar-available-p 'meta))
        ("close-outline"            keyboard-quit             quit)
        ("arrow-left"               backward-char             left)
        ("arrow-up"                 previous-line             up)
        ("arrow-down"               next-line                 down)
        ("arrow-right"              forward-char              right)
        ("magnify"                  consult-line              search)
        ("keyboard-outline"         greg/android-toggle-touch-screen-keyboard keyboard)
        ("menu"                     greg/android-quick-menu   quick-menu)
        ("numeric-1-circle-outline" greg/android-tool-bar-custom-command-1 slot-1
         :enable (bound-and-true-p org-tree-slide-mode))
        ("numeric-2-circle-outline" greg/android-tool-bar-custom-command-2 slot-2
         :enable (bound-and-true-p org-tree-slide-mode))
        ;; C-c C-t: makes the heading a TODO, then cycles TODO -> DONE -> none.
        ;; Org buffers only, and last, so nothing else shifts when it appears.
        ("checkbox-marked-outline"  org-todo                  todo
         :visible (derived-mode-p 'org-mode)))
      "Single-row button list for the Android touch tool bar.")

    (setq tool-bar-map (make-sparse-keymap))
    (dolist (item greg/android-tool-bar-items)
      (apply #'tool-bar-add-item item))

    ;; Ctrl and Alt. `modifier-bar-mode' normally installs these
    ;; `input-decode-map' entries; it is off, so install just the two modifiers
    ;; we keep. Note these compose with the soft keyboard, not with the other
    ;; tool-bar buttons: stock `modifier-bar-button' signals `user-error' if the
    ;; next event is a tool-bar event that is not itself a modifier.
    (define-key input-decode-map [tool-bar control]
                #'tool-bar-event-apply-control-modifier)
    (define-key input-decode-map [tool-bar meta]
                #'tool-bar-event-apply-meta-modifier)

    ;; Buttons that emit a real key. Rebuilding the whole `<tool-bar>' prefix,
    ;; rather than adding keys to it, also drops translations left over from an
    ;; earlier version of this config when init.el is re-evaluated in a running
    ;; session.
    (define-key key-translation-map (kbd "<tool-bar>") (make-sparse-keymap))
    (define-key key-translation-map (kbd "<tool-bar> <quit>")   (kbd "C-g"))
    (define-key key-translation-map (kbd "<tool-bar> <left>")   (kbd "<left>"))
    (define-key key-translation-map (kbd "<tool-bar> <up>")     (kbd "<up>"))
    (define-key key-translation-map (kbd "<tool-bar> <down>")   (kbd "<down>"))
    (define-key key-translation-map (kbd "<tool-bar> <right>")  (kbd "<right>"))
    (define-key key-translation-map (kbd "<tool-bar> <search>") (kbd "C-s"))

    ;; Plain keyboard bindings; no button depends on these.
    (global-set-key (kbd "M-s M-s") #'isearch-forward)
    (global-set-key (kbd "M-g M-s") #'consult-imenu)
    (global-set-key (kbd "M-s M-g") (if (executable-find "rg") #'consult-ripgrep #'consult-grep))
    (global-set-key (kbd "C-x M-g") #'greg/android-toggle-touch-screen-keyboard)
    (global-set-key (kbd "C-x M-s") #'read-only-mode)

    ;; ---- Org slides --------------------------------------------------------
    ;; The show itself is set up in `greg/universal-setup-items'. The quick menu
    ;; starts and ends it. During a show, button 1 goes forward and button 2
    ;; goes back; the rest of the time they are greyed out.
    (setq greg/android-tool-bar-custom-commands
          '(org-tree-slide-move-next-tree org-tree-slide-move-previous-tree))

    ;; ---- Web browsing: EWW first -------------------------------------------
    ;; Org follows http/https links through `browse-url', as do help buffers
    ;; and `M-x browse-url', so pointing `browse-url-browser-function' at EWW
    ;; makes EWW the browser for all of them. That covers both C-c C-o and a
    ;; tap: touch-screen.el turns a tap on a link into mouse-2, which Org
    ;; binds to `org-open-at-mouse'. C-u C-c C-o opens the link in a new EWW
    ;; buffer instead of reusing *eww*.
    ;;
    ;; Two things are handed to Android instead. `browse-url-default-android-browser'
    ;; sends a plain VIEW intent, so Android picks the app:
    ;;   YouTube links -> PipePipe. Needs Settings > Apps > PipePipe > Open by
    ;;                    default > "Open supported links", with the YouTube
    ;;                    links added; without it they open in Vanadium.
    ;;   `&' in EWW    -> Vanadium, for the pages that need JavaScript.
    ;;
    ;; Emacs can't be Android's default browser (its manifest doesn't claim
    ;; http/https), so links tapped in other apps still open in Vanadium.
    (defvar greg/youtube-url-regexp
      "\\`https?://\\([^/]+\\.\\)?\\(youtube\\.com\\|youtu\\.be\\)/"
      "Matches YouTube links, which go to PipePipe rather than EWW.")
    (setq browse-url-browser-function #'eww-browse-url
          browse-url-secondary-browser-function #'browse-url-default-android-browser
          browse-url-handlers
          `((,greg/youtube-url-regexp . browse-url-default-android-browser)))
    ;; Following a link *inside* EWW only goes through `browse-url' (and so
    ;; the handler above) when the URL matches this; otherwise EWW would try
    ;; to render YouTube itself.
    (setq eww-use-browse-url (concat "\\`mailto:\\|" greg/youtube-url-regexp))

    ;; ---- Launching other Android apps --------------------------------------
    ;; `android-app-launcher' drives Android's activity manager to start other
    ;; apps; see lisp/android-app-launcher.org for why that is needed and what
    ;; `am', `pm' and `cmd' actually are. Required last on purpose: this whole
    ;; function is one `progn', so anything that signals here cannot take the
    ;; tool bar set up above it down with it.
    (require 'android-app-launcher)
    ;; Muscle memory only; drop this whenever. The real command is
    ;; `android-app-launcher-launch'.
    (defalias 'greg/android-launch-app #'android-app-launcher-launch)

    ))
;;; End Android Setup
;;; ====================================================================================

;;; ====================================================================================
;;; Actual initialization Happens Here!
;;; ====================================================================================
(greg/universal-setup-items)
(cond
 ((eq system-type 'darwin)
  (message (format "Loading Mac Config: %s" system-type))
  (greg/macos-setup-items))
 ((eq system-type 'android)
  (message (format "Loading Android Config: %s" system-type))
  (greg/android-setup-items))
 ((eq system-type 'gnu/linux)
  (message (format "Loading Linux Config: %s" system-type))
  (greg/linux-setup-items))
 (t
  (message (format "Unexpected Operating System Type Encountered: %s" system-type))
  (display-warning :warning (format "Unexpected Operating System Type Encountered: %s" system-type))))


(provide 'init)
;;; init.el ends here
(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(package-selected-packages
   '(corfu diminish eat ef-themes embark-consult htmlize magit marginalia
	   markdown-mode orderless perspective projectile
	   selected-window-accent-mode sketch-mode svg-lib
	   typescript-mode vertico vterm)))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 )
