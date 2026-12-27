;;; ====================================================================================  -*- lexical-binding: t; -*-
;;; init.el Base Emacs Configuration
;;; Greg Silverstein
;;; ====================================================================================
;;; This emacs configuration is deisgned to work on both android phone and
;;; on my desktop / laptop.
;;; This code is broken up into items done regardless and then conditional sections
;;; which execute only based on the appropriate enviornment.
;;;
;;; My configuration is set up like a small tree based upon OS I work on android,
;;; Macos and Linux with near equal focus and so each OS has a section. As parts get
;;; too big I extract them to my lisp directory so you'll see lots of stuff extracted
;;; there. If any extracted component gets really refined my intent is to push it up
;;; as a package to share. As such you're going to see a ton of (load xyz) in my config.
;;; ====================================================================================

;;; ====================================================================================
;;; Universal Setup
(defun greg/universal-setup-items ()
  "This set of configuration happens regardless of what OS we're on"
  (progn

    ;; Get a server running 
    (require 'server)
    (unless (server-running-p) (progn (setq server-name "gregs-emacs") (server-start)))
    
    ;; Load my custom interactive functions
    (load (expand-file-name "lisp/greg-interactive-functions.el" user-emacs-directory))

    ;; Configure and install packages the are used on all OS's
    (load (expand-file-name "lisp/install-universal-packages.el" user-emacs-directory))

    ;; Run settings related to built in emacs UI elements
    (load (expand-file-name "lisp/default-ui-components.el" user-emacs-directory))

    ;; Org Specific Settings
    (load (expand-file-name "lisp/org-mode-tweaks.el" user-emacs-directory))

    ;; Blogging Setup
    (load (expand-file-name "lisp/org-blog-publish.el" user-emacs-directory))

    ;; Load SSH agent env so Magit can authenticate over SSH
    ;; Reads ~/.ssh/agent.env (written by the bash_profile singleton)
    (let ((agent-env (expand-file-name "~/.ssh/agent.env")))
      (when (file-exists-p agent-env)
        (with-temp-buffer
          (insert-file-contents agent-env)
          (goto-char (point-min))
          (while (re-search-forward "^\\(SSH_[A-Z_]+\\)=\\([^;]+\\)" nil t)
            (setenv (match-string 1) (match-string 2))))))
  
    ;; Default Settings Changes
    (setq make-backup-files nil)
    (setq auto-save-default nil)
    (setq create-lockfiles nil)
    (setq ring-bell-function 'ignore)
    (global-auto-revert-mode 1)
    (setq auto-revert-verbose nil)
    (add-hook 'org-mode-hook 'org-indent-mode)
    (add-hook 'org-mode-hook #'visual-line-mode)
    ))
;;; End Universal Setup
;;; ====================================================================================



;;; ====================================================================================
;;; Desktop Setup (called by both macOS and Linux)
;;; What the desktop / laptop machines share beyond the universal setup: vterm
;;; and the TypeScript / JS / Python modes. The macOS and Linux
;;; functions below only set the font (and, on Linux, the Claude Code shell)
;;; and then call this, so the two can't drift apart.
;;; ====================================================================================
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

    ;; Add Termux To Path
    (push "/data/data/com.termux/files/usr/bin" exec-path)
    (setenv "PATH" (format "%s:%s" "/data/data/com.termux/files/usr/bin"
			   (getenv "PATH")))

    ;; Android Specific Visuals
    (set-face-attribute 'default nil :family "Comic Mono" :height 160)
    (set-mobile-size)
    
    (global-set-key (kbd "<volume-up>") 'scroll-down-command)
    (global-set-key (kbd "<volume-down>") 'scroll-up-command)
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
	   typescript-mode vertico vterm))
 '(package-vc-selected-packages
   '((material-pbm-icons :vc-backend Git :url
			 "https://github.com/bohonghuang/material-pbm-icons"))))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 )
