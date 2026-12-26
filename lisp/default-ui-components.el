;;; ====================================================================================  -*- lexical-binding: t; -*-
;;; default-ui-components.el
;;; Greg Silverstein
;;; ====================================================================================
;;; This file contains configurations that alter default UI components in emacs like
;;; the menu and tool bars.
;;; ====================================================================================
(provide 'default-ui-components)
(message "Loading Default UI Components Config")

;; Line numbers and column numbers on by default
(column-number-mode)
(global-display-line-numbers-mode 1)

;; Helper to turn off line numbers as I desire
(defun greg/disable_line_numbers ()
  "Disable `display-line-numbers-mode' in the current buffer."
  (interactive)
  (display-line-numbers-mode -1))

;; These modes I don't like line numbers in
(add-hook 'vterm-mode-hook #'greg/disable_line_numbers)
(add-hook 'eshell-mode-hook #'greg/disable_line_numbers)
(add-hook 'eat-mode-hook #'greg/disable_line_numbers)
(add-hook 'eww-mode-hook #'greg/disable_line_numbers)
(add-hook 'eww-mode-hook #'greg/disable_line_numbers)

;; Visual Settings I turned on beause I prefer them in EWW
(setq shr-fill-text nil)
(add-hook 'eww-mode-hook #'visual-line-mode)

;; This section configures the tool bar and menu bar to be on while the tool bar is at the bottom
;; Modifier bar is by default off in emacs but this sets it to off explicitly in case that changes
;; I tried that on android and did not like it
(menu-bar-mode 1)
(tool-bar-mode 1)
(scroll-bar-mode 1)
(modifier-bar-mode -1)          
(menu-bar-set-tool-bar-position `bottom)

;; Shorten words in menu bar
;; On android there is limited space
;; This let's me see most menus on a phone screen
(define-key global-map [menu-bar options]
  (cons "Opt" (lookup-key global-map [menu-bar options])))
(define-key global-map [menu-bar buffer]
	    (cons "Buf" (lookup-key global-map [menu-bar buffer])))

(with-eval-after-load 'elisp-mode
  (when-let* ((menu (lookup-key emacs-lisp-mode-map [menu-bar emacs-lisp])))
    (define-key emacs-lisp-mode-map [menu-bar emacs-lisp]
		(cons "Elisp" menu))))


;; Custom modeline. This mirrors the stock Emacs format but with two
;; Hides VC Mode and Minor Modes to save space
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


;; This section contains my custom toolbar modifications. I've made it cross platform for now, 
;; it used to be for android only.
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
