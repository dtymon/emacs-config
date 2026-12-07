;; -*- lexical-binding: t -*-

(defun dtymon::default-font-size ()
  "Return the default font size for the current monitor resolution."
  (let* ((width (dtymon::monitor-width))
         (height (dtymon::monitor-height))
         (res (format "%dx%d" width height))
         (resolution-sizes '(("3840x1620" . 180)
                             ("2560x1080" . 120)
                             ("1920x1080" . 120)))
         (width-sizes '((3840 . 200)
                        (3440 . 160)
                        (3008 . 140)
                        (2560 . 150)
                        (1920 . 150)
                        (1800 . 140)
                        (1710 . 140))))
    (or (cdr (assoc res resolution-sizes))
        (cdr (assoc width width-sizes))
        180)))

(defgroup dtymon-appearance nil
  "Variables used to set the appearance of Emacs."
  :group 'tools)

;;(defcustom dtymon::theme 'solarized-dtymon
;;(defcustom dtymon::theme 'ef-night
(defcustom dtymon::theme 'modus-vivendi
  "The default theme to use."
  :group 'dtymon-appearance
  :type 'symbol)

;;(defcustom dtymon::font-family "M Plus Code Latin 60"
(defcustom dtymon::font-family "M+CodeLat60 Nerd Font Mono"
  "The default font family to use."
  :group 'dtymon-appearance
  :type 'string)
;; (defcustom dtymon::font-family "Monaco"
;;   "The default font family to use."
;;   :group 'dtymon-appearance
;;   :type 'string)
;; (defcustom dtymon::font-family "Ubuntu Mono"
;;   "The default font family to use."
;;   :group 'dtymon-appearance
;;   :type 'string)

(defcustom dtymon::font-size (dtymon::default-font-size)
  "The default font size to use."
  :group 'dtymon-appearance
  :type 'number)

(defcustom dtymon::frame-width-factor 0.9
  "The percentage of monitor width for frames."
  :group 'dtymon-appearance
  :type 'float)

(defcustom dtymon::frame-height-factor 0.85
  "The percentage of monitor height for frames."
  :group 'dtymon-appearance
  :type 'float)

(defcustom dtymon::reposition-initial-frame nil
  "If true, then reposition the initial frame."
  :group 'dtymon-appearance
  :type 'number)

(defcustom dtymon::frame-top 0
  "The vertical positioning of the frame's geometry."
  :group 'dtymon-appearance
  :type 'number)

(defcustom dtymon::frame-left -1
  "The horizontal positioning of the frame's geometry."
  :group 'dtymon-appearance
  :type 'number)

(defun dtymon::initial-frame-width-pixels ()
  "The width to use for new frames in pixels"
  (min 1600 (round (* dtymon::frame-width-factor (dtymon::monitor-width)))))

(defun dtymon::initial-frame-height-pixels ()
  "The height to use for new frames in pixels"
  (min 800 (round (* dtymon::frame-height-factor (dtymon::monitor-height)))))

(when window-system
  ;; Set some basic appearance configuration
  (setq
   frame-title-format          "%b"
   focus-follows-mouse         'auto-raise
   mouse-autoselect-window     nil

   ;; Allow pasting selection outside of Emacs
   select-enable-clipboard t

   ;; When pasting with the mouse, paste at the current point not at the mouse
   ;; location.
   mouse-yank-at-point t
   )

  ;; Change the default font for Korean to get a TTF font instead of a bitmap
  (set-fontset-font t 'hangul (font-spec :name "NanumGothic"))
  (set-fontset-font t 'cyrillic (font-spec :name "Droid Sans Mono"))

  ;; This turns off bi-directional font stuff but is supposed to make handling
  ;; of things like long lines faster.
  (setq
   bidi-inhibit-bpa         t
   bidi-paragraph-direction 'left-to-right
   )
  (setq-default
   bidi-inhibit-bpa t
   bidi-paragraph-direction 'left-to-right
   )

  ;; Ensure the base font family can be found
  (unless (find-font (font-spec :family dtymon::font-family))
    (display-warning 'dtymon-appearance
                     (format "Font family not found: %s" dtymon::font-family)))

  ;; Set the default font
  (set-face-attribute 'default nil :family dtymon::font-family :height dtymon::font-size)
  (set-face-attribute 'fixed-pitch nil :family dtymon::font-family :height dtymon::font-size)
  (set-face-attribute 'fixed-pitch-serif nil :family dtymon::font-family :height dtymon::font-size)

  ;; Modus vivendi overrides
  (add-to-list 'load-path (expand-file-name "modus-themes" site-lisp-dir))
  (require 'modus-themes)
  (setq modus-themes-common-palette-overrides
        '(
          ;; (fg-main "#e0e0e0")
          (bg-main "#090c21")
          (comment "#507090")
          )
        )

  ;; Load the theme
  (load-theme dtymon::theme :no-confirm)

  ;; Set a red solid non-blinking cursor
  (set-face-background 'cursor "red")
  (blink-cursor-mode -1)

  ;; Set the fill colour indicator background
  (set-face-foreground 'fill-column-indicator "#884444")
  (set-face-background 'fill-column-indicator "#884444")

  (dolist (var '(default-frame-alist initial-frame-alist))
    ;; Set the desired location for frames
    (when dtymon::reposition-initial-frame
      (add-to-list var (cons 'top dtymon::frame-top))
      (add-to-list var (cons 'left dtymon::frame-left))
      )

    ;; Set the dimensions of frames based on the factor configured
    (add-to-list var (cons 'width (cons 'text-pixels (dtymon::initial-frame-width-pixels))))
    (add-to-list var (cons 'height (cons 'text-pixels (dtymon::initial-frame-height-pixels))))

    ;; Set the cursor colour in all frames. This doesn't seem to work for some
    ;; reason so setting it via the hook below.
    (add-to-list var (cons 'cursor-color "red"))
    )

  ;; Replace the title bar with something more within our control
  (dolist (var '(default-frame-alist initial-frame-alist))
    (add-to-list var (cons 'undecorated t))
    )
  (setq-default header-line-format '("  " mode-line-buffer-identification))

  ;; And use smoother resizing
  (setq frame-resize-pixelwise t)

  ;; This seems to be the only way to get a red cursor in new frames
  (defun dtymon::configure-new-frame (frame)
    (set-frame-parameter frame 'cursor-color "red")
    (set-frame-size frame (dtymon::initial-frame-width-pixels) (dtymon::initial-frame-height-pixels) t)
    )
  (add-hook 'after-make-frame-functions #'dtymon::configure-new-frame)
)

;; Highlight current line in text
(add-hook 'text-mode-hook #'hl-line-mode)
(add-hook 'ibuffer-mode-hook #'hl-line-mode)
(setq
 ;; Do not shrink the width of the line numbers column as its really distracting
 ;; and compute the width required for line numbers upfront.
 display-line-numbers-grow-only t
 display-line-numbers-width-start t
 )
(global-display-line-numbers-mode)

;; Highlight matching parentheses when the point is on them.
(show-paren-mode 1)

;; This is really important otherwise the right-aligned messages displayed by
;; lsp-ui-sideline cause a line wrap.
;;
;; https://github.com/emacs-lsp/lsp-ui/issues/285
(fringe-mode '(16 . 0))

;; Hide some minor modes from the mode line
(setq mode-line-collapse-minor-modes '(prettier-mode projectile-mode yas-minor-mode))

(provide 'setup-appearance)

;;; setup-appearance.el ends here
