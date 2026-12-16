;;; fringe-symbols-settings.el --- Central registry of fringe-bitmap indicators -*- lexical-binding: t; -*-

;;; Commentary:
;; Single source of truth for fringe-bitmap glyphs shared across diagnostic
;; backends (flycheck, flymake) and -- eventually -- other fringe users
;; (git/vc, debugger breakpoints, ...).  Each entry owns its pixel pattern
;; plus the semantic face it should render with (from themes/exmodus-faces.el);
;; callers only ever ask for a key such as `diagnostics-error'.
;;
;; Usage:
;;   (my-fringe/bitmap 'diagnostics-error)  => the `define-fringe-bitmap' symbol
;;   (my-fringe/face   'diagnostics-error)  => `diagnostics/fringe-error'

;;; Code:

(require 'cl-lib)

(cl-defstruct (my-fringe (:constructor my-fringe-create))
  "A single fringe-bitmap indicator.
BITS/HEIGHT/WIDTH/ALIGN are passed straight through to `define-fringe-bitmap'.
FACE is the semantic face (defined in exmodus-faces.el) meant to paint it.
SYMBOL is filled in by `my-fringe/bitmap' the first time it's requested."
  bits height width align face (symbol nil))

(defvar my-fringes/diag-bitmap
  (vector #b0000011111100000))

(defvar my-fringes
  `((diagnostics-error
     . ,(my-fringe-create :bits my-fringes/diag-bitmap
                          :height nil :width 16 :align '(top t)
                          :face 'diagnostics/fringe-error))
    (diagnostics-warning
     . ,(my-fringe-create :bits my-fringes/diag-bitmap
                          :height nil :width 16 :align '(top t)
                          :face 'diagnostics/fringe-warn))
    (diagnostics-info
     . ,(my-fringe-create :bits my-fringes/diag-bitmap
                          :height nil :width 16 :align '(top t)
                          :face 'diagnostics/fringe-info))
    (gptel-context
     . ,(my-fringe-create :bits my-fringes/diag-bitmap
                          :height nil :width 16 :align '(top t)
                          :face 'gptel/context-fringe-face)))
  "Alist of KEY -> `my-fringe' definitions.
Diagnostic severities are named uniformly as `diagnostics-error',
`diagnostics-warning' and `diagnostics-info', shared by both the flycheck
and flymake backends so switching between them doesn't require redrawing
or re-registering the fringe glyphs.

`gptel-context' is used by `gptel-setup' to mark buffer regions added as
gptel context, on the right fringe, instead of a background tint.")

(defun my-fringe/entry (key)
  "Return the `my-fringe' struct stored under KEY in `my-fringes'."
  (or (alist-get key my-fringes)
      (error "No fringe indicator registered for `%s'" key)))

(defun my-fringe/bitmap (key)
  "Return the `define-fringe-bitmap' symbol for KEY, defining it on first use."
  (let ((entry (my-fringe/entry key)))
    (or (my-fringe-symbol entry)
        (let ((symbol (intern (format "my-fringe/%s" key))))
          (define-fringe-bitmap symbol
            (my-fringe-bits entry) (my-fringe-height entry)
            (my-fringe-width entry) (my-fringe-align entry))
          (setf (my-fringe-symbol entry) symbol)))))

(defun my-fringe/face (key)
  "Return the semantic face symbol for KEY."
  (my-fringe-face (my-fringe/entry key)))

(provide 'fringe-symbols-settings)
;;; fringe-symbols-settings.el ends here
