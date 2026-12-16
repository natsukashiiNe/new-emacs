;;; my-eldoc-pop.el --- Smart eldoc popup at the top of the frame -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "29.1") (posframe "1.4"))

;;; Commentary:
;;
;; One popup for every eldoc source: lsp-mode (hover + signatureHelp),
;; Emacs Lisp, CIDER, sly-autodoc, geiser, ...  Replaces
;; `lsp-signature-settings.el' and eldoc-box.
;;
;; Pipeline:
;;
;;   eldoc (all sources, composed)  ->  `my-eldoc-pop-display'
;;     1. LAYOUT  : clean + wrap the text ourselves to a width clamped to
;;                  [min-width, max-width]; the frame is at most
;;                  max-height lines, the rest is scrollable (or cut with
;;                  a "+N lines" indicator, see `my-eldoc-pop-overflow').
;;                  Size is now known exactly in columns/lines BEFORE
;;                  anything is shown.
;;     2. PLACE   : try slots in `my-eldoc-pop-slots' order (default: top
;;                  of the frame, else right above the last mode line).
;;                  A slot is legal when it stays between the top/bottom
;;                  margins, lies ENTIRELY above (or below) the cursor
;;                  line plus its context lines (or the corfu band while
;;                  inserting), and does not intersect any other visible
;;                  child frame (corfu, lsp-ui-doc ...).
;;     3. SHOW    : posframe; the poshandler re-runs PLACE with the real
;;                  pixel size, so the estimate is only a pre-check.
;;     4. FALLBACK: nothing fits -> echo area (or forced top / nothing).
;;
;; Mouse: the popup can be hovered, scrolled with the wheel and
;; drag-selected (the selection is copied to the kill ring).  While the
;; pointer is inside and the last input was a mouse event, the popup is
;; frozen; it catches up once the pointer leaves.
;;
;; Hiding is done with an unconditional unmap plus a verification timer:
;; posframe's own hide is a no-op while X has not yet confirmed a map,
;; which used to leave a stale frame on screen.  `my-eldoc-pop-reset'
;; deletes the frame if anything ever gets stuck anyway.
;;
;; lsp-mode: signatureHelp is fed into eldoc by
;; `my-eldoc-pop--lsp-signature-function'; lsp's own signature UI is
;; switched off.  Overloads are cycled with M-n / M-p (keys are only
;; active while a multi-signature popup is shown, otherwise they fall
;; through to whatever else is bound).
;;
;; Usage:
;;   (use-package my-eldoc-pop
;;     :ensure nil
;;     :after posframe
;;     :config (my-eldoc-pop-mode 1))
;;
;; and REMOVE (require 'lsp-signature-settings) from lsp-setup.el.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'eldoc)
(require 'posframe)

;; lsp-mode is optional and loaded lazily.
(declare-function lsp-feature? "lsp-mode")
(declare-function lsp-request-async "lsp-mode")
(declare-function lsp--text-document-position-params "lsp-mode")
(declare-function lsp--signature->message "lsp-mode")
(declare-function lsp:signature-help-signatures "lsp-protocol")
(declare-function lsp:signature-help-active-signature? "lsp-protocol")
(declare-function lsp:signature-information-label "lsp-protocol")
(defvar lsp-mode)
(defvar lsp-signature-auto-activate)
;; Must be special here: we let-bind it around `lsp--signature->message'.
(defvar lsp--signature-last-index)
(defvar corfu-count)

;; =============================================================================
;; CUSTOMIZATION
;; =============================================================================

(defgroup my-eldoc-pop nil
  "Eldoc documentation popup with collision-aware placement."
  :group 'eldoc
  :prefix "my-eldoc-pop-")

;; -- Size ---------------------------------------------------------------------

(defcustom my-eldoc-pop-min-width 30
  "Minimum popup width, padding included.
An integer is a number of columns, a float a fraction of the frame
width.  Short docs are padded up to this width."
  :type '(choice (natnum :tag "Columns") (float :tag "Fraction of frame")))

(defcustom my-eldoc-pop-max-width 80
  "Maximum popup width, padding included.
An integer is a number of columns, a float a fraction of the frame
width.  Longer lines are word-wrapped to this width."
  :type '(choice (natnum :tag "Columns") (float :tag "Fraction of frame")))

(defcustom my-eldoc-pop-min-height 1
  "Minimum popup height in lines (integer) or fraction of frame (float)."
  :type '(choice (natnum :tag "Lines") (float :tag "Fraction of frame")))

(defcustom my-eldoc-pop-max-height 5
  "Maximum popup height in lines (integer) or fraction of frame (float).
Content beyond it is cut and replaced by `my-eldoc-pop-truncation-format'."
  :type '(choice (natnum :tag "Lines") (float :tag "Fraction of frame")))

(defcustom my-eldoc-pop-separator ?─
  "Character used to draw a line between docs of different sources.
nil means an empty line."
  :type '(choice (const :tag "Empty line" nil) character))

(defcustom my-eldoc-pop-overflow 'scroll
  "What to do with content taller than `my-eldoc-pop-max-height'.
`scroll' -- keep everything; the popup is max-height tall and scrolls
            (mouse wheel, `my-eldoc-pop-scroll-up' / `-scroll-down').
`cut'    -- cut it, the last line being `my-eldoc-pop-truncation-format'."
  :type '(choice (const scroll) (const cut)))

(defcustom my-eldoc-pop-truncation-format "… +%d more lines (M-x eldoc-doc-buffer)"
  "Format of the last line when content exceeds the maximum height.
Receives the number of hidden lines.  Used when `my-eldoc-pop-overflow'
is `cut'."
  :type 'string)

(defcustom my-eldoc-pop-show-thing t
  "When non-nil, prefix docs with their :thing (\"name: doc\") like eldoc."
  :type 'boolean)

;; -- Frame appearance ---------------------------------------------------------
;; Colors are faces (theme-aware), see the Faces section below:
;;   background / text  -> `my-eldoc-pop-face'        (:background :foreground)
;;   border             -> `my-eldoc-pop-border-face' (:foreground)
;;   separator, "+N"    -> `my-eldoc-pop-separator-face', `-truncation-face'

(defcustom my-eldoc-pop-border-width 5
  "Popup border width in pixels.  0 means no border."
  :type 'natnum)

(defcustom my-eldoc-pop-padding 2
  "Blank columns added on the left and right of the text.
Counted in `my-eldoc-pop-min-width' / `my-eldoc-pop-max-width'."
  :type 'natnum)

(defcustom my-eldoc-pop-padding-lines 0
  "Blank lines added above and below the text.
Counted in `my-eldoc-pop-min-height' / `my-eldoc-pop-max-height'."
  :type 'natnum)

(defcustom my-eldoc-pop-font nil
  "Font of the popup (a font name string), or nil for the default font.
With a font of a different size the pre-placement check is approximate;
the final position is still computed from the real frame size."
  :type '(choice (const :tag "Default" nil) string))

(defcustom my-eldoc-pop-frame-parameters '((left-fringe . 0) (right-fringe .  0))
  "Extra frame parameters for the popup child frame.
Passed to posframe as OVERRIDE-PARAMETERS, e.g.
  ((alpha-background . 90) (undecorated . t))"
  :type '(alist :key-type symbol :value-type sexp))

;; -- Placement ----------------------------------------------------------------

(defcustom my-eldoc-pop-slots '(top bottom)
  "Candidate positions, tried in order; the first free one wins.
top    -- `my-eldoc-pop-top-margin' below `my-eldoc-pop-top-anchor'.
above  -- right above the cursor's context lines.
below  -- right below the cursor's context lines / completion band.
bottom -- `my-eldoc-pop-bottom-margin' above the last mode line.
`top' and `above' are only legal when the whole popup ends above the
cursor (minus `my-eldoc-pop-context-above'); `below' and `bottom' only
when it starts below it (plus `my-eldoc-pop-context-below')."
  :type '(repeat (choice (const top) (const above)
                         (const below) (const bottom))))

(defcustom my-eldoc-pop-top-anchor 'frame
  "What the `top' slot is measured from.
`frame'  -- top of the frame's window area (below the tab-bar).
`window' -- top of the selected window's text area."
  :type '(choice (const frame) (const window)))

(defcustom my-eldoc-pop-top-margin 1
  "Lines between the top of the window area and the popup.
The `top' slot sits exactly here; no slot may go higher.  The window
area starts below the tab-bar, so the popup always \"hangs\" below it.
Fractions are allowed, e.g. 0.5."
  :type 'number)

(defcustom my-eldoc-pop-bottom-margin 1
  "Lines between the popup and the last mode line.
The `bottom' slot sits exactly here; no slot may go lower.
Fractions are allowed, e.g. 0.5."
  :type 'number)

(defcustom my-eldoc-pop-context-above 3
  "Lines above the cursor line that stay visible.
A popup placed ABOVE the cursor must end at least this far above it;
if it cannot, the popup goes below the cursor instead."
  :type 'number)

(defcustom my-eldoc-pop-context-below 1
  "Lines below the cursor line that stay visible.
A popup placed BELOW the cursor must start at least this far below it.
While inserting, the completion band (`my-eldoc-pop-reserve-below')
is used instead when it is larger."
  :type 'number)

(defcustom my-eldoc-pop-reserve-below 'corfu
  "Lines below the cursor line kept free for completion popups.
`corfu' -- `corfu-count' + 2 when corfu is loaded, else 0.
integer -- fixed number of lines.
nil     -- reserve nothing."
  :type '(choice (const :tag "From corfu-count" corfu)
                 (natnum :tag "Lines")
                 (const :tag "None" nil)))

(defcustom my-eldoc-pop-reserve-when #'my-eldoc-pop-insert-state-p
  "Predicate deciding whether the completion band is reserved now.
The default reserves it only outside evil normal/visual/motion state,
since completion popups only appear while inserting."
  :type '(choice (const :tag "Only while inserting" my-eldoc-pop-insert-state-p)
                 (const :tag "Always" always)
                 function))

(defcustom my-eldoc-pop-horizontal 'frame-center
  "Horizontal alignment of the popup.
`frame-center'  -- centered in the frame.
`window-center' -- centered over the selected window.
`cursor'        -- left edge at the cursor column (clamped)."
  :type '(choice (const frame-center) (const window-center) (const cursor)))

(defcustom my-eldoc-pop-gap 4
  "Pixels between the popup and the zone it avoids."
  :type 'natnum)

(defcustom my-eldoc-pop-fallback 'echo-area
  "What to do when no slot is free.
`echo-area' -- show the docs in the echo area.
`top'       -- show in the `top' slot anyway (may cover things).
nil         -- show nothing."
  :type '(choice (const echo-area) (const top) (const :tag "Nothing" nil)))

;; -- Behaviour ----------------------------------------------------------------

(defcustom my-eldoc-pop-hide-during-completion nil
  "When non-nil, hide the popup while `completion-in-region-mode' is on.
When nil the popup is re-placed around the completion popup instead."
  :type 'boolean)

(defcustom my-eldoc-pop-hide-commands '(keyboard-quit)
  "Commands that hide the popup."
  :type '(repeat function))

(defcustom my-eldoc-pop-set-strategy t
  "When non-nil, use `eldoc-documentation-compose' while the mode is on.
It waits for every source and displays once, so the popup does not jump
as asynchronous answers (LSP) arrive one by one."
  :type 'boolean)

(defcustom my-eldoc-pop-verify-delay 0.15
  "Seconds after a hide to check that the popup really disappeared."
  :type 'number)

(defcustom my-eldoc-pop-debug nil
  "When non-nil, log show/hide events to the \" *my-eldoc-pop-log*\" buffer."
  :type 'boolean)

(defcustom my-eldoc-pop-register-evil-commands t
  "When non-nil, make eldoc react to `evil-*' motions.
Without it eldoc does not refresh after normal-state movement and a
stale popup may stay on screen."
  :type 'boolean)

;; -- LSP ----------------------------------------------------------------------

(defcustom my-eldoc-pop-lsp-signature t
  "When non-nil, feed lsp-mode signatureHelp into eldoc.
lsp-mode's own signature display (`lsp-signature-auto-activate') is
turned off while the mode is on and restored afterwards."
  :type 'boolean)

(defvar my-eldoc-pop-lsp-cycle-mode-map (make-sparse-keymap)
  "Keymap of `my-eldoc-pop-lsp-cycle-mode'.  Built from the key options.")

(defun my-eldoc-pop--set-key-option (symbol value)
  "Setter for key options: set SYMBOL to VALUE and rebuild the keymap."
  (set-default symbol value)
  (when (fboundp 'my-eldoc-pop--rebuild-cycle-map)
    (my-eldoc-pop--rebuild-cycle-map)))

(defcustom my-eldoc-pop-lsp-next-key "M-n"
  "Key (`key-valid-p' syntax) showing the next LSP signature overload."
  :type '(choice key (const :tag "None" nil))
  :set #'my-eldoc-pop--set-key-option)

(defcustom my-eldoc-pop-lsp-prev-key "M-p"
  "Key (`key-valid-p' syntax) showing the previous LSP signature overload."
  :type '(choice key (const :tag "None" nil))
  :set #'my-eldoc-pop--set-key-option)

;; -- Faces --------------------------------------------------------------------

(defface my-eldoc-pop-face '((t :inherit default))
  "Popup background and foreground.")

(defface my-eldoc-pop-border-face '((t :inherit shadow))
  "Its foreground is used as the popup border color.")

(defface my-eldoc-pop-thing-face '((t :inherit font-lock-function-name-face))
  "Face of the :thing prefix when the source did not supply one.")

(defface my-eldoc-pop-separator-face '((t :inherit shadow))
  "Face of the separator line between sources.")

(defface my-eldoc-pop-truncation-face '((t :inherit shadow :slant italic))
  "Face of the \"+N more lines\" indicator.")

;; =============================================================================
;; STATE
;; =============================================================================

(defconst my-eldoc-pop--buffer " *my-eldoc-pop*"
  "Name of the posframe buffer.")

(defvar my-eldoc-pop--last nil
  "Plist of the last shown docs: :docs :interactive :window :buffer.")

(defvar my-eldoc-pop--timer nil
  "Pending re-display timer.")

(defvar my-eldoc-pop--tick 0
  "Counter that defeats posframe's poshandler cache.")

(defvar my-eldoc-pop--saved nil
  "Values overridden by the mode, restored on disable.")

(defvar my-eldoc-pop--shown nil
  "Non-nil when we believe the popup is on screen.")

(defvar my-eldoc-pop--shown-key nil
  "(TEXT COLS ROWS X Y) of what is on screen; equal key -> no re-show.")

(defvar my-eldoc-pop--verify-timer nil
  "Pending post-hide verification timer.")

(defvar my-eldoc-pop--catchup-timer nil
  "Timer redisplaying the popup once the user stops interacting with it.")

(defvar my-eldoc-pop--layout-cache nil
  "((DOCS FRAME-COLS FRAME-ROWS OVERFLOW) . LAYOUT) of the last layout.")

(defun my-eldoc-pop--log (tag &rest args)
  "Log TAG and ARGS when `my-eldoc-pop-debug' is on."
  (when my-eldoc-pop-debug
    (with-current-buffer (get-buffer-create " *my-eldoc-pop-log*")
      (goto-char (point-max))
      (insert (format "%s %-12s cmd=%S ev=%S sel=%S %s\n"
                      (format-time-string "%T.%3N")
                      tag this-command last-input-event (selected-frame)
                      (mapconcat (lambda (a) (format "%S" a)) args " "))))))

(defvar my-eldoc-pop-mode)              ; defined at the end of the file

;; =============================================================================
;; TEXT LAYOUT
;; =============================================================================

(defun my-eldoc-pop--resolve (value total)
  "VALUE as an absolute number: integers as-is, floats times TOTAL."
  (cond ((floatp value) (max 1 (floor (* value total))))
        ((integerp value) value)
        (t total)))

(defun my-eldoc-pop--strip-invisible (string)
  "STRING without characters that have a non-nil `invisible' property.
lsp-mode renders markdown with hidden markup; it must not count in the
width computation."
  (let ((pos 0) (len (length string)) parts)
    (while (< pos len)
      (let ((next (next-single-property-change pos 'invisible string len)))
        (unless (get-text-property pos 'invisible string)
          (push (substring string pos next) parts))
        (setq pos next)))
    (apply #'concat (nreverse parts))))

(defun my-eldoc-pop--clean (string)
  "Normalize STRING for layout, keeping its faces."
  (let* ((s (my-eldoc-pop--strip-invisible string))
         (s (replace-regexp-in-string "\t" (make-string tab-width ?\s) s t t))
         (s (replace-regexp-in-string "[\f\r]" "" s t t)))
    (string-trim s "\n+" "[ \t\n]+")))

(defun my-eldoc-pop--format-doc (doc)
  "Turn one eldoc DOC (STRING . PLIST) into a string."
  (let* ((string (car doc))
         (plist (cdr doc))
         (thing (plist-get plist :thing))
         (face (plist-get plist :face)))
    (if (and thing my-eldoc-pop-show-thing)
        (concat (propertize (format "%s" thing)
                            'face (or face 'my-eldoc-pop-thing-face))
                ": " string)
      string)))

(defun my-eldoc-pop--wrap-line (line width)
  "Split LINE into lines at most WIDTH columns wide.
Breaks at the last space when it is not too far left, otherwise hard.
Text properties are kept."
  (let (out)
    (while (> (string-width line) width)
      (let* ((cut (max 1 (length (truncate-string-to-width line width))))
             ;; include position CUT: a space right after a full-width
             ;; word is the ideal break
             (space (cl-position ?\s line :end (min (1+ cut) (length line))
                                 :from-end t)))
        (if (and space (> space (/ width 3)))
            (progn (push (substring line 0 space) out)
                   (setq line (substring line (1+ space))))
          (push (substring line 0 cut) out)
          (setq line (substring line cut)))))
    (nreverse (cons line out))))

(defun my-eldoc-pop--separator (width)
  "Separator line WIDTH columns wide."
  (if my-eldoc-pop-separator
      (propertize (make-string width my-eldoc-pop-separator)
                  'face 'my-eldoc-pop-separator-face)
    ""))

(defun my-eldoc-pop--wrap-blocks (blocks width)
  "Wrap every block in BLOCKS to WIDTH; return the list of lines."
  (let (lines (first t))
    (dolist (block blocks)
      (unless first (push (my-eldoc-pop--separator width) lines))
      (setq first nil)
      (dolist (line (split-string block "\n"))
        (dolist (wrapped (my-eldoc-pop--wrap-line line width))
          (push wrapped lines))))
    (nreverse lines)))

(defun my-eldoc-pop--truncate (lines max-h width)
  "Cut LINES to MAX-H lines, the last one saying how many were hidden."
  (let ((n (length lines)))
    (if (or (<= n max-h) (< max-h 2))
        (seq-take lines max-h)
      (let ((keep (1- max-h)))
        (append (seq-take lines keep)
                (list (truncate-string-to-width
                       (propertize (format my-eldoc-pop-truncation-format
                                           (- n keep))
                                   'face 'my-eldoc-pop-truncation-face)
                       width)))))))

(defun my-eldoc-pop--layout (docs)
  "Memoized `my-eldoc-pop--layout-1' of DOCS.
Scroll / resize timers re-display the same docs over and over."
  (let ((key (list docs (frame-width) (frame-height) my-eldoc-pop-overflow))
        (cached (car my-eldoc-pop--layout-cache)))
    (if (and cached
             (eq (car cached) docs)          ; docs: identity, not content
             (equal (cdr cached) (cdr key)))
        (cdr my-eldoc-pop--layout-cache)
      (let ((layout (my-eldoc-pop--layout-1 docs)))
        (setq my-eldoc-pop--layout-cache (cons key layout))
        layout))))

(defun my-eldoc-pop--layout-1 (docs)
  "Lay DOCS out.  Return (TEXT COLUMNS LINES), or nil if DOCS are empty.
COLUMNS and LINES are the exact visible popup size, padding included.
With `my-eldoc-pop-overflow' `scroll' TEXT may have more lines."
  (let* ((cols (frame-width))
         (rows (frame-height))
         (pad my-eldoc-pop-padding)
         (vpad my-eldoc-pop-padding-lines)
         (max-w (max 1 (- (my-eldoc-pop--resolve my-eldoc-pop-max-width cols)
                          (* 2 pad))))
         (min-w (min max-w
                     (max 1 (- (my-eldoc-pop--resolve my-eldoc-pop-min-width cols)
                               (* 2 pad)))))
         (max-h (max 1 (- (my-eldoc-pop--resolve my-eldoc-pop-max-height rows)
                          (* 2 vpad))))
         (min-h (min max-h
                     (max 1 (- (my-eldoc-pop--resolve my-eldoc-pop-min-height rows)
                               (* 2 vpad)))))
         (blocks (seq-remove #'string-empty-p
                             (mapcar (lambda (doc)
                                       (my-eldoc-pop--clean
                                        (my-eldoc-pop--format-doc doc)))
                                     docs))))
    (when blocks
      (let* ((natural (cl-loop for block in blocks
                               maximize (cl-loop for line in (split-string block "\n")
                                                 maximize (string-width line))))
             (width (max min-w (min max-w natural)))
             (wrapped (my-eldoc-pop--wrap-blocks blocks width))
             (lines (if (eq my-eldoc-pop-overflow 'cut)
                        (my-eldoc-pop--truncate wrapped max-h width)
                      wrapped))
             (padding (make-string pad ?\s))
             (blank (make-list vpad "")))
        (list (mapconcat (lambda (line) (concat padding line))
                         (append blank lines blank) "\n")
              (+ width (* 2 pad))
              (+ (max min-h (min max-h (length lines))) (* 2 vpad)))))))

;; =============================================================================
;; GEOMETRY
;; =============================================================================
;; Every rectangle is (X Y W H) in pixels relative to the parent frame's
;; native origin -- the coordinate system of window edges and of child
;; frame positions alike.

(defun my-eldoc-pop--intersect-p (a b)
  "Non-nil when rectangles A and B overlap."
  (pcase-let ((`(,ax ,ay ,aw ,ah) a)
              (`(,bx ,by ,bw ,bh) b))
    (and (< ax (+ bx bw)) (< bx (+ ax aw))
         (< ay (+ by bh)) (< by (+ ay ah)))))

(defun my-eldoc-pop--own-frame-p (frame)
  "Non-nil when FRAME is the popup itself."
  (let ((window (frame-root-window frame)))
    (and (window-live-p window)
         (equal (buffer-name (window-buffer window)) my-eldoc-pop--buffer))))

(defun my-eldoc-pop--child-frame-rects (parent)
  "Rectangles of all visible child frames of PARENT except the popup.
Covers corfu, corfu-popupinfo, lsp-ui-doc, vertico-posframe, ... without
knowing about any of them."
  (cl-loop for frame in (frame-list)
           when (and (eq (frame-parent frame) parent)
                     (eq (frame-visible-p frame) t)
                     (not (my-eldoc-pop--own-frame-p frame)))
           collect (pcase-let ((`(,x . ,y) (frame-position frame)))
                     (list x y (frame-pixel-width frame)
                           (frame-pixel-height frame)))))

(defun my-eldoc-pop-insert-state-p ()
  "Non-nil unless evil is active in a non-inserting state."
  (or (not (bound-and-true-p evil-local-mode))
      (memq (bound-and-true-p evil-state) '(insert emacs replace))))

(defun my-eldoc-pop--reserve-lines ()
  "Number of lines below the cursor to keep free."
  (pcase my-eldoc-pop-reserve-below
    ('corfu (if (boundp 'corfu-count) (+ corfu-count 2) 0))
    ((pred integerp) my-eldoc-pop-reserve-below)
    (_ 0)))

(defun my-eldoc-pop--bottom-mode-line-height (frame area)
  "Height of the mode line at the bottom of AREA (root window edges) in FRAME."
  (let ((window (window-at-x-y (/ (frame-pixel-width frame) 2)
                               (1- (nth 3 area)) frame)))
    (window-mode-line-height (if (window-live-p window) window nil))))

(defun my-eldoc-pop--px (lines line-height)
  "LINES (possibly fractional) in pixels."
  (round (* lines line-height)))

(defun my-eldoc-pop--context ()
  "Geometry around point in the selected window, or nil if point is hidden.
All values are pixels relative to the frame's native origin.

The two key values are cursor-relative:
  :above-max -- a popup ABOVE the cursor must end at or before it;
  :below-min -- a popup BELOW the cursor must start at or after it.
So a popup never covers the cursor line nor the context around it."
  (when-let* ((posn (posn-at-point))
              (xy (posn-x-y posn)))
    (let* ((frame (selected-frame))
           (edges (window-inside-pixel-edges))
           (left (nth 0 edges))
           (top (nth 1 edges))
           (right (nth 2 edges))
           (lh (default-line-height))
           ;; Area of all windows: below the tab-bar, above the minibuffer.
           (area (window-pixel-edges (frame-root-window frame)))
           (top-limit (+ (nth 1 area) (my-eldoc-pop--px my-eldoc-pop-top-margin lh)))
           (bottom-limit (- (nth 3 area)
                            (my-eldoc-pop--bottom-mode-line-height frame area)
                            (my-eldoc-pop--px my-eldoc-pop-bottom-margin lh)))
           (cursor-y (+ top (cdr xy)))
           (cursor-bottom (+ cursor-y lh))
           (below-lines (max my-eldoc-pop-context-below
                             (if (funcall my-eldoc-pop-reserve-when)
                                 (my-eldoc-pop--reserve-lines)
                               0))))
      (list :frame frame
            :line-height lh
            :cursor-x (+ left (car xy))
            :win-left left
            :win-right right
            :top-y (if (eq my-eldoc-pop-top-anchor 'window)
                       (max top-limit
                            (+ top (my-eldoc-pop--px my-eldoc-pop-top-margin lh)))
                     top-limit)
            :top-limit top-limit
            :bottom-limit bottom-limit
            :above-max (- cursor-y
                          (my-eldoc-pop--px my-eldoc-pop-context-above lh)
                          my-eldoc-pop-gap)
            :below-min (+ cursor-bottom
                          (my-eldoc-pop--px below-lines lh)
                          my-eldoc-pop-gap)))))

(defun my-eldoc-pop--x (ctx width frame-width)
  "X of a popup WIDTH pixels wide, per `my-eldoc-pop-horizontal'."
  (let ((x (pcase my-eldoc-pop-horizontal
             ('window-center
              (let ((l (plist-get ctx :win-left))
                    (r (plist-get ctx :win-right)))
                (+ l (/ (- r l width) 2))))
             ('cursor (plist-get ctx :cursor-x))
             (_ (/ (- frame-width width) 2)))))
    (max 0 (min x (- frame-width width)))))

(defun my-eldoc-pop--slot (slot ctx height)
  "Return (Y . SIDE) for a popup HEIGHT pixels tall in SLOT.
SIDE is `above' or `below' the cursor."
  (pcase slot
    ('top    (cons (plist-get ctx :top-y) 'above))
    ('above  (cons (- (plist-get ctx :above-max) height) 'above))
    ('below  (cons (plist-get ctx :below-min) 'below))
    ('bottom (cons (- (plist-get ctx :bottom-limit) height) 'below))))

(defun my-eldoc-pop--slot-valid-p (y side height ctx)
  "Non-nil when a popup at Y, HEIGHT tall, is legal on SIDE of the cursor."
  (and (>= y (plist-get ctx :top-limit))
       (<= (+ y height) (plist-get ctx :bottom-limit))
       (if (eq side 'above)
           (<= (+ y height) (plist-get ctx :above-max))
         (>= y (plist-get ctx :below-min)))))

(defun my-eldoc-pop--place (ctx width height frame-width)
  "Position (X . Y) of the first legal slot for a WIDTH x HEIGHT popup.
A slot is legal when it lies between the margins, entirely on its side
of the cursor (context lines included) and overlaps no other visible
child frame.  Return nil when no slot is legal."
  (let ((x (my-eldoc-pop--x ctx width frame-width))
        (obstacles (my-eldoc-pop--child-frame-rects (plist-get ctx :frame))))
    (cl-loop for slot in my-eldoc-pop-slots
             for (y . side) = (my-eldoc-pop--slot slot ctx height)
             when (and (my-eldoc-pop--slot-valid-p y side height ctx)
                       (not (cl-some (lambda (o)
                                       (my-eldoc-pop--intersect-p
                                        (list x y width height) o))
                                     obstacles)))
             return (cons x y))))

;; =============================================================================
;; DISPLAY
;; =============================================================================

;; -- Frames and visibility ----------------------------------------------------
;; `posframe-hide' only unmaps a frame whose `frame-visible-p' is already
;; t.  On X that flag is set when MapNotify arrives, so a hide right
;; after a show was silently ignored and the frame stayed on screen with
;; stale content (Emacs does not redisplay frames it thinks invisible).
;; We unmap unconditionally when we know we showed it, and verify later.

(defun my-eldoc-pop--frames ()
  "Live child frames posframe created for the popup buffer."
  (cl-loop for frame in (frame-list)
           for info = (frame-parameter frame 'posframe-buffer)
           when (and info (equal (car info) my-eldoc-pop--buffer))
           collect frame))

(defun my-eldoc-pop--unmap (frames force)
  "Make FRAMES invisible; when FORCE is nil only those reported visible."
  (dolist (frame frames)
    (when (and (frame-live-p frame) (or force (frame-visible-p frame)))
      (make-frame-invisible frame))))

(defun my-eldoc-pop--cancel-timer (symbol)
  "Cancel the timer stored in SYMBOL and set it to nil."
  (when (timerp (symbol-value symbol))
    (cancel-timer (symbol-value symbol)))
  (set symbol nil))

(defun my-eldoc-pop--delete-frames ()
  "Delete the popup frames; posframe recreates one on the next show."
  (my-eldoc-pop--log 'delete-frames)
  (when (get-buffer my-eldoc-pop--buffer)
    (posframe-delete-frame my-eldoc-pop--buffer))
  (let ((delete-frame-functions nil))
    (dolist (frame (my-eldoc-pop--frames))
      (delete-frame frame)))
  (setq my-eldoc-pop--shown nil
        my-eldoc-pop--shown-key nil))

(defun my-eldoc-pop--verify (attempt)
  "Make sure the popup is really hidden; ATTEMPT counts the retries.
The first retry unmaps again, the second deletes the frame."
  (setq my-eldoc-pop--verify-timer nil)
  (unless my-eldoc-pop--shown
    (when-let* ((visible (seq-filter #'frame-visible-p (my-eldoc-pop--frames))))
      (my-eldoc-pop--log 'verify :attempt attempt)
      (if (>= attempt 2)
          (my-eldoc-pop--delete-frames)
        (my-eldoc-pop--unmap visible t)
        (setq my-eldoc-pop--verify-timer
              (run-with-timer my-eldoc-pop-verify-delay nil
                              #'my-eldoc-pop--verify (1+ attempt)))))))

(defun my-eldoc-pop--hide-frame ()
  "Hide the popup frame, keeping `my-eldoc-pop--last'."
  (let ((was-shown my-eldoc-pop--shown)
        (frames (my-eldoc-pop--frames)))
    (when (or was-shown (cl-some #'frame-visible-p frames))
      (my-eldoc-pop--log 'hide :was-shown was-shown
                         :visible (mapcar #'frame-visible-p frames))
      (setq my-eldoc-pop--shown nil
            my-eldoc-pop--shown-key nil)
      (my-eldoc-pop--unmap frames was-shown)
      (my-eldoc-pop--cancel-timer 'my-eldoc-pop--verify-timer)
      (setq my-eldoc-pop--verify-timer
            (run-with-timer my-eldoc-pop-verify-delay nil
                            #'my-eldoc-pop--verify 1)))))

(defun my-eldoc-pop-hide ()
  "Hide the popup and forget the last docs."
  (interactive)
  (setq my-eldoc-pop--last nil)
  (my-eldoc-pop--cancel-timer 'my-eldoc-pop--catchup-timer)
  (my-eldoc-pop--hide-frame))

(defun my-eldoc-pop-reset ()
  "Delete the popup frame and forget all state.
Use it if the popup ever gets stuck; the next eldoc round recreates it."
  (interactive)
  (setq my-eldoc-pop--last nil
        my-eldoc-pop--layout-cache nil)
  (dolist (timer '(my-eldoc-pop--timer my-eldoc-pop--verify-timer
                   my-eldoc-pop--catchup-timer))
    (my-eldoc-pop--cancel-timer timer))
  (my-eldoc-pop--delete-frames))

;; -- Mouse interaction --------------------------------------------------------

(defun my-eldoc-pop--popup-context-p ()
  "Non-nil when the popup itself (or another child frame) is current.
Happens after a click in the popup, or when the window manager gives
it focus on hover; nothing should be hidden or re-shown then."
  (or (equal (buffer-name) my-eldoc-pop--buffer)
      (frame-parent (selected-frame))))

(defun my-eldoc-pop--mouse-inside-p ()
  "Non-nil when the mouse pointer is over the visible popup."
  (when-let* ((popup (seq-find (lambda (f) (eq (frame-visible-p f) t))
                               (my-eldoc-pop--frames))))
    (pcase-let ((`(,frame ,x . ,y) (mouse-pixel-position)))
      (or (eq frame popup)
          (and (eq frame (frame-parent popup)) x y
               (pcase-let ((`(,px . ,py) (frame-position popup)))
                 (my-eldoc-pop--intersect-p
                  (list x y 1 1)
                  (list px py (frame-pixel-width popup)
                        (frame-pixel-height popup)))))))))

(defun my-eldoc-pop--mouse-input-p (event)
  "Non-nil when EVENT came from the mouse or from a focus change.
Not `consp' alone: frame events like `iconify-frame' are lists too."
  (and (consp event)
       (or (memq (car event) '(switch-frame select-window focus-in
                               mouse-movement))
           (string-match-p "\\`\\(?:mouse\\|wheel\\|touch\\|pinch\\)"
                           (symbol-name (event-basic-type event))))))

(defun my-eldoc-pop--interacting-p ()
  "Non-nil while the user works on the popup with the mouse.
A pointer merely parked over the popup does not count once a keyboard
command ran, so the popup keeps following point."
  (and my-eldoc-pop--shown
       (or (my-eldoc-pop--popup-context-p)
           (and (my-eldoc-pop--mouse-input-p last-input-event)
                (my-eldoc-pop--mouse-inside-p)))))

(defun my-eldoc-pop--catchup ()
  "Redisplay the latest docs once the user stopped interacting."
  (unless (my-eldoc-pop--interacting-p)
    (my-eldoc-pop--cancel-timer 'my-eldoc-pop--catchup-timer)
    (my-eldoc-pop--redisplay)))

(defun my-eldoc-pop--defer ()
  "Postpone the redisplay until the interaction ends."
  (unless (timerp my-eldoc-pop--catchup-timer)
    (setq my-eldoc-pop--catchup-timer
          (run-with-timer 0.3 0.3 #'my-eldoc-pop--catchup))))

(defun my-eldoc-pop--init-buffer ()
  "Prepare the popup buffer for mouse use (run once by posframe)."
  ;; Drag-selecting copies: keyboard focus returns to the parent frame.
  (setq-local mouse-drag-copy-region t)
  (setq-local eldoc-documentation-functions nil)
  (when (bound-and-true-p eldoc-mode) (eldoc-mode -1))
  (setq-local scroll-margin 0))

(defun my-eldoc-pop--scroll (fn n)
  "Call scroll function FN with N in the popup window."
  (when-let* ((frame (seq-find #'frame-visible-p (my-eldoc-pop--frames)))
              (window (frame-root-window frame)))
    (with-selected-window window
      (ignore-errors (funcall fn n)))))

(defun my-eldoc-pop-scroll-up (&optional n)
  "Scroll the popup content up N lines (default 1)."
  (interactive "p")
  (my-eldoc-pop--scroll #'scroll-up (or n 1)))

(defun my-eldoc-pop-scroll-down (&optional n)
  "Scroll the popup content down N lines (default 1)."
  (interactive "p")
  (my-eldoc-pop--scroll #'scroll-down (or n 1)))

(defun my-eldoc-pop--fallback (docs interactive)
  "Show DOCS according to `my-eldoc-pop-fallback' (INTERACTIVE as in eldoc)."
  (my-eldoc-pop--hide-frame)
  (when (eq my-eldoc-pop-fallback 'echo-area)
    (eldoc-display-in-echo-area docs interactive)))

(defun my-eldoc-pop--face-color (face attribute)
  "ATTRIBUTE of FACE as a color string, or nil if unspecified."
  (let ((value (face-attribute face attribute nil t)))
    (and (stringp value) value)))

(defun my-eldoc-pop--show (docs interactive)
  "Lay out, place and show DOCS.  INTERACTIVE is passed to the fallback."
  (let ((layout (my-eldoc-pop--layout docs))
        (ctx (my-eldoc-pop--context)))
    (cond
     ((null layout) (my-eldoc-pop--hide-frame))
     ((null ctx) (my-eldoc-pop--fallback docs interactive))
     (t
      (pcase-let* ((`(,text ,cols ,rows) layout)
                   (border my-eldoc-pop-border-width)
                   (frame-width (frame-pixel-width))
                   ;; exact size: we wrapped the text ourselves
                   (est-w (+ (* cols (default-font-width)) (* 2 border)))
                   (est-h (+ (* rows (default-line-height)) (* 2 border)))
                   (est (or (my-eldoc-pop--place ctx est-w est-h frame-width)
                            (and (eq my-eldoc-pop-fallback 'top)
                                 (cons (my-eldoc-pop--x ctx est-w frame-width)
                                       (plist-get ctx :top-y))))))
        (cond
         ((not est) (my-eldoc-pop--fallback docs interactive))
         ;; Same text at the same place and still on screen: nothing to do.
         ;; Keeps scroll position and selection, and saves a posframe-show
         ;; on every scroll / resize / completion timer.
         ((and my-eldoc-pop--shown
               ;; with properties: a new active LSP parameter only
               ;; changes faces
               (equal-including-properties (car my-eldoc-pop--shown-key) text)
               (equal (cdr my-eldoc-pop--shown-key) (list cols rows est))
               (cl-some #'frame-live-p (my-eldoc-pop--frames)))
          nil)
         (t
          (my-eldoc-pop--log 'show :at est :size (list cols rows))
          (my-eldoc-pop--cancel-timer 'my-eldoc-pop--verify-timer)
          (let ((posframe-mouse-banish-function #'ignore))
           (posframe-show
           my-eldoc-pop--buffer
           :string text
           :initialize #'my-eldoc-pop--init-buffer
           :min-width cols :max-width cols
           :min-height rows :max-height rows
           :lines-truncate t
           :font my-eldoc-pop-font
           :override-parameters my-eldoc-pop-frame-parameters
           :border-width border
           :border-color (my-eldoc-pop--face-color 'my-eldoc-pop-border-face
                                                   :foreground)
           :background-color (my-eldoc-pop--face-color 'my-eldoc-pop-face
                                                       :background)
           :foreground-color (my-eldoc-pop--face-color 'my-eldoc-pop-face
                                                       :foreground)
           ;; Unique info each call: posframe caches poshandler results
           ;; by info, but other child frames may have moved meanwhile.
           :poshandler-extra-info (list :my-eldoc-pop-tick
                                        (cl-incf my-eldoc-pop--tick))
           :poshandler
           (lambda (info)
             ;; Re-place with the real pixel size; keep the estimate if
             ;; the real one no longer fits.
             (or (my-eldoc-pop--place ctx
                                      (plist-get info :posframe-width)
                                      (plist-get info :posframe-height)
                                      (plist-get info :parent-frame-width))
                 est))))
          ;; posframe only maps a frame whose `frame-visible-p' is nil;
          ;; a frame left `icon' (seen on lucid after unmapping) would
          ;; never come back.
          (dolist (frame (my-eldoc-pop--frames))
            (when (eq (frame-visible-p frame) 'icon)
              (make-frame-visible frame)))
          (setq my-eldoc-pop--shown t
                my-eldoc-pop--shown-key (list text cols rows est)))))))))

(defun my-eldoc-pop-display (docs interactive)
  "Element of `eldoc-display-functions' showing DOCS in the popup.
INTERACTIVE is non-nil when eldoc was called by the user."
  (cond
   ;; eldoc running in the popup buffer, or the popup got selected by a
   ;; click / WM focus: never react to ourselves.
   ((my-eldoc-pop--popup-context-p) nil)
   ;; The user is scrolling / selecting in the popup: freeze it, keep
   ;; the docs for when the pointer leaves.
   ((and docs (my-eldoc-pop--interacting-p)
         (eq (window-buffer (selected-window)) (current-buffer)))
    (setq my-eldoc-pop--last (list :docs docs :interactive interactive
                                   :window (selected-window)
                                   :buffer (current-buffer)))
    (my-eldoc-pop--defer))
   ((null docs) (my-eldoc-pop-hide))
   ;; Async answers may arrive while another buffer is selected.
   ((not (eq (window-buffer (selected-window)) (current-buffer))) nil)
   ((or (minibufferp) (not (display-graphic-p)) (not (posframe-workable-p)))
    (my-eldoc-pop--hide-frame)
    (eldoc-display-in-echo-area docs interactive))
   (t
    (setq my-eldoc-pop--last (list :docs docs :interactive interactive
                                   :window (selected-window)
                                   :buffer (current-buffer)))
    (if (and my-eldoc-pop-hide-during-completion
             (bound-and-true-p completion-in-region-mode))
        (my-eldoc-pop--hide-frame)
      (my-eldoc-pop--show docs interactive)))))

(defun my-eldoc-pop--redisplay ()
  "Show the last docs again (placement may have changed)."
  (setq my-eldoc-pop--timer nil)
  (when-let* ((last my-eldoc-pop--last))
    (cond
     ((my-eldoc-pop--interacting-p) (my-eldoc-pop--defer))
     ((and (eq (plist-get last :window) (selected-window))
             (eq (plist-get last :buffer) (window-buffer)))
      (my-eldoc-pop-display (plist-get last :docs)
                            (plist-get last :interactive)))
     (t (my-eldoc-pop-hide)))))

(defun my-eldoc-pop--schedule-redisplay (&rest _)
  "Redisplay once Emacs is idle, after other popups have been drawn."
  (when (and my-eldoc-pop--last (not (timerp my-eldoc-pop--timer)))
    (setq my-eldoc-pop--timer
          (run-at-time 0 nil #'my-eldoc-pop--redisplay))))

;; =============================================================================
;; HOOK HANDLERS
;; =============================================================================

(defun my-eldoc-pop--on-scroll (window _start)
  "Re-place the popup when WINDOW, the one it belongs to, scrolls."
  (when (and my-eldoc-pop--last
             (eq window (plist-get my-eldoc-pop--last :window)))
    (my-eldoc-pop--schedule-redisplay)))

(defun my-eldoc-pop--on-window-change (&rest _)
  "Hide the popup when its window or buffer is no longer selected."
  (when-let* ((last my-eldoc-pop--last)
              ((not (my-eldoc-pop--popup-context-p))))
    (unless (and (eq (selected-window) (plist-get last :window))
                 (eq (window-buffer) (plist-get last :buffer)))
      (my-eldoc-pop-hide))))

(defun my-eldoc-pop--on-completion ()
  "Hide for, or re-place around, a completion popup."
  (if (and completion-in-region-mode my-eldoc-pop-hide-during-completion)
      (my-eldoc-pop--hide-frame)
    ;; A timer runs after corfu has drawn its frame, so it is seen as an
    ;; obstacle (or, on exit, its space is free again).
    (my-eldoc-pop--schedule-redisplay)))

(defun my-eldoc-pop--post-command ()
  "Hide the popup after `my-eldoc-pop-hide-commands'."
  (when (and my-eldoc-pop--last
             (memq this-command my-eldoc-pop-hide-commands)
             (not (my-eldoc-pop--popup-context-p)))
    (my-eldoc-pop-hide)))

(defun my-eldoc-pop--register-evil ()
  "Let eldoc refresh after evil motions."
  (eldoc-add-command-completions "evil-"))

;; =============================================================================
;; LSP SIGNATURE HELP -> ELDOC
;; =============================================================================
;; The server answers signatureHelp with ALL overloads plus the one it
;; thinks is active.  We keep the whole response, render only one overload
;; (through lsp-mode's own renderer: "2/3" counter, active parameter
;; highlight, documentation), and let M-n / M-p change which one.
;;
;; The user's choice is "pinned": later answers keep it as long as the
;; overload set is the same (same labels), i.e. while you keep typing
;; arguments of the same call.  A different call resets to the server's
;; activeSignature.

(defvar-local my-eldoc-pop--lsp-response nil "Last signatureHelp response.")
(defvar-local my-eldoc-pop--lsp-index 0 "Index of the displayed overload.")
(defvar-local my-eldoc-pop--lsp-key nil "Labels of the overload set.")
(defvar-local my-eldoc-pop--lsp-pinned nil "Non-nil when chosen by the user.")

(defun my-eldoc-pop--lsp-reset ()
  "Forget the signature state."
  (setq my-eldoc-pop--lsp-response nil
        my-eldoc-pop--lsp-index 0
        my-eldoc-pop--lsp-key nil
        my-eldoc-pop--lsp-pinned nil))

(defun my-eldoc-pop--lsp-signatures ()
  "Overloads of the last response (a sequence), or nil."
  (and my-eldoc-pop--lsp-response
       (lsp:signature-help-signatures my-eldoc-pop--lsp-response)))

(defun my-eldoc-pop--lsp-render ()
  "Render the overload at `my-eldoc-pop--lsp-index'."
  (when my-eldoc-pop--lsp-response
    (let ((lsp--signature-last-index my-eldoc-pop--lsp-index))
      (lsp--signature->message my-eldoc-pop--lsp-response))))

(defun my-eldoc-pop--lsp-accept (response)
  "Store RESPONSE, choose the overload to show, return its string or nil."
  (let ((signatures (and response (lsp:signature-help-signatures response))))
    (if (seq-empty-p signatures)
        (progn (my-eldoc-pop--lsp-reset) nil)
      (let ((key (mapconcat (lambda (s)
                              (format "%s" (lsp:signature-information-label s)))
                            signatures "\0"))
            (server (or (lsp:signature-help-active-signature? response) 0)))
        (unless (and my-eldoc-pop--lsp-pinned
                     (equal key my-eldoc-pop--lsp-key))
          (setq my-eldoc-pop--lsp-pinned nil
                my-eldoc-pop--lsp-index
                (min (max server 0) (1- (length signatures)))))
        (setq my-eldoc-pop--lsp-response response
              my-eldoc-pop--lsp-key key)
        (my-eldoc-pop--lsp-render)))))

(defun my-eldoc-pop--lsp-signature-function (callback &rest _)
  "Element of `eldoc-documentation-functions' for signatureHelp.
Calls CALLBACK asynchronously; returns nil when there is nothing to ask."
  (when (and (bound-and-true-p lsp-mode)
             (lsp-feature? "textDocument/signatureHelp"))
    (let ((buffer (current-buffer)))
      (lsp-request-async
       "textDocument/signatureHelp"
       (lsp--text-document-position-params)
       (lambda (response)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (funcall callback (my-eldoc-pop--lsp-accept response)
                      :my-eldoc-pop-lsp t))))
       :mode 'alive
       ;; A newer request cancels the older one; eldoc has already
       ;; dropped the older callback, so it must not be called.
       :cancel-token :my-eldoc-pop-signature
       :error-handler
       (lambda (&rest _)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (my-eldoc-pop--lsp-reset)
             (funcall callback nil))))))
    t))

(defun my-eldoc-pop--lsp-cycle (delta)
  "Show the overload DELTA steps away and pin it."
  (let ((n (length (my-eldoc-pop--lsp-signatures))))
    (when (> n 1)
      (setq my-eldoc-pop--lsp-index (mod (+ my-eldoc-pop--lsp-index delta) n)
            my-eldoc-pop--lsp-pinned t)
      (let* ((text (my-eldoc-pop--lsp-render))
             (last my-eldoc-pop--last)
             (docs (mapcar (lambda (doc)
                             (if (plist-get (cdr doc) :my-eldoc-pop-lsp)
                                 (cons text (cdr doc))
                               doc))
                           (plist-get last :docs))))
        ;; No new request: the popup is redrawn from the cached response.
        (my-eldoc-pop-display docs (plist-get last :interactive))))))

(defun my-eldoc-pop-lsp-next ()
  "Show the next LSP signature overload."
  (interactive)
  (my-eldoc-pop--lsp-cycle 1))

(defun my-eldoc-pop-lsp-prev ()
  "Show the previous LSP signature overload."
  (interactive)
  (my-eldoc-pop--lsp-cycle -1))

(defun my-eldoc-pop--cycle-filter (command)
  "Return COMMAND only while a multi-overload signature is displayed.
Otherwise the key falls through to its other bindings."
  (and my-eldoc-pop--last
       (cl-some (lambda (doc) (plist-get (cdr doc) :my-eldoc-pop-lsp))
                (plist-get my-eldoc-pop--last :docs))
       (> (length (my-eldoc-pop--lsp-signatures)) 1)
       command))

(defun my-eldoc-pop--rebuild-cycle-map ()
  "Rebuild `my-eldoc-pop-lsp-cycle-mode-map' from the key options."
  (setcdr my-eldoc-pop-lsp-cycle-mode-map nil)
  (when my-eldoc-pop-lsp-next-key
    (keymap-set my-eldoc-pop-lsp-cycle-mode-map my-eldoc-pop-lsp-next-key
                '(menu-item "" my-eldoc-pop-lsp-next
                            :filter my-eldoc-pop--cycle-filter)))
  (when my-eldoc-pop-lsp-prev-key
    (keymap-set my-eldoc-pop-lsp-cycle-mode-map my-eldoc-pop-lsp-prev-key
                '(menu-item "" my-eldoc-pop-lsp-prev
                            :filter my-eldoc-pop--cycle-filter))))

(my-eldoc-pop--rebuild-cycle-map)

(define-minor-mode my-eldoc-pop-lsp-cycle-mode
  "Buffer-local keys cycling LSP signature overloads in the popup."
  :lighter nil
  :keymap my-eldoc-pop-lsp-cycle-mode-map)

(defun my-eldoc-pop--lsp-setup ()
  "Attach or detach the signature source in the current buffer."
  (if (and my-eldoc-pop-mode my-eldoc-pop-lsp-signature
           (bound-and-true-p lsp-mode))
      (progn
        ;; depth -50: signature before lsp's hover doc
        (add-hook 'eldoc-documentation-functions
                  #'my-eldoc-pop--lsp-signature-function -50 t)
        (my-eldoc-pop-lsp-cycle-mode 1))
    (remove-hook 'eldoc-documentation-functions
                 #'my-eldoc-pop--lsp-signature-function t)
    (my-eldoc-pop-lsp-cycle-mode -1)
    (my-eldoc-pop--lsp-reset)))

;; =============================================================================
;; MINOR MODE
;; =============================================================================

(defun my-eldoc-pop--enable ()
  "Install the popup."
  (setq my-eldoc-pop--saved
        (list :display (default-value 'eldoc-display-functions)
              :strategy (default-value 'eldoc-documentation-strategy)
              :lsp-auto (if (boundp 'lsp-signature-auto-activate)
                            lsp-signature-auto-activate
                          :unbound)))
  ;; Replace the echo area, keep `eldoc-display-in-buffer' so that
  ;; M-x eldoc-doc-buffer still shows the full, untruncated docs.
  (setq-default eldoc-display-functions
                (cons #'my-eldoc-pop-display
                      (remq #'eldoc-display-in-echo-area
                            (remq #'my-eldoc-pop-display
                                  (default-value 'eldoc-display-functions)))))
  (when my-eldoc-pop-set-strategy
    (setq-default eldoc-documentation-strategy #'eldoc-documentation-compose))
  ;; No evil in the popup buffer: plain Emacs mouse drag / selection.
  (with-eval-after-load 'evil
    (defvar evil-buffer-regexps)
    (add-to-list 'evil-buffer-regexps
                 (cons (concat "\\`" (regexp-quote my-eldoc-pop--buffer)) nil)))
  (when my-eldoc-pop-register-evil-commands
    (if (featurep 'evil)
        (my-eldoc-pop--register-evil)
      (with-eval-after-load 'evil (my-eldoc-pop--register-evil))))
  (add-hook 'window-scroll-functions #'my-eldoc-pop--on-scroll)
  (add-hook 'window-size-change-functions #'my-eldoc-pop--schedule-redisplay)
  (add-hook 'window-selection-change-functions #'my-eldoc-pop--on-window-change)
  (add-hook 'window-buffer-change-functions #'my-eldoc-pop--on-window-change)
  (add-hook 'completion-in-region-mode-hook #'my-eldoc-pop--on-completion)
  (add-hook 'post-command-hook #'my-eldoc-pop--post-command)
  (when my-eldoc-pop-lsp-signature
    ;; Before lsp-mode loads, its defcustom keeps this value.
    (setq-default lsp-signature-auto-activate nil)
    (add-hook 'lsp-mode-hook #'my-eldoc-pop--lsp-setup)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer (my-eldoc-pop--lsp-setup)))))

(defun my-eldoc-pop--disable ()
  "Remove the popup and restore what was overridden."
  (my-eldoc-pop-hide)
  (dolist (timer '(my-eldoc-pop--timer my-eldoc-pop--catchup-timer))
    (my-eldoc-pop--cancel-timer timer))
  (setq my-eldoc-pop--layout-cache nil)
  (remove-hook 'window-scroll-functions #'my-eldoc-pop--on-scroll)
  (remove-hook 'window-size-change-functions #'my-eldoc-pop--schedule-redisplay)
  (remove-hook 'window-selection-change-functions #'my-eldoc-pop--on-window-change)
  (remove-hook 'window-buffer-change-functions #'my-eldoc-pop--on-window-change)
  (remove-hook 'completion-in-region-mode-hook #'my-eldoc-pop--on-completion)
  (remove-hook 'post-command-hook #'my-eldoc-pop--post-command)
  (remove-hook 'lsp-mode-hook #'my-eldoc-pop--lsp-setup)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer (my-eldoc-pop--lsp-setup)))
  (when my-eldoc-pop--saved
    (setq-default eldoc-display-functions
                  (plist-get my-eldoc-pop--saved :display))
    (setq-default eldoc-documentation-strategy
                  (plist-get my-eldoc-pop--saved :strategy))
    (let ((auto (plist-get my-eldoc-pop--saved :lsp-auto)))
      (setq-default lsp-signature-auto-activate
                    (if (eq auto :unbound)
                        '(:on-trigger-char :on-server-request)
                      auto)))
    (setq my-eldoc-pop--saved nil)))

;;;###autoload
(define-minor-mode my-eldoc-pop-mode
  "Show eldoc documentation in a popup placed where it covers nothing.

All eldoc sources are shown together: lsp-mode hover and signatures,
Emacs Lisp, CIDER, sly, geiser...  The popup is sized to its content
within `my-eldoc-pop-min-width' .. `my-eldoc-pop-max-width' and
`my-eldoc-pop-min-height' .. `my-eldoc-pop-max-height', then put into
the first free slot of `my-eldoc-pop-slots', avoiding the cursor line,
`my-eldoc-pop-context-above' lines above it, the completion band below
it and every other visible child frame.

\\{my-eldoc-pop-lsp-cycle-mode-map}"
  :global t
  :group 'my-eldoc-pop
  (if my-eldoc-pop-mode
      (my-eldoc-pop--enable)
    (my-eldoc-pop--disable)))

(provide 'my-eldoc-pop)
;;; my-eldoc-pop.el ends here
