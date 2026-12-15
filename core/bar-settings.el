;;; bar-settings.el --- Settings for Emacs bars. -*- lexical-binding: t; -*-

;;; Commentary:
;; Settings for tab-bar and mode-line.

;;; Code:

;; == mode-line =====================================================
(column-number-mode 1)

;; -- telephone-line: buffer-state segment ----------------------------------

(defun my-telephone--no-file-p ()
  "Non-nil if the current buffer does not visit a file."
  (not buffer-file-name))

(defun my-telephone--read-only-p ()
  "Non-nil if the current buffer is read-only."
  buffer-read-only)

(defcustom my-telephone/buffer-states
  '((no-file   :predicate my-telephone--no-file-p
               :face (statefull/no-file-buffer-status mode-line-inactive)
               :icon (lambda () (nerd-icons-mdicon "nf-md-file_question_outline"))
               :text "NOFILE")
    (modified  :predicate buffer-modified-p
               :face (statefull/modified-buffer-status warning)
               :icon (lambda () (nerd-icons-mdicon "nf-md-content_save_edit"))
               :text "MOD"
               :continue-to-buffer-name (statefull/modified-buffername warning))
    (read-only :predicate my-telephone--read-only-p
               :merge-into (modified)
               :face (statefull/read-only-buffer-status info)
               :icon (lambda () (nerd-icons-mdicon "nf-md-lock"))
               :text "RO")
    (normal    :predicate always
               :skip t))
  "Buffer states shown by `my-telephone/buffer-state-segment', by priority.
Each entry is (STATE . PLIST):
  :predicate   function of no args, run in the buffer; missing = always.
  :face        candidate faces; the first one with an explicit background
               is used (telephone-line ignores :inherit for colors).
  :icon        glyph string or function returning one, shown in GUI frames.
  :text        label for terminal frames, or when the icon is unavailable.
  :continue-to-buffer-name
               candidate faces that recolor the following buffer-name group.
  :merge-into  states whose segment absorbs this state's label (in their
               face) when one of them is the shown state.
  :skip        non-nil: the state contributes nothing and lower-priority
               states may still apply.
The first matching non-skipped state that does not merge into another
matching state is shown."
  :type 'sexp
  :group 'telephone-line)

(defun my-telephone--buffer-state ()
  "Return (SHOWN . MERGED) entries of `my-telephone/buffer-states', or nil."
  (let* ((active (seq-filter
                  (lambda (entry)
                    (let ((pred (plist-get (cdr entry) :predicate)))
                      (and (not (plist-get (cdr entry) :skip))
                           (or (not pred) (funcall pred)))))
                  my-telephone/buffer-states))
         (names (mapcar #'car active))
         (shown (seq-find (lambda (entry)
                            (not (seq-intersection
                                  (plist-get (cdr entry) :merge-into) names)))
                          active)))
    (when shown
      (cons shown
            (seq-filter (lambda (entry)
                          (memq (car shown) (plist-get (cdr entry) :merge-into)))
                        active)))))

(defun my-telephone--resolve-face (candidates)
  "Return the first face in CANDIDATES with an explicit background.
Fall back to `mode-line': a face without a background breaks
telephone-line separators."
  (or (seq-find (lambda (face)
                  (and (facep face)
                       (not (eq (face-attribute face :background) 'unspecified))))
                candidates)
      'mode-line))

(defun my-telephone--state-label (plist)
  "Icon (GUI) or text label of the state PLIST."
  (let ((icon (plist-get plist :icon)))
    (or (and icon (display-graphic-p)
             (ignore-errors (if (functionp icon) (funcall icon) icon)))
        (plist-get plist :text))))

(defun my-telephone--gap-face (active)
  "Face of the empty group after the evil segment; ACTIVE window or not."
  (if active (my-telephone--resolve-face '(my-modeline/gap)) 'mode-line-inactive))

(defun my-telephone--bufstate-face (active)
  "Face of the buffer-state group; ACTIVE window or not."
  (if-let* ((shown (and active (car (my-telephone--buffer-state)))))
      (my-telephone--resolve-face (plist-get (cdr shown) :face))
    (my-telephone--gap-face active)))

(defun my-telephone--bufname-face (active)
  "Face of the buffer-name group; ACTIVE window or not."
  (if-let* ((faces (and active
                        (plist-get (cdar (my-telephone--buffer-state))
                                   :continue-to-buffer-name))))
      (my-telephone--resolve-face faces)
    (if active 'telephone-line-accent-active 'telephone-line-accent-inactive)))

(defun my-telephone/buffer-state-segment ()
  "telephone-line segment for `my-telephone/buffer-states'."
  (lambda (face)
    (when-let* ((labels (delq nil (mapcar (lambda (entry)
                                            (my-telephone--state-label (cdr entry)))
                                          (my-telephone--buffer-state)))))
      (let ((str (string-join labels " ")))
        ;; Icons carry their own face (font family); add the group colors under it.
        (add-face-text-property 0 (length str) face t str)
        (telephone-line-raw str)))))

(use-package telephone-line
  :ensure t
  :demand t
  :config

  (setf (alist-get 'my-telephone-gap telephone-line-faces) #'my-telephone--gap-face
        (alist-get 'my-telephone-bufstate telephone-line-faces) #'my-telephone--bufstate-face
        (alist-get 'my-telephone-bufname telephone-line-faces) #'my-telephone--bufname-face)

  (setq telephone-line-lhs
	'((evil                  . (telephone-line-evil-tag-segment))
	  (my-telephone-gap)
	  (my-telephone-bufstate . (my-telephone/buffer-state-segment))
	  (my-telephone-bufname  . (telephone-line-buffer-segment))
	  (nil                   . (telephone-line-position-segment))))

  (setq telephone-line-rhs
	'((nil    . (telephone-line-misc-info-segment))
	  (accent . (telephone-line-major-mode-segment))))

  (telephone-line-mode 1))


(use-package doom-modeline
  :ensure t
  :defer t
  :after evil
  :custom
  (doom-modeline-icon t)
  (doom-modeline-height 37)
  (doom-modeline-major-mode-icon t)
  (doom-modeline-major-mode-color-icon nil)
  (doom-modeline-buffer-state-icon t)
  (doom-modeline-buffer-modification-icon nil)
  ;; (doom-modeline-time-live-icon nil)

  (doom-modeline-column-zero-based t)
  (doom-modeline-position-line-format '("%l:"))
  (doom-modeline-position-column-format '("C%c"))
  (doom-modeline-indent-info t)
  (doom-modeline-persp-name nil)

  ;; git
  ;; TODO: remove
  (doom-modeline-vcs-icon nil)

  (doom-modeline-buffer-file-name-style 'relative-to-project)

  (doom-modeline-enable-word-count t)
  (doom-modeline-modal-icon t)

  :config
  ;; (doom-modeline-mode t)
  )

;; == tab-bar =====================================================
;; All expensive lookups are cached in plain strings and refreshed
;; by a single idle timer.  The tab-bar-format functions only ever
;; read those strings, so redisplay stays fast.

(defvar my/tab-bar--server-name-cache " [ ] ")

(defun my/tab-bar--refresh-cache ()
  "Recompute the server-name cache.  Called from an idle timer."
  (setq my/tab-bar--server-name-cache
        (if (and (featurep 'server) (bound-and-true-p server-process))
            (concat " [" server-name "] ")
          " [ ] "))
  (force-mode-line-update t))

(run-with-idle-timer 1 t #'my/tab-bar--refresh-cache)

(defun my/tab-bar-server-name ()
  `((server menu-item ,my/tab-bar--server-name-cache ignore)))

;; == tab-bar / fancy git + diagnostics segments ===================
;; Lualine-styled "section y / section z": project git status (branch
;; + added/modified/removed counts) and flycheck diagnostics, rendered
;; with powerline-style arrow separators and right-aligned.  All git
;; lookups key off `default-directory' (via `vc-git-root'), not
;; `buffer-file-name', so non-file-visiting buffers (dired, magit,
;; special buffers, ...) still report the project's git status.

(require 'vc-git)

(defgroup tabel-bar nil
  "Lualine-styled git/diagnostics segments for `tab-bar-mode'."
  :group 'convenience
  :prefix "tabel-bar/")

(defcustom tabel-bar/idle-delay 1
  "Seconds of idle time before refreshing the git/diagnostics caches."
  :type 'number
  :group 'tabel-bar)

(defcustom tabel-bar/git-branch-max-length 30
  "Maximum displayed length of the git branch name before truncating."
  :type 'integer
  :group 'tabel-bar)

(defcustom tabel-bar/git-icon ""
  "Icon shown before the git branch name."
  :type 'string
  :group 'tabel-bar)

(defcustom tabel-bar/arrow ""
  "Powerline-style arrow glyph used to separate tab-bar segments."
  :type 'string
  :group 'tabel-bar)

(defcustom tabel-bar/show-git t
  "Whether to show the project git status segment in the tab-bar."
  :type 'boolean
  :group 'tabel-bar)

(defcustom tabel-bar/show-diagnostics t
  "Whether to show the flycheck diagnostics segment in the tab-bar."
  :type 'boolean
  :group 'tabel-bar)

(defcustom tabel-bar/git-hide-zero-counts t
  "If non-nil, hide added/modified/removed counts that are zero."
  :type 'boolean
  :group 'tabel-bar)

(defcustom tabel-bar/diagnostic-levels '(error warning info)
  "Flycheck severity levels to show in the tab-bar, in display order."
  :type '(repeat (choice (const error) (const warning) (const info)))
  :group 'tabel-bar)

;;  󰋽 0  󰌶 0  󰀪 0  󰅚 0

(defcustom tabel-bar/diagnostic-icons
  '((error . "󰅚") (warning . "󰀪") (info . "󰋽"))
  "Alist mapping flycheck severity levels to their tab-bar label."
  :type '(alist :key-type symbol :value-type string)
  :group 'tabel-bar)

(defface tabel-bar/git-branch-face
  '((t :inherit tab-bar-tab-inactive))
  "Face for the git branch name in the tab-bar."
  :group 'tabel-bar)

(defface tabel-bar/git-added-face
  '((t :inherit diff-added :weight bold))
  "Face for the added-files count in the tab-bar."
  :group 'tabel-bar)

(defface tabel-bar/git-modified-face
  '((t :inherit diff-changed :weight bold))
  "Face for the modified-files count in the tab-bar."
  :group 'tabel-bar)

(defface tabel-bar/git-removed-face
  '((t :inherit diff-removed :weight bold))
  "Face for the removed-files count in the tab-bar."
  :group 'tabel-bar)

(defface tabel-bar/diagnostic-error-face
  '((t :inherit diagnostics/inline-error :weight bold))
  "Face for the flycheck error pill in the tab-bar."
  :group 'tabel-bar)

(defface tabel-bar/diagnostic-warning-face
  '((t :inherit diagnostics/inline-warn :weight bold))
  "Face for the flycheck warning pill in the tab-bar."
  :group 'tabel-bar)

(defface tabel-bar/diagnostic-info-face
  '((t :inherit diagnostics/inline-info :weight bold))
  "Face for the flycheck info pill in the tab-bar."
  :group 'tabel-bar)

(defvar tabel-bar--git-cache nil
  "Cached propertized git-status string for the tab-bar.")
(defvar tabel-bar--diagnostics-cache nil
  "Cached propertized flycheck-diagnostics string for the tab-bar.")
(defvar tabel-bar--timer nil
  "Idle timer refreshing the `tabel-bar' caches.")
(defvar tabel-bar--saved-format nil
  "`tab-bar-format' as it was before `tabel-bar/mode' was enabled.")

(defun tabel-bar--project-root ()
  "Return the current project/VC root, independent of the buffer's file.
Keys off `default-directory' so buffers not visiting a file (dired,
magit, special buffers, ...) still report the project's git status."
  (or (vc-git-root default-directory)
      (when-let* ((proj (project-current)))
        (project-root proj))))

(defun tabel-bar--git-branch (root)
  "Return the current git branch name for ROOT, or nil."
  (let ((default-directory root))
    (ignore-errors
      (car (process-lines "git" "symbolic-ref" "--short" "HEAD")))))

(defun tabel-bar--git-status-counts (root)
  "Return a plist of (:added :modified :deleted) file counts for ROOT."
  (let ((default-directory root)
        (added 0) (modified 0) (deleted 0))
    (with-temp-buffer
      (when (zerop (call-process "git" nil t nil "status" "--porcelain"))
        (goto-char (point-min))
        (while (not (eobp))
          (let ((x (char-after (point)))
                (y (char-after (1+ (point)))))
            (cond
             ((or (eql x ?\?) (eql x ?A)) (setq added (1+ added)))
             ((or (eql x ?D) (eql y ?D)) (setq deleted (1+ deleted)))
             ((or (eql x ?M) (eql y ?M)) (setq modified (1+ modified)))))
          (forward-line 1))))
    (list :added added :modified modified :deleted deleted)))

(defun tabel-bar--arrow (from-face to-face)
  "Return a powerline-style arrow transitioning FROM-FACE to TO-FACE.
Either face may be nil, meaning the default tab-bar background."
  (propertize tabel-bar/arrow 'face
	      (list :foreground (if from-face
				    (face-attribute from-face :background nil t)
				  'unspecified)
		    :background (if to-face
				    (face-attribute to-face :background nil t)
				  'unspecified))))

(defun tabel-bar--render-git ()
  "Render the project's git branch plus added/modified/removed counts."
  (when-let* ((root (tabel-bar--project-root))
              (branch (tabel-bar--git-branch root)))
    (let* ((max-length tabel-bar/git-branch-max-length)
	   (truncated (if (> (length branch) max-length)
			  (concat (substring branch 0 (max 0 (- max-length 3))) "...")
			branch))
           (counts (tabel-bar--git-status-counts root))
           (added (plist-get counts :added))
           (modified (plist-get counts :modified))
           (deleted (plist-get counts :deleted))
	   (show-when-zero (not tabel-bar/git-hide-zero-counts))
           (segs (delq nil
                       (list
                        (when (or (> added 0) show-when-zero)
                          (propertize (format "+%d" added)
				      'face 'tabel-bar/git-added-face))
                        (when (or (> modified 0) show-when-zero)
                          (propertize (format "~%d" modified)
				      'face 'tabel-bar/git-modified-face))
                        (when (or (> deleted 0) show-when-zero)
                          (propertize (format "-%d" deleted)
				      'face 'tabel-bar/git-removed-face))
			(when (and (= added 0) (= modified 0) (= deleted 0))
			  (propertize (format "no diff")
				      'face 'tabel-bar/git-no-diff-face))))))
      (concat
       (propertize (concat tabel-bar/git-icon " " truncated)
		   'face 'tabel-bar/git-branch-face)
       (if segs (concat "  " (mapconcat #'identity segs " ") " ") " ")))))

(defun tabel-bar--diagnostic-face (level)
  "Return the tab-bar face for flycheck severity LEVEL."
  (pcase level
    ('error 'tabel-bar/diagnostic-error-face)
    ('warning 'tabel-bar/diagnostic-warning-face)
    ('info 'tabel-bar/diagnostic-info-face)))

(defun tabel-bar--classify-level (level)
  "Classify any flycheck error LEVEL into `error'/`warning'/`info'.
LSP-backed checkers (see `lsp-diagnostics--flycheck-level') synthesize
one derived level per (base-level . tags) combination -- e.g. a
\"warning\" with an \"unnecessary\" tag becomes its own level symbol
such as `lsp-flycheck-warning-unnecessary' -- so matching on the exact
level symbol misses those.  Bucket by severity instead, since derived
levels always copy their base level's `flycheck-error-level-severity'."
  (let ((severity (flycheck-error-level-severity level)))
    (cond
     ((>= severity (flycheck-error-level-severity 'error)) 'error)
     ((>= severity (flycheck-error-level-severity 'warning)) 'warning)
     (t 'info))))

(defun tabel-bar--bucketed-counts ()
  "Return an alist of (error/warning/info . COUNT) for the current buffer."
  (let ((buckets (list (cons 'error 0) (cons 'warning 0) (cons 'info 0))))
    (dolist (entry (flycheck-count-errors flycheck-current-errors))
      (let ((cell (assq (tabel-bar--classify-level (car entry)) buckets)))
        (setcdr cell (+ (cdr cell) (cdr entry)))))
    buckets))

(defun tabel-bar--render-diagnostics ()
  "Render a powerline-style chain of flycheck severity pills."
  (when (bound-and-true-p flycheck-mode)
    (let* ((counts (tabel-bar--bucketed-counts))
           (levels (seq-filter (lambda (lvl) (> (or (alist-get lvl counts) 0) 0))
                               tabel-bar/diagnostic-levels)))
      (when levels
        (let ((prev-face nil) (out ""))
          (dolist (lvl levels)
            (let ((face (tabel-bar--diagnostic-face lvl))
                  (icon (alist-get lvl tabel-bar/diagnostic-icons))
                  (count (alist-get lvl counts)))
              (setq out (concat out (tabel-bar--arrow prev-face face)
                                (propertize (format " %s %d " icon count) 'face face)))
              (setq prev-face face)))
          (concat out (tabel-bar--arrow prev-face nil)))))))

(defun tabel-bar--refresh ()
  "Recompute the tab-bar git/diagnostics caches.  Run from an idle timer."
  (setq tabel-bar--git-cache
        (and tabel-bar/show-git (tabel-bar--render-git)))
  (setq tabel-bar--diagnostics-cache
        (and tabel-bar/show-diagnostics (tabel-bar--render-diagnostics)))
  (force-mode-line-update t))

(defvar tabel-bar--debounce-timer nil
  "Pending debounced `tabel-bar--refresh' call, if any.")

(defcustom tabel-bar/debounce-delay 0.05
  "Seconds to wait after a buffer/window/tab change before refreshing.
Coalesces bursts of switches (e.g. cycling through several tabs) into a
single refresh instead of re-running git synchronously for each one."
  :type 'number
  :group 'tabel-bar)

(defun tabel-bar--schedule-refresh (&rest _)
  "Debounce a full cache refresh after a buffer/window/tab change."
  (when tabel-bar--debounce-timer
    (cancel-timer tabel-bar--debounce-timer))
  (setq tabel-bar--debounce-timer
        (run-with-timer tabel-bar/debounce-delay nil #'tabel-bar--refresh)))

(defun tabel-bar--on-flycheck-update (&rest _)
  "Immediately refresh just the diagnostics cache after flycheck finishes.
Cheap (no subprocess calls, just the current buffer's error list), so it
runs straight away instead of waiting on the idle timer/debounce used for
the git segment."
  (setq tabel-bar--diagnostics-cache
        (and tabel-bar/show-diagnostics (tabel-bar--render-diagnostics)))
  (force-mode-line-update t))

(defun tabel-bar/git-segment ()
  (when tabel-bar--git-cache
    `((git menu-item ,tabel-bar--git-cache ignore))))

(defun tabel-bar/diagnostics-segment ()
  (when tabel-bar--diagnostics-cache
    `((diagnostics menu-item ,tabel-bar--diagnostics-cache ignore))))

(define-minor-mode tabel-bar/mode
  "Minor mode for fancier tab-bar line."
  :global t
  :group 'tabel-bar
  (if tabel-bar/mode
      (progn
        (setq tabel-bar--saved-format tab-bar-format)
        (setq tab-bar-format
              (append tab-bar-format
                      '(tabel-bar/git-segment
                        tabel-bar/diagnostics-segment)))
        (tabel-bar--refresh)
        (setq tabel-bar--timer
              (run-with-idle-timer tabel-bar/idle-delay t #'tabel-bar--refresh))
        (add-hook 'window-buffer-change-functions #'tabel-bar--schedule-refresh)
        (add-hook 'window-selection-change-functions #'tabel-bar--schedule-refresh)
        (with-eval-after-load 'flycheck
          (add-hook 'flycheck-after-syntax-check-hook #'tabel-bar--on-flycheck-update)))
    (when tabel-bar--timer
      (cancel-timer tabel-bar--timer)
      (setq tabel-bar--timer nil))
    (when tabel-bar--debounce-timer
      (cancel-timer tabel-bar--debounce-timer)
      (setq tabel-bar--debounce-timer nil))
    (remove-hook 'window-buffer-change-functions #'tabel-bar--schedule-refresh)
    (remove-hook 'window-selection-change-functions #'tabel-bar--schedule-refresh)
    (remove-hook 'flycheck-after-syntax-check-hook #'tabel-bar--on-flycheck-update)
    (setq tab-bar-format (or tabel-bar--saved-format tab-bar-format))
    (setq tabel-bar--git-cache nil
          tabel-bar--diagnostics-cache nil))
  (force-mode-line-update t))

;; (defun my/tab-bar-tab-name-format (tab i)
;;   "Format TAB name with just a small padding around it."
;;   (let* ((current-p (eq (car tab) 'current-tab))
;;          (name (alist-get 'name tab))
;;          (str (concat " " name " ")))
;;     (if current-p
;;         (propertize str 'face 'tab-bar-tab)
;;       (propertize str 'face 'tab-bar-tab-inactive))))

;; (setq tab-bar-tab-name-format-function #'my/tab-bar-tab-name-format)

(defun my/tab-bar-height-spacer ()
  "Invisible PBM image that forces tab-bar to match `doom-modeline-height'.
Same technique doom-modeline uses internally for its bar."
  (let* ((height (or (bound-and-true-p doom-modeline-height) 37))
         (img (when (display-graphic-p)
                (create-image
                 (format "P1\n1 %d\n%s\n" height (make-string height ?0))
                 'pbm t :scale 1 :ascent 'center))))
    (when img
      `((spacer menu-item ,(propertize " " 'display img) ignore)))))

(setq tab-bar-auto-width nil)
(setq tab-bar-close-button-show nil)
(setq tab-bar-separator " | ")
(setq tab-bar-tab-hints nil)

(setq tab-bar-format '(my/tab-bar-height-spacer
                       my/tab-bar-server-name
                       tab-bar-format-tabs
                       tab-bar-format-align-right))

(tab-bar-mode 1)
(tabel-bar/mode 1)

;; == frame title =====================================================
;; Shows "<server-name> - GNU Emacs" in the X window title.
(setq frame-title-format
      '((:eval (if (and (featurep 'server) (bound-and-true-p server-process))
                   server-name
                 "[no server]"))
        " - GNU Emacs"))

;; == BARS MAPPINGS ===================================================


;; == STARTUP SCREEN ===================================================

(use-package enlight
  :ensure t
  :demand t
  ;; :hook (emacs-startup-hook . enlight-open)
  :custom
  (enlight-content
   (concat
    (propertize "MENU" 'face 'highlight)
    "\n"
    (enlight-menu
     '(("Org Mode"
	("Org-Agenda (current day)" (org-agenda nil "a") "a"))
       ("Downloads"
	("Transmission" transmission "t")
	("Downloads folder" (dired "~/Downloads") "a"))
       ("Other"
	("Projects" project-switch-project "p")))))))

(provide 'bar-settings)
;;; bar-settings.el ends here
