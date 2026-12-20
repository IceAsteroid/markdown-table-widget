;;; markdown-table-widget.el --- Pixel-aligned Markdown table widgets -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: markdown-table-widget contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: outlines, convenience, markdown
;; URL: https://github.com/akari/markdown-table-widget

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; `markdown-table-widget' displays GitHub Flavored Markdown (GFM) pipe tables
;; as responsive, pixel-aligned widgets inside standard Markdown buffers
;; (`markdown-ts-mode', `markdown-mode', `gfm-mode', etc.) without modifying
;; the underlying buffer text.
;;
;; Deeply inspired by `org-table-widget' by Yibie
;; (https://github.com/yibie/org-table-widget), including its UX model and
;; per-row `before-string' + unique `display' + `cursor' overlay technique.
;; Rather than depending on Yibie's general-purpose `textui' runtime, this
;; package ships a small dedicated table layout module to remain
;; zero-dependency for `markdown-ts-mode' and `markdown-mode' users, while
;; composing cleanly with `markdown-ts-appear'.  Users looking for a full,
;; Org-inspired Markdown major mode with whole-document rendering should
;; consider Yibie's `md-mode' (https://github.com/yibie/md-mode).
;;
;; Features:
;; - Pixel-accurate column alignment on graphical frames (mixed CJK, Latin,
;;   emoji, inline code, proportional fonts, and inline overlays/SVGs).
;; - Automatic cell text wrapping and responsive relayout on window resize
;;   and `text-scale-mode' changes.
;; - Non-destructive overlay rendering (`before-string' + per-row `display');
;;   raw Markdown buffer text is never altered.
;; - Row-by-row navigation; press `e' (`markdown-table-widget-edit') on any
;;   row to reveal and edit the raw table source (entire table or single row
;;   via `markdown-table-widget-edit-scope' and `C-u e'), and move point away
;;   to re-render automatically (or set `markdown-table-widget-reveal-on-point'
;;   to `'table' or `'row' to auto-reveal when point enters a table).
;; - Sticky headers in `header-line-format' when scrolling through tall tables.
;; - Seamless `isearch' integration.
;; - Tree-sitter fast path in `markdown-ts-mode' plus a linear-time GFM
;;   scanner fallback for `markdown-mode' and non-tree-sitter buffers.
;;
;; Usage:
;;   (add-hook 'markdown-ts-mode-hook #'markdown-table-widget-mode)
;;   (add-hook 'markdown-mode-hook #'markdown-table-widget-mode)

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'markdown-table-widget-parse)
(require 'markdown-table-widget-layout)

;;; Customization

(defgroup markdown-table-widget nil
  "Display Markdown pipe tables as pixel-aligned widgets."
  :group 'markdown
  :prefix "markdown-table-widget-")

(defcustom markdown-table-widget-use-unicode-borders t
  "When non-nil, draw table borders with Unicode box-drawing characters.
When nil, draw borders with ASCII characters (`+', `-', and `|')."
  :type 'boolean
  :group 'markdown-table-widget)

(defcustom markdown-table-widget-enable-in-terminal nil
  "When non-nil, render table widgets on non-graphical (terminal) frames."
  :type 'boolean
  :group 'markdown-table-widget)

(defcustom markdown-table-widget-zebra-stripe t
  "When non-nil, apply `markdown-table-widget-zebra' to alternating data rows."
  :type 'boolean
  :group 'markdown-table-widget)

(defcustom markdown-table-widget-row-separator nil
  "When non-nil, draw a horizontal border between every data row."
  :type 'boolean
  :group 'markdown-table-widget)

(defcustom markdown-table-widget-wrap-columns t
  "When non-nil, wrap cell content so tables fit the available window width.
When nil, lay out columns at their natural widths without wrapping."
  :type 'boolean
  :group 'markdown-table-widget)

(defcustom markdown-table-widget-max-width-fraction 1.0
  "Fraction of the window body width available to each rendered table."
  :type 'float
  :group 'markdown-table-widget)

(defcustom markdown-table-widget-cell-padding 1
  "Number of space-character widths of padding on each side of a table cell."
  :type 'natnum
  :group 'markdown-table-widget)

(defcustom markdown-table-widget-relayout-delay 0.15
  "Idle seconds to wait after a window resize before re-laying out tables.
Zero or negative values perform immediate relayout."
  :type 'number
  :group 'markdown-table-widget)

(defcustom markdown-table-widget-edit-scope 'table
  "Default scope revealed by `markdown-table-widget-edit' (`e').
When `table' (the default), pressing `e' reveals the entire table as raw
Markdown (`org-table-widget' style), and `C-u e' enters row-level edit
mode for only the current row.
When `row', pressing `e' enters row-level edit mode where only the row
under point opens as raw Markdown; moving to another row inside the
table re-renders the previous row and opens the new one, and moving
outside the table restores normal widget browsing.  In `row' mode,
`C-u e' reveals the entire table."
  :type '(choice (const :tag "Entire table" table)
                 (const :tag "Current row only" row))
  :group 'markdown-table-widget)

(defcustom markdown-table-widget-reveal-on-point nil
  "How to automatically reveal raw Markdown source when point enters a table.
When nil, point steps row-by-row through the rendered widget and pressing
`e' (`markdown-table-widget-edit') reveals the source for editing.
When `table' (or t for backward compatibility), entering a table
automatically reveals the entire table as raw Markdown.
When `row', entering a table automatically reveals only the active row
under point without needing to press `e'; moving between rows swaps
which row is open, and moving out of the table restores the full widget."
  :type '(choice (const :tag "Off (use `e' to edit)" nil)
                 (const :tag "Current row only" row)
                 (const :tag "Entire table" table)
                 (const :tag "Entire table (legacy t)" t))
  :group 'markdown-table-widget)

(defcustom markdown-table-widget-overlay-priority 60
  "Priority assigned to `markdown-table-widget' overlays.
Keep this value above typical decoration overlays (such as
`markdown-ts-appear' or `hl-line') so table widgets render cleanly on
top, and below the `isearch' overlay priority (1000) so interactive
search highlights remain visible."
  :type 'integer
  :group 'markdown-table-widget)

(defcustom markdown-table-widget-sticky-header t
  "When non-nil, keep scrolled-off table headers visible in `header-line-format'."
  :type 'boolean
  :group 'markdown-table-widget)

(defcustom markdown-table-widget-unescape-pipes t
  "When non-nil, display GFM escaped pipes (`\\|') as literal `|' in widgets."
  :type 'boolean
  :group 'markdown-table-widget)

(defcustom markdown-table-widget-render-br t
  "When non-nil, render GFM `<br>' tags inside cells as line breaks.
Matches `<br>', `<br/>', and `<br />' (case-insensitive) outside code
spans, turning them into multi-line cells while leaving `<br>' inside
code spans literal."
  :type 'boolean
  :group 'markdown-table-widget)

(defcustom markdown-table-widget-fontify-inline t
  "When non-nil, fontify inline Markdown syntax in unfontified table cells.
This is particularly helpful in `markdown-ts-mode', whose default range
rules do not run `markdown-inline' inside `pipe_table_cell' nodes.
Cells already styled by `markdown-mode', `markdown-ts-appear', or inline
overlays are preserved untouched."
  :type 'boolean
  :group 'markdown-table-widget)

(defcustom markdown-table-widget-cell-properties
  '(face font-lock-face invisible display mouse-face help-echo
         keymap follow-link button category action mouse-action button-data)
  "List of text and overlay properties copied from buffer cells into widgets."
  :type '(repeat symbol)
  :group 'markdown-table-widget)

;;; Faces

(defface markdown-table-widget-header
  '((t :inherit bold))
  "Face applied to rendered Markdown table header rows."
  :group 'markdown-table-widget)

(defface markdown-table-widget-border
  '((t :inherit (shadow fixed-pitch)))
  "Face applied to rendered Markdown table borders and rules."
  :group 'markdown-table-widget)

(defface markdown-table-widget-zebra
  '((((class color) (min-colors 88) (background light))
     :background "#f3f4f6" :extend nil)
    (((class color) (min-colors 88) (background dark))
     :background "#242730" :extend nil)
    (t :inherit highlight :extend nil))
  "Face applied to alternating data rows when zebra-striping is enabled."
  :group 'markdown-table-widget)

;;; Keymap

(defvar-keymap markdown-table-widget-map
  :doc "Keymap active while point is on a rendered Markdown table widget."
  "e" #'markdown-table-widget-edit
  "<remap> <next-line>" #'markdown-table-widget-next-line
  "<remap> <previous-line>" #'markdown-table-widget-previous-line
  "<remap> <next-logical-line>" #'markdown-table-widget-next-line
  "<remap> <previous-logical-line>" #'markdown-table-widget-previous-line)

(defun markdown-table-widget--eob-edit-filter (_cmd)
  "Activate `markdown-table-widget-edit' at `eobp' on an EOF table widget.
Overlay keymaps do not cover `point-max' when a table ends at EOF
without a trailing newline; this filter closes that boundary cleanly."
  (when (and (eobp)
             (not (bobp))
             (not (bound-and-true-p isearch-mode))
             (let ((tbl (markdown-table-widget--table-at-pos (point))))
               (and tbl (not (markdown-table-widget--table-editing-p tbl)))))
    (or (lookup-key markdown-table-widget-map (kbd "e"))
        #'markdown-table-widget-edit)))

(defvar-keymap markdown-table-widget-mode-map
  :doc "Minor mode keymap for `markdown-table-widget-mode'."
  "e" `(menu-item "" markdown-table-widget-edit
                  :filter markdown-table-widget--eob-edit-filter))

;;; Internal state & data structures

(defvar markdown-table-widget-mode)

(cl-defstruct (markdown-table-widget--table
               (:constructor markdown-table-widget--table-create)
               (:copier nil))
  "Runtime state for a managed table in a buffer."
  start-marker        ; Marker at bol of header row (insertion-type nil).
  end-marker          ; Marker at eol of last row (insertion-type t).
  last-row-bol-marker ; Marker at bol of final data row (or delimiter bol).
  keymap-ov           ; Table-wide keymap overlay.
  row-ovs             ; List of per-row display overlays.
  sticky-header       ; Default single-line sticky header string.
  sticky-data         ; Pre-measured geometry plist for per-window sticky header.
  (has-data-rows-p nil)
  (revealed-p nil)          ; Non-nil when full table is revealed (overlays deleted).
  (row-edit-p nil)          ; Non-nil when table is in row-level edit mode.
  (active-row-ov nil)       ; Currently uncovered row overlay in row-edit mode.
  (active-row-start-marker nil) ; Marker at start of active row (insertion-type nil).
  (active-row-end-marker nil)   ; Marker at end of active row (nil if NL, t if EOF).
  (active-row-has-nl-p nil)     ; Non-nil if active row ends with a newline.
  (active-row-dirty-p nil))     ; Non-nil if edits occurred while in row-edit mode.

(defvar-local markdown-table-widget--tables nil
  "List of `markdown-table-widget--table' structs in the current buffer.")

(defvar-local markdown-table-widget--revealed-table nil
  "Currently full-revealed `markdown-table-widget--table' awaiting exit, or nil.")

(defvar-local markdown-table-widget--row-edit-table nil
  "Currently row-edited `markdown-table-widget--table', or nil.")

(defvar-local markdown-table-widget--suppressed-table nil
  "Table whose auto-reveal is suppressed until point leaves it.")

(defvar-local markdown-table-widget--relayout-timer nil
  "Timer for debounced relayout after window resize or text scaling.")

(defvar-local markdown-table-widget--change-timer nil
  "Timer for reconciling buffer modifications outside revealed tables.")

(defvar-local markdown-table-widget--dirty-region nil
  "Cons (BEG-MARKER . END-MARKER) recording pending buffer modifications.")

(defvar-local markdown-table-widget--last-layout-key nil
  "Cached geometry and font key from the last full layout.")

(defvar-local markdown-table-widget--last-display-state nil
  "Cached display state key (markup hiding, face remapping) for auto-refresh.")

(defvar-local markdown-table-widget--saved-header-line nil
  "Original buffer-local `header-line-format' saved before sticky header use.")

(defvar-local markdown-table-widget--header-line-active nil
  "Non-nil while `markdown-table-widget' owns `header-line-format'.")

(defvar-local markdown-table-widget--inhibit-change nil
  "Non-nil to ignore `after-change-functions' during internal operations.")

(defvar-local markdown-table-widget--pre-point nil
  "Buffer position recorded in `pre-command-hook' for row navigation.")

(defvar-local markdown-table-widget--isearch-temp-ov nil
  "Row overlay temporarily uncovered for the active `isearch' match.")

(defconst markdown-table-widget--down-motion-commands
  '(next-line
    next-logical-line
    evil-next-line
    evil-next-visual-line
    meow-next
    meow-next-expand)
  "Downward line-motion commands handled across rendered table widgets.")

(defconst markdown-table-widget--up-motion-commands
  '(previous-line
    previous-logical-line
    evil-previous-line
    evil-previous-visual-line
    meow-prev
    meow-prev-expand)
  "Upward line-motion commands handled across rendered table widgets.")

;;; Environment & geometry helpers

(defun markdown-table-widget--target-window ()
  "Return the preferred live window displaying the current buffer, or selected."
  (let ((sel (selected-window)))
    (if (and (window-live-p sel) (eq (window-buffer sel) (current-buffer)))
        sel
      (or (get-buffer-window (current-buffer) t)
          sel))))

(defun markdown-table-widget--window-graphic-p (&optional window)
  "Return non-nil if WINDOW (or target window) is on a graphical frame."
  (let ((win (or window (markdown-table-widget--target-window))))
    (and (window-live-p win)
         (display-graphic-p (window-frame win)))))

(defun markdown-table-widget--should-render-p (&optional window)
  "Return non-nil if widgets should render in WINDOW."
  (or (markdown-table-widget--window-graphic-p window)
      markdown-table-widget-enable-in-terminal))

(defun markdown-table-widget--display-state-key (&optional window)
  "Return a lightweight key capturing buffer display/markup-hiding state.
Optional WINDOW specifies the window used to measure line-number width."
  (let* ((win (or window (markdown-table-widget--target-window)))
         (graphic-p (markdown-table-widget--window-graphic-p win)))
    (list face-remapping-alist
          (bound-and-true-p markdown-ts-hide-markup)
          (bound-and-true-p markdown-hide-markup)
          (bound-and-true-p markdown-hide-urls)
          (bound-and-true-p display-line-numbers)
          (markdown-table-widget-layout-line-number-width
           win graphic-p (current-buffer))
          buffer-invisibility-spec)))

(defun markdown-table-widget--layout-key (&optional window)
  "Return a comparable key representing the layout geometry of WINDOW."
  (let* ((win (or window (markdown-table-widget--target-window)))
         (graphic-p (markdown-table-widget--window-graphic-p win))
         (body-w (if (window-live-p win)
                     (if graphic-p
                         (window-body-width win t)
                       (window-body-width win))
                   (frame-width)))
         (char-w (if (and graphic-p (window-live-p win))
                     (frame-char-width (window-frame win))
                   1))
         (scale (bound-and-true-p text-scale-mode-amount)))
    (list graphic-p body-w char-w scale
          (markdown-table-widget--display-state-key win))))

;;; Table record lifecycle helpers

(defun markdown-table-widget--reveal-on-point-mode ()
  "Return normalized auto-reveal mode: nil, `row', or `table'."
  (pcase markdown-table-widget-reveal-on-point
    ('nil nil)
    ('row 'row)
    (_ 'table)))

(defun markdown-table-widget--table-editing-p (tbl)
  "Return non-nil if TBL is currently revealed (full table or row-edit)."
  (or (markdown-table-widget--table-revealed-p tbl)
      (markdown-table-widget--table-row-edit-p tbl)))

(defun markdown-table-widget--row-overlay-covered-p (ov)
  "Return non-nil if row overlay OV is live and currently displaying a widget."
  (and ov
       (overlay-buffer ov)
       (not (overlay-get ov 'markdown-table-widget-row-uncovered))))

(defun markdown-table-widget--uncover-row-overlay (ov)
  "Hide widget display properties on row overlay OV to reveal raw source."
  (when (and ov (overlay-buffer ov)
             (not (overlay-get ov 'markdown-table-widget-row-uncovered)))
    (overlay-put ov 'markdown-table-widget-row-uncovered t)
    (overlay-put ov 'display nil)
    (overlay-put ov 'before-string nil)))

(defun markdown-table-widget--cover-row-overlay (ov)
  "Restore cached widget display properties on row overlay OV."
  (when (and ov (overlay-buffer ov)
             (overlay-get ov 'markdown-table-widget-row-uncovered))
    (overlay-put ov 'markdown-table-widget-row-uncovered nil)
    (unless (overlay-get ov 'markdown-table-widget-isearch-hidden)
      (overlay-put ov 'display
                   (overlay-get ov 'markdown-table-widget-orig-display))
      (overlay-put ov 'before-string
                   (overlay-get ov 'markdown-table-widget-orig-before)))))

(defun markdown-table-widget--set-table-keymap-enabled (tbl enabled)
  "Enable or disable the widget keymap on TBL according to ENABLED."
  (when-let* ((kov (markdown-table-widget--table-keymap-ov tbl)))
    (when (overlay-buffer kov)
      (overlay-put kov 'keymap (when enabled markdown-table-widget-map)))))

(defun markdown-table-widget--release-active-row-markers (tbl)
  "Release active-row boundary markers owned by TBL."
  (dolist (m (list (markdown-table-widget--table-active-row-start-marker tbl)
                   (markdown-table-widget--table-active-row-end-marker tbl)))
    (when (markerp m)
      (set-marker m nil)))
  (setf (markdown-table-widget--table-active-row-start-marker tbl) nil
        (markdown-table-widget--table-active-row-end-marker tbl) nil
        (markdown-table-widget--table-active-row-has-nl-p tbl) nil))

(defun markdown-table-widget--clear-row-edit-state (tbl)
  "Clear row-edit bookkeeping and markers on TBL without touching overlays."
  (markdown-table-widget--release-active-row-markers tbl)
  (setf (markdown-table-widget--table-row-edit-p tbl) nil
        (markdown-table-widget--table-active-row-ov tbl) nil
        (markdown-table-widget--table-active-row-dirty-p tbl) nil)
  (when (eq markdown-table-widget--row-edit-table tbl)
    (setq markdown-table-widget--row-edit-table nil)))

(defun markdown-table-widget--delete-table-overlays (tbl)
  "Delete all overlays belonging to TBL without freeing its markers."
  (when-let* ((kov (markdown-table-widget--table-keymap-ov tbl)))
    (when (overlay-buffer kov)
      (delete-overlay kov))
    (setf (markdown-table-widget--table-keymap-ov tbl) nil))
  (dolist (ov (markdown-table-widget--table-row-ovs tbl))
    (when (overlay-buffer ov)
      (delete-overlay ov)))
  (setf (markdown-table-widget--table-row-ovs tbl) nil))

(defun markdown-table-widget--destroy-table (tbl)
  "Delete all overlays and release all markers owned by TBL."
  (markdown-table-widget--clear-row-edit-state tbl)
  (markdown-table-widget--delete-table-overlays tbl)
  (dolist (m (list (markdown-table-widget--table-start-marker tbl)
                   (markdown-table-widget--table-end-marker tbl)
                   (markdown-table-widget--table-last-row-bol-marker tbl)))
    (when (markerp m)
      (set-marker m nil)))
  (setf (markdown-table-widget--table-start-marker tbl) nil
        (markdown-table-widget--table-end-marker tbl) nil
        (markdown-table-widget--table-last-row-bol-marker tbl) nil
        (markdown-table-widget--table-sticky-data tbl) nil)
  (when (eq markdown-table-widget--revealed-table tbl)
    (setq markdown-table-widget--revealed-table nil))
  (when (eq markdown-table-widget--suppressed-table tbl)
    (setq markdown-table-widget--suppressed-table nil)))

(defun markdown-table-widget--clear-all-tables ()
  "Destroy all managed table records and any stray widget overlays."
  (dolist (tbl markdown-table-widget--tables)
    (markdown-table-widget--destroy-table tbl))
  (setq markdown-table-widget--tables nil
        markdown-table-widget--revealed-table nil
        markdown-table-widget--row-edit-table nil
        markdown-table-widget--suppressed-table nil
        markdown-table-widget--isearch-temp-ov nil)
  ;; Defensive sweep for any orphaned overlays.
  (remove-overlays (point-min) (point-max) 'markdown-table-widget t))

(defun markdown-table-widget--table-bounds (tbl)
  "Return (START . END) buffer positions of TBL, or nil if invalid."
  (let ((s (markdown-table-widget--table-start-marker tbl))
        (e (markdown-table-widget--table-end-marker tbl)))
    (when (and (markerp s) (marker-buffer s)
               (markerp e) (marker-buffer e))
      (let ((sp (marker-position s))
            (ep (marker-position e)))
        (when (and sp ep (<= sp ep))
          (cons sp ep))))))

(defun markdown-table-widget--table-at-pos (pos)
  "Return the managed `markdown-table-widget--table' at POS, or nil."
  (or
   ;; Fast half-open overlay lookup first (`ov-start <= pos < ov-end').
   (cl-some (lambda (ov) (overlay-get ov 'markdown-table-widget-table))
            (overlays-at pos))
   ;; EOF without trailing newline: `pos' sits right at `overlay-end'.
   (when (and (> pos (point-min))
              (= pos (point-max))
              (not (eq (char-before pos) ?\n)))
     (cl-some (lambda (ov)
                (let ((tbl (overlay-get ov 'markdown-table-widget-table)))
                  (when (and tbl (= (overlay-end ov) pos))
                    tbl)))
              (overlays-at (1- pos))))
   ;; Check managed table bounds (covers revealed tables with no overlays).
   (cl-find-if (lambda (tbl)
                 (when-let* ((b (markdown-table-widget--table-bounds tbl)))
                   (and (<= (car b) pos) (<= pos (cdr b)))))
               markdown-table-widget--tables)))

(defun markdown-table-widget--row-overlay-only-at (tbl pos)
  "Return the row overlay of TBL covering POS in O(1), or nil."
  (or
   (cl-find-if (lambda (ov)
                 (and (eq (overlay-get ov 'markdown-table-widget-table) tbl)
                      (eq (overlay-get ov 'markdown-table-widget-role) 'row)))
               (overlays-at pos))
   (when (and (> pos (point-min))
              (= pos (point-max))
              (not (eq (char-before pos) ?\n)))
     (cl-find-if (lambda (ov)
                   (and (eq (overlay-get ov 'markdown-table-widget-table) tbl)
                        (eq (overlay-get ov 'markdown-table-widget-role) 'row)
                        (= (overlay-end ov) pos)))
                 (overlays-at (1- pos))))))

;;; Isearch integration

(defun markdown-table-widget--isearch-open (ov)
  "Reveal the table or row owning OV when `isearch' exits on a match."
  (when-let* ((tbl (and ov (overlay-buffer ov)
                        (overlay-get ov 'markdown-table-widget-table))))
    (unless (markdown-table-widget--table-revealed-p tbl)
      (let ((target-pos (if (and (<= (overlay-start ov) (point))
                                 (<= (point) (overlay-end ov)))
                            (point)
                          (overlay-start ov))))
        (cond
         ((markdown-table-widget--table-row-edit-p tbl)
          (if (markdown-table-widget--table-active-row-dirty-p tbl)
              (let ((b (markdown-table-widget--table-bounds tbl)))
                (markdown-table-widget--clear-row-edit-state tbl)
                (when b
                  (markdown-table-widget--reconcile-region (car b) (cdr b) nil))
                (when-let* ((new-tbl (markdown-table-widget--table-at-pos target-pos)))
                  (unless (markdown-table-widget--table-editing-p new-tbl)
                    (markdown-table-widget--enter-row-edit new-tbl target-pos nil))))
            (markdown-table-widget--switch-active-row tbl target-pos)))
         ((or (eq markdown-table-widget-edit-scope 'row)
              (eq (markdown-table-widget--reveal-on-point-mode) 'row))
          (markdown-table-widget--enter-row-edit tbl target-pos nil))
         (t
          (markdown-table-widget--reveal-table tbl nil)))))))

(defun markdown-table-widget--isearch-open-temporary (ov hide-p)
  "Temporarily reveal or re-hide OV during `isearch' stepping.
When HIDE-P is nil, temporarily expose the source text; when non-nil,
restore the widget display unless OV is uncovered for row editing."
  (when (and ov (overlay-buffer ov))
    (if hide-p
        (when (overlay-get ov 'markdown-table-widget-isearch-hidden)
          (overlay-put ov 'markdown-table-widget-isearch-hidden nil)
          (unless (overlay-get ov 'markdown-table-widget-row-uncovered)
            (overlay-put ov 'display
                         (overlay-get ov 'markdown-table-widget-orig-display))
            (overlay-put ov 'before-string
                         (overlay-get ov 'markdown-table-widget-orig-before))))
      (unless (overlay-get ov 'markdown-table-widget-isearch-hidden)
        (overlay-put ov 'markdown-table-widget-isearch-hidden t)
        (overlay-put ov 'display nil)
        (overlay-put ov 'before-string nil)))))

(defun markdown-table-widget--isearch-row-overlay-for-match ()
  "Return the covered row overlay for the current `isearch' match, or nil."
  (let* ((pt (point))
         (other (bound-and-true-p isearch-other-end))
         (pos (if (and (integerp other) (< other pt))
                  (1- pt)
                pt))
         (tbl (markdown-table-widget--table-at-pos pos)))
    (when (and tbl (not (markdown-table-widget--table-revealed-p tbl)))
      (let ((ov (markdown-table-widget--row-overlay-only-at tbl pos)))
        (when (markdown-table-widget--row-overlay-covered-p ov)
          ov)))))

(defun markdown-table-widget--isearch-update-post ()
  "Temporarily uncover a rendered row overlay when `isearch' lands inside it."
  (when markdown-table-widget-mode
    (let ((ov (markdown-table-widget--isearch-row-overlay-for-match))
          (prev markdown-table-widget--isearch-temp-ov))
      (when (and prev (not (eq prev ov)))
        (markdown-table-widget--isearch-open-temporary prev t)
        (setq markdown-table-widget--isearch-temp-ov nil))
      (when ov
        (markdown-table-widget--isearch-open-temporary ov nil)
        (setq markdown-table-widget--isearch-temp-ov ov)))))

(defun markdown-table-widget--isearch-end ()
  "Restore temporary `isearch' overlays on quit or reveal table on match exit."
  (when markdown-table-widget-mode
    (let ((prev markdown-table-widget--isearch-temp-ov))
      (setq markdown-table-widget--isearch-temp-ov nil)
      (if (bound-and-true-p isearch-mode-end-hook-quit)
          (when prev
            (markdown-table-widget--isearch-open-temporary prev t))
        (let* ((ov (or (markdown-table-widget--isearch-row-overlay-for-match)
                       (and prev (overlay-buffer prev)
                            (<= (overlay-start prev) (point))
                            (<= (point) (overlay-end prev))
                            prev))))
          (when (and prev (not (eq prev ov)))
            (markdown-table-widget--isearch-open-temporary prev t))
          (when ov
            (markdown-table-widget--isearch-open ov)
            ;; Clear `isearch-hidden' on `ov' cleanly without re-covering it
            ;; if `--isearch-open' left it uncovered for row-edit mode.
            (markdown-table-widget--isearch-open-temporary ov t)))))))

;;; Rendering a parsed table into overlays

(defun markdown-table-widget--make-row-overlay (beg eol before-str tbl
                                                    &optional row-idx)
  "Create a row display overlay for line [BEG, EOL] with BEFORE-STR for TBL.
Optional ROW-IDX stores the 0-based row index on the overlay for O(1)
row-index lookup.  Includes the trailing newline (when present) inside
the overlay and replaces the entire source row with a freshly allocated
single-character `display' string (`\"\\n\"' or `\" \"'), adapting the
overlay technique from Yibie's `org-table-widget'.  This makes every
table row a single atomic stop for `forward-char' and `backward-char'
while `before-string' renders pixel-aligned content."
  (let* ((ov-end (if (and (< eol (point-max))
                          (eq (char-after eol) ?\n))
                     (1+ eol)
                   eol))
         (ov (make-overlay beg ov-end nil t nil))
         (str (copy-sequence before-str))
         ;; Each row must own a distinct string object: redisplay compares
         ;; adjacent `display' strings with `eq' and would otherwise merge
         ;; neighboring rows into one stretch.
         (disp (copy-sequence (if (and (> ov-end beg)
                                       (eq (char-before ov-end) ?\n))
                                  "\n"
                                " "))))
    ;; Pin the visual cursor to the left edge of the rendered row.
    (when (> (length str) 0)
      (put-text-property 0 1 'cursor t str))
    (overlay-put ov 'markdown-table-widget t)
    (overlay-put ov 'markdown-table-widget-role 'row)
    (overlay-put ov 'markdown-table-widget-table tbl)
    (when (integerp row-idx)
      (overlay-put ov 'markdown-table-widget-row-index row-idx))
    (overlay-put ov 'markdown-table-widget-orig-before str)
    (overlay-put ov 'markdown-table-widget-orig-display disp)
    (overlay-put ov 'before-string str)
    (overlay-put ov 'display disp)
    (overlay-put ov 'evaporate t)
    (overlay-put ov 'priority markdown-table-widget-overlay-priority)
    ov))

(defun markdown-table-widget--ensure-table-fontified (parsed)
  "Ensure font-lock has fontified only the buffer span of PARSED."
  (when (and font-lock-mode (fboundp 'font-lock-ensure))
    (let ((fbeg (max (point-min) (markdown-table-widget-parsed-table-start parsed)))
          (fend (min (point-max) (markdown-table-widget-parsed-table-end parsed))))
      (when (< fbeg fend)
        (let ((markdown-table-widget--inhibit-change t))
          (font-lock-ensure fbeg fend))))))

(defun markdown-table-widget--create-table-record (parsed &optional window
                                                          revealed-only)
  "Create a managed `markdown-table-widget--table' from PARSED for WINDOW.
When REVEALED-ONLY is non-nil, create the record without display overlays
in revealed state."
  (let* ((start (markdown-table-widget-parsed-table-start parsed))
         (end (markdown-table-widget-parsed-table-end parsed))
         (header (markdown-table-widget-parsed-table-header parsed))
         (rows (markdown-table-widget-parsed-table-rows parsed))
         (delim-bol (markdown-table-widget-parsed-row-delim-bol header))
         (delim-eol (markdown-table-widget-parsed-row-delim-eol header))
         (last-row-bol (if rows
                           (markdown-table-widget-parsed-row-bol (car (last rows)))
                         delim-bol))
         (s-mark (copy-marker start nil))
         (e-mark (copy-marker end t))
         (l-mark (copy-marker last-row-bol nil))
         (tbl (markdown-table-widget--table-create
               :start-marker s-mark
               :end-marker e-mark
               :last-row-bol-marker l-mark
               :has-data-rows-p (and rows t)
               :revealed-p (and revealed-only t))))
    (unless revealed-only
      (markdown-table-widget--ensure-table-fontified parsed)
      (let* ((win (or window (markdown-table-widget--target-window)))
             (graphic-p (markdown-table-widget--window-graphic-p win))
             (opts (markdown-table-widget-layout-opts-create
                    :window win
                    :graphic-p graphic-p
                    :use-unicode-borders markdown-table-widget-use-unicode-borders
                    :zebra-stripe markdown-table-widget-zebra-stripe
                    :row-separator markdown-table-widget-row-separator
                    :wrap-columns markdown-table-widget-wrap-columns
                    :max-width-fraction markdown-table-widget-max-width-fraction
                    :cell-padding markdown-table-widget-cell-padding
                    :header-face 'markdown-table-widget-header
                    :border-face 'markdown-table-widget-border
                    :zebra-face 'markdown-table-widget-zebra))
             (extracted (markdown-table-widget-parse-extract-table
                         parsed
                         markdown-table-widget-cell-properties
                         markdown-table-widget-unescape-pipes
                         markdown-table-widget-fontify-inline
                         markdown-table-widget-render-br))
             (header-cells (car extracted))
             (data-cells (cdr extracted))
             (first-prefix (markdown-table-widget-parse-extract-prefix header))
             (cont-prefix (markdown-table-widget-parsed-table-cont-prefix parsed))
             (rendered (markdown-table-widget-layout-render
                        header-cells data-cells
                        (markdown-table-widget-parsed-table-alignments parsed)
                        first-prefix cont-prefix opts))
             (row-ovs nil)
             ;; Include the final newline (when present) in the keymap overlay so
             ;; pressing `e' works both at bol and eol of every row without
             ;; leaking onto the line following the table.
             (keymap-end (if (and (< end (point-max))
                                  (eq (char-after end) ?\n))
                             (1+ end)
                           end))
             (kov (make-overlay start keymap-end nil t nil)))
        (overlay-put kov 'markdown-table-widget t)
        (overlay-put kov 'markdown-table-widget-role 'keymap)
        (overlay-put kov 'markdown-table-widget-table tbl)
        (overlay-put kov 'keymap markdown-table-widget-map)
        (overlay-put kov 'evaporate t)
        (overlay-put kov 'priority markdown-table-widget-overlay-priority)
        ;; Header row overlay.
        (push (markdown-table-widget--make-row-overlay
               (markdown-table-widget-parsed-row-bol header)
               (markdown-table-widget-parsed-row-eol header)
               (markdown-table-widget-rendered-header-string rendered)
               tbl 0)
              row-ovs)
        ;; Delimiter / separator row overlay (1-to-1 with the source line).
        (push (markdown-table-widget--make-row-overlay
               delim-bol
               delim-eol
               (markdown-table-widget-rendered-separator-string rendered)
               tbl 1)
              row-ovs)
        ;; Data row overlays.
        (let ((row-idx 2))
          (cl-mapc
           (lambda (prow rstr)
             (push (markdown-table-widget--make-row-overlay
                    (markdown-table-widget-parsed-row-bol prow)
                    (markdown-table-widget-parsed-row-eol prow)
                    rstr
                    tbl row-idx)
                   row-ovs)
             (setq row-idx (1+ row-idx)))
           rows
           (markdown-table-widget-rendered-row-strings rendered)))
        (setf (markdown-table-widget--table-keymap-ov tbl) kov
              (markdown-table-widget--table-row-ovs tbl) (nreverse row-ovs)
              (markdown-table-widget--table-sticky-header tbl)
              (markdown-table-widget-rendered-sticky-header rendered)
              (markdown-table-widget--table-sticky-data tbl)
              (markdown-table-widget-rendered-sticky-data rendered))))
    tbl))

(defun markdown-table-widget--sort-tables ()
  "Sort `markdown-table-widget--tables' by ascending start position."
  (setq markdown-table-widget--tables
        (sort (cl-delete-if-not #'markdown-table-widget--table-bounds
                                markdown-table-widget--tables)
              (lambda (a b)
                (< (car (markdown-table-widget--table-bounds a))
                   (car (markdown-table-widget--table-bounds b)))))))

;;; Reveal & reconciliation

(defun markdown-table-widget--set-active-row-markers (tbl ov)
  "Point TBL's active-row boundary markers at row overlay OV."
  (let* ((beg (overlay-start ov))
         (end (overlay-end ov))
         (has-nl (and (> end beg) (eq (char-before end) ?\n)))
         (sm (markdown-table-widget--table-active-row-start-marker tbl))
         (em (markdown-table-widget--table-active-row-end-marker tbl)))
    (if (markerp sm)
        (set-marker sm beg)
      (setq sm (copy-marker beg nil))
      (setf (markdown-table-widget--table-active-row-start-marker tbl) sm))
    (set-marker-insertion-type sm nil)
    (if (markerp em)
        (set-marker em end)
      (setq em (copy-marker end (not has-nl)))
      (setf (markdown-table-widget--table-active-row-end-marker tbl) em))
    (set-marker-insertion-type em (not has-nl))
    (setf (markdown-table-widget--table-active-row-has-nl-p tbl) has-nl)))

(defun markdown-table-widget--active-row-bounds (tbl)
  "Return (START . END) of TBL's active row span, or nil if invalid."
  (let ((sm (markdown-table-widget--table-active-row-start-marker tbl))
        (em (markdown-table-widget--table-active-row-end-marker tbl)))
    (when (and (markerp sm) (marker-buffer sm)
               (markerp em) (marker-buffer em))
      (let ((sp (marker-position sm))
            (ep (marker-position em)))
        (when (and sp ep (<= sp ep))
          (cons sp ep))))))

(defun markdown-table-widget--finish-other-editing-table (target-tbl)
  "Reconcile or exit any open revealed/row-edit table other than TARGET-TBL.
Return non-nil if a reconciliation ran (in which case an adjacent
TARGET-TBL may have been recreated)."
  (let ((reconciled nil))
    (when (and markdown-table-widget--revealed-table
               (not (eq markdown-table-widget--revealed-table target-tbl)))
      (let* ((other markdown-table-widget--revealed-table)
             (b (markdown-table-widget--table-bounds other)))
        (setq markdown-table-widget--revealed-table nil)
        (if b
            (markdown-table-widget--reconcile-region (car b) (cdr b) nil)
          (markdown-table-widget--render-buffer nil))
        (setq reconciled t)))
    (when (and markdown-table-widget--row-edit-table
               (not (eq markdown-table-widget--row-edit-table target-tbl)))
      (let ((other markdown-table-widget--row-edit-table))
        (if (markdown-table-widget--table-active-row-dirty-p other)
            (let ((b (markdown-table-widget--table-bounds other)))
              (markdown-table-widget--clear-row-edit-state other)
              (if b
                  (markdown-table-widget--reconcile-region (car b) (cdr b) nil)
                (markdown-table-widget--render-buffer nil))
              (setq reconciled t))
          (markdown-table-widget--exit-row-edit other t))))
    reconciled))

(defun markdown-table-widget--enter-row-edit (tbl pos &optional snap-point no-sticky)
  "Enter row-level edit mode on TBL uncovering the row covering POS.
When SNAP-POINT is non-nil and point sits at end-of-line, place point at
the row's start.  When NO-STICKY is non-nil, skip refreshing the sticky
header (caller will update it)."
  (when (markdown-table-widget--finish-other-editing-table tbl)
    (setq tbl (markdown-table-widget--table-at-pos pos)))
  (when-let* ((ov (and tbl (markdown-table-widget--row-overlay-only-at tbl pos))))
    (markdown-table-widget--set-table-keymap-enabled tbl nil)
    (markdown-table-widget--uncover-row-overlay ov)
    (markdown-table-widget--set-active-row-markers tbl ov)
    (setf (markdown-table-widget--table-row-edit-p tbl) t
          (markdown-table-widget--table-active-row-ov tbl) ov
          (markdown-table-widget--table-active-row-dirty-p tbl) nil)
    (setq markdown-table-widget--row-edit-table tbl)
    (when (and snap-point (eolp))
      (goto-char (line-beginning-position)))
    (unless no-sticky
      (markdown-table-widget--update-sticky-header))
    t))

(defun markdown-table-widget--switch-active-row (tbl pos)
  "Switch TBL's uncovered active row to the row at POS in O(1) time."
  (when-let* ((new-ov (markdown-table-widget--row-overlay-only-at tbl pos)))
    (let ((old-ov (markdown-table-widget--table-active-row-ov tbl)))
      (unless (eq old-ov new-ov)
        (when old-ov
          (markdown-table-widget--cover-row-overlay old-ov))
        (markdown-table-widget--uncover-row-overlay new-ov)
        (markdown-table-widget--set-active-row-markers tbl new-ov)
        (setf (markdown-table-widget--table-active-row-ov tbl) new-ov)))
    t))

(defun markdown-table-widget--exit-row-edit (tbl &optional no-sticky)
  "Exit row-level edit mode on unmodified TBL in O(1) time.
When NO-STICKY is non-nil, skip refreshing the sticky header."
  (when-let* ((old-ov (markdown-table-widget--table-active-row-ov tbl)))
    (markdown-table-widget--cover-row-overlay old-ov))
  (markdown-table-widget--set-table-keymap-enabled tbl t)
  (markdown-table-widget--clear-row-edit-state tbl)
  (unless no-sticky
    (markdown-table-widget--update-sticky-header)))

(defun markdown-table-widget--reveal-table (tbl &optional snap-point)
  "Reveal the raw Markdown source for managed table TBL.
When SNAP-POINT is non-nil and point sits at a row's end (for example
after invisibility adjustment), place point cleanly at that row's start."
  (let ((tb (markdown-table-widget--table-bounds tbl)))
    (when (markdown-table-widget--finish-other-editing-table tbl)
      (setq tbl (or (and tb (markdown-table-widget--table-at-pos (car tb)))
                    (markdown-table-widget--table-at-pos (point))))))
  (when tbl
    (when (eq markdown-table-widget--row-edit-table tbl)
      (markdown-table-widget--clear-row-edit-state tbl))
    (markdown-table-widget--delete-table-overlays tbl)
    (setf (markdown-table-widget--table-revealed-p tbl) t)
    (setq markdown-table-widget--revealed-table tbl)
    (when (and snap-point (eolp))
      (goto-char (line-beginning-position)))
    (markdown-table-widget--update-sticky-header)))

(defun markdown-table-widget--line-blank-p (bol eol)
  "Return non-nil if [BOL, EOL) contains only horizontal whitespace."
  (save-excursion
    (goto-char bol)
    (= (skip-chars-forward " \t\r" eol) (- eol bol))))

(defun markdown-table-widget--point-still-in-active-row-p (tbl pos)
  "Return non-nil if POS is still inside TBL's intact active row span."
  (when-let* ((rb (markdown-table-widget--active-row-bounds tbl))
              (tb (markdown-table-widget--table-bounds tbl)))
    (let* ((rs (car rb))
           (re (cdr rb))
           (has-nl (markdown-table-widget--table-active-row-has-nl-p tbl))
           (ts (car tb))
           (te (cdr tb)))
      ;; Structural integrity check: if edits merged the active row with
      ;; an adjacent covered row or deleted its trailing newline, force
      ;; immediate reconciliation.
      (when (and (or (= rs (point-min))
                     (eq (char-before rs) ?\n))
                 (if has-nl
                     (and (< rs re)
                          (eq (char-before re) ?\n))
                   t))
        ;; Half-open [rs, re) when newline-terminated; closed [rs, re] at EOF.
        (when (and (<= rs pos)
                   (if has-nl (< pos re) (<= pos re)))
          ;; Exit cleanly at table bottom after a blank separating line
          ;; (e.g., user pressed RET twice to start a new paragraph).
          (save-excursion
            (goto-char pos)
            (let* ((bol (line-beginning-position))
                   (eol (line-end-position))
                   (at-bottom (>= eol te))
                   (prev-blank
                    (and (> bol ts)
                         (save-excursion
                           (goto-char bol)
                           (and (zerop (forward-line -1))
                                (>= (line-beginning-position) ts)
                                (markdown-table-widget--line-blank-p
                                 (line-beginning-position)
                                 (line-end-position)))))))
              (not (and at-bottom prev-blank)))))))))

(defun markdown-table-widget--point-still-in-revealed-p (tbl pos)
  "Return non-nil if POS is still inside or extending revealed table TBL.
Allows typing a new row (including blockquote `> ...' or borderless rows
before typing `|') immediately after the last row, while exiting cleanly
once point moves outside [START, END] or past a blank separating line at
the bottom of the table."
  (when-let* ((bounds (markdown-table-widget--table-bounds tbl)))
    (let ((s (car bounds))
          (e (cdr bounds)))
      (when (and (<= s pos) (<= pos e))
        (save-excursion
          (goto-char pos)
          (let* ((bol (line-beginning-position))
                 (eol (line-end-position))
                 (at-bottom (>= eol e))
                 (cur-blank (markdown-table-widget--line-blank-p bol eol))
                 (prev-blank
                  (and (> bol s)
                       (save-excursion
                         (goto-char bol)
                         (and (zerop (forward-line -1))
                              (>= (line-beginning-position) s)
                              (markdown-table-widget--line-blank-p
                               (line-beginning-position)
                               (line-end-position)))))))
            (cond
             ;; Still above the bottom of the revealed span (e.g. editing
             ;; existing rows or splitting the table in the middle).
             ((not at-bottom) t)
             ;; At bottom after a blank separating line (user hit RET twice or
             ;; started a new paragraph after a blank line): exited table!
             (prev-blank nil)
             ;; Single blank line right after a non-blank row (user pressed RET
             ;; once to add a new row), or actively typing the new row: stay!
             (cur-blank (> bol s))
             (t t))))))))

(defun markdown-table-widget--extend-row-edit-to-line (tbl last-row-pos pos)
  "Enter row-edit on TBL's last row at LAST-ROW-POS and extend through POS.
Used across relayout/reconcile when point sits on a newly opened blank
row immediately following TBL's last parsed line."
  (when (markdown-table-widget--enter-row-edit tbl last-row-pos nil t)
    (let* ((new-eol (save-excursion
                      (goto-char pos)
                      (line-end-position)))
           (has-nl (and (< new-eol (point-max))
                        (eq (char-after new-eol) ?\n)))
           (new-re (if has-nl (1+ new-eol) new-eol))
           (em (markdown-table-widget--table-active-row-end-marker tbl)))
      (set-marker (markdown-table-widget--table-end-marker tbl) new-eol)
      (when (markerp em)
        (set-marker em new-re)
        (set-marker-insertion-type em (not has-nl)))
      (setf (markdown-table-widget--table-active-row-has-nl-p tbl) has-nl
            (markdown-table-widget--table-active-row-dirty-p tbl) t))
    t))

(defun markdown-table-widget--reconcile-region (beg end
                                                &optional keep-revealed-at-point
                                                reveal-edited-at-point)
  "Re-parse and re-render all tables overlapping [BEG, END).
When KEEP-REVEALED-AT-POINT is non-nil, preserve revealed or row-edit
state for any table containing point that was already open (or when
`markdown-table-widget-reveal-on-point' is enabled).
When REVEAL-EDITED-AT-POINT is non-nil and the dirty range [BEG, END]
contains point, leave a table containing point (or whose newly opened
row immediately follows its bottom line at point) revealed until point
leaves it so typing a brand-new table does not collapse under point."
  (when (and markdown-table-widget-mode
             (markdown-table-widget--should-render-p))
    (save-match-data
      (let* ((pmin (point-min))
             (pmax (point-max))
             (win (markdown-table-widget--target-window))
             (pt (point))
             (rop-mode (markdown-table-widget--reveal-on-point-mode))
             (prev-rev markdown-table-widget--revealed-table)
             (prev-rev-bounds (and prev-rev
                                   (markdown-table-widget--table-bounds prev-rev)))
             (preserve-rev (and keep-revealed-at-point
                                prev-rev-bounds
                                (<= (car prev-rev-bounds) pt)
                                (<= pt (cdr prev-rev-bounds))))
             (prev-row-edit markdown-table-widget--row-edit-table)
             (prev-row-bounds (and prev-row-edit
                                   (markdown-table-widget--table-bounds prev-row-edit)))
             (preserve-row-edit (and keep-revealed-at-point
                                     prev-row-bounds
                                     (<= (car prev-row-bounds) pt)
                                     (<= pt (cdr prev-row-bounds))))
             (prev-sup markdown-table-widget--suppressed-table)
             (prev-sup-bounds (and prev-sup
                                   (markdown-table-widget--table-bounds prev-sup)))
             (preserve-suppressed (and keep-revealed-at-point
                                       prev-sup-bounds
                                       (<= (car prev-sup-bounds) pt)
                                       (<= pt (cdr prev-sup-bounds))))
             (dirty-has-point (and reveal-edited-at-point
                                   (<= beg pt) (<= pt end)))
             (exp-beg (save-excursion
                        (goto-char (max pmin (min beg pmax)))
                        (forward-line -2)
                        (max pmin (line-beginning-position))))
             (exp-end (save-excursion
                        (goto-char (max pmin (min end pmax)))
                        (forward-line 2)
                        (min pmax (line-end-position)))))
        ;; Expand [exp-beg, exp-end] to cover overlapping managed tables
        ;; lying strictly within the accessible (narrowed) region.
        (let ((changed t))
          (while changed
            (setq changed nil)
            (dolist (tbl markdown-table-widget--tables)
              (when-let* ((b (markdown-table-widget--table-bounds tbl)))
                (when (and (>= (car b) pmin)
                           (<= (cdr b) pmax)
                           (<= (car b) exp-end)
                           (>= (cdr b) exp-beg))
                  (when (< (car b) exp-beg)
                    (setq exp-beg (car b) changed t))
                  (when (> (cdr b) exp-end)
                    (setq exp-end (cdr b) changed t)))))))
        ;; Remove managed tables overlapping [exp-beg, exp-end] (keeping
        ;; tables that extend outside the narrowed region untouched), and
        ;; remember which overlapping tables were already rendered.
        (let ((kept nil)
              (prev-rendered-bounds nil))
          (dolist (tbl markdown-table-widget--tables)
            (let ((b (markdown-table-widget--table-bounds tbl)))
              (if (or (null b)
                      (and (>= (car b) pmin)
                           (<= (cdr b) pmax)
                           (<= (car b) exp-end)
                           (>= (cdr b) exp-beg)))
                  (progn
                    (when (and b (not (markdown-table-widget--table-revealed-p tbl)))
                      (push b prev-rendered-bounds))
                    (markdown-table-widget--destroy-table tbl))
                (push tbl kept))))
          (setq markdown-table-widget--tables (nreverse kept))
          ;; Parse and render all valid tables in [exp-beg, exp-end].
          (let ((gc-cons-threshold
                 (if (> (- exp-end exp-beg) 8192)
                     (max gc-cons-threshold (* 64 1024 1024))
                   gc-cons-threshold))
                (parsed-tables (markdown-table-widget-parse-tables exp-beg exp-end)))
            (dolist (parsed parsed-tables)
              (let* ((ps (markdown-table-widget-parsed-table-start parsed))
                     (pe (markdown-table-widget-parsed-table-end parsed))
                     ;; Skip if it overlaps a kept table outside our range.
                     (overlaps-kept
                      (cl-some (lambda (tbl)
                                 (when-let* ((b (markdown-table-widget--table-bounds tbl)))
                                   (and (<= (car b) pe) (>= (cdr b) ps))))
                               markdown-table-widget--tables)))
                (unless overlaps-kept
                  (let* ((pt-in-table (and (<= ps pt) (<= pt pe)))
                         (suppressed-here (and preserve-suppressed pt-in-table))
                         (pt-immediately-below
                          (and (< pe pmax)
                               (eq (char-after pe) ?\n)
                               (> pt pe)
                               (save-excursion
                                 (goto-char pt)
                                 (= (line-beginning-position) (1+ pe)))))
                         (pt-on-preserved-row-new-line
                          (and preserve-row-edit
                               pt-immediately-below
                               (<= (car prev-row-bounds) ps)
                               (<= pe (cdr prev-row-bounds))))
                         (pt-on-preserved-rev-new-line
                          (and preserve-rev
                               pt-immediately-below
                               (<= (car prev-rev-bounds) ps)
                               (<= pe (cdr prev-rev-bounds))))
                         (table-touched-or-new
                          (and dirty-has-point
                               (or (not (member (cons ps pe) prev-rendered-bounds))
                                   (and (<= beg pe) (>= end ps)))))
                         (pt-on-next-new-row
                          (and (not pt-on-preserved-row-new-line)
                               (or pt-on-preserved-rev-new-line
                                   (and table-touched-or-new
                                        pt-immediately-below))))
                         (reveal-full-now
                          (or (and keep-revealed-at-point
                                   pt-in-table
                                   (not suppressed-here)
                                   (or preserve-rev
                                       (and (not preserve-row-edit)
                                            (or (eq rop-mode 'table)
                                                dirty-has-point))))
                              pt-on-next-new-row))
                         (reveal-row-now
                          (and (not reveal-full-now)
                               (not suppressed-here)
                               keep-revealed-at-point
                               (or (and pt-in-table
                                        (or preserve-row-edit
                                            (eq rop-mode 'row)))
                                   pt-on-preserved-row-new-line)))
                         (tbl (markdown-table-widget--create-table-record
                               parsed win reveal-full-now)))
                    (when (and reveal-full-now pt-on-next-new-row)
                      (let ((new-end
                             (save-excursion
                               (goto-char pt)
                               (let ((eol (line-end-position)))
                                 (if (markdown-table-widget--line-blank-p pt eol)
                                     eol
                                   pt)))))
                        (set-marker (markdown-table-widget--table-end-marker tbl)
                                    new-end)))
                    (push tbl markdown-table-widget--tables)
                    (cond
                     (suppressed-here
                      (setq markdown-table-widget--suppressed-table tbl))
                     (reveal-full-now
                      (setq markdown-table-widget--revealed-table tbl))
                     (pt-on-preserved-row-new-line
                      (markdown-table-widget--extend-row-edit-to-line tbl pe pt))
                     (reveal-row-now
                      (markdown-table-widget--enter-row-edit tbl pt nil t)))))))))
        ;; If pending `after-change' edits lie completely inside the region we
        ;; just reconciled, discard them and cancel the idle timer so a stale
        ;; flush cannot fire later mid-edit.
        (when markdown-table-widget--dirty-region
          (let* ((bm (car markdown-table-widget--dirty-region))
                 (em (cdr markdown-table-widget--dirty-region))
                 (dbeg (and (markerp bm) (marker-buffer bm) (marker-position bm)))
                 (dend (and (markerp em) (marker-buffer em) (marker-position em))))
            (when (or (null dbeg) (null dend)
                      (and (>= dbeg exp-beg) (<= dend exp-end)))
              (markdown-table-widget--clear-dirty-region)
              (when (timerp markdown-table-widget--change-timer)
                (cancel-timer markdown-table-widget--change-timer)
                (setq markdown-table-widget--change-timer nil)))))
        (markdown-table-widget--sort-tables)
        (markdown-table-widget--update-sticky-header)))))

(defun markdown-table-widget--render-buffer (&optional keep-revealed-at-point
                                                       preserve-revealed)
  "Clear and render all Markdown tables in the current buffer.
When KEEP-REVEALED-AT-POINT is non-nil and auto-reveal on point is
enabled, leave the table (or active row) containing point revealed.
When PRESERVE-REVEALED is non-nil, also preserve any currently revealed
or row-edited table containing point even when
`markdown-table-widget-reveal-on-point' is nil."
  (let* ((pt (point))
         (pmax (point-max))
         (rop-mode (markdown-table-widget--reveal-on-point-mode))
         (prev-rev-bounds (and preserve-revealed
                               markdown-table-widget--revealed-table
                               (markdown-table-widget--table-bounds
                                markdown-table-widget--revealed-table)))
         (keep-explicit-full (and prev-rev-bounds
                                  (<= (car prev-rev-bounds) pt)
                                  (<= pt (cdr prev-rev-bounds))))
         (prev-row-bounds (and preserve-revealed
                               markdown-table-widget--row-edit-table
                               (markdown-table-widget--table-bounds
                                markdown-table-widget--row-edit-table)))
         (keep-explicit-row (and prev-row-bounds
                                 (<= (car prev-row-bounds) pt)
                                 (<= pt (cdr prev-row-bounds))))
         (prev-sup-bounds (and preserve-revealed
                               markdown-table-widget--suppressed-table
                               (markdown-table-widget--table-bounds
                                markdown-table-widget--suppressed-table)))
         (keep-suppressed (and prev-sup-bounds
                               (<= (car prev-sup-bounds) pt)
                               (<= pt (cdr prev-sup-bounds)))))
    (markdown-table-widget--clear-all-tables)
    (setq markdown-table-widget--last-display-state
          (markdown-table-widget--display-state-key))
    (when (and markdown-table-widget-mode
               (markdown-table-widget--should-render-p))
      (save-match-data
        (let ((gc-cons-threshold (max gc-cons-threshold (* 64 1024 1024)))
              (win (markdown-table-widget--target-window)))
          (setq markdown-table-widget--last-layout-key
                (markdown-table-widget--layout-key win))
          (let ((parsed-tables (markdown-table-widget-parse-tables
                                (point-min) (point-max))))
            (dolist (parsed parsed-tables)
              (let* ((ps (markdown-table-widget-parsed-table-start parsed))
                     (pe (markdown-table-widget-parsed-table-end parsed))
                     (pt-in (and (<= ps pt) (<= pt pe)))
                     (suppressed-here (and keep-suppressed pt-in))
                     (pt-immediately-below
                      (and (< pe pmax)
                           (eq (char-after pe) ?\n)
                           (> pt pe)
                           (save-excursion
                             (goto-char pt)
                             (= (line-beginning-position) (1+ pe)))))
                     (pt-on-preserved-full-new-line
                      (and keep-explicit-full
                           pt-immediately-below
                           (<= (car prev-rev-bounds) ps)
                           (<= pe (cdr prev-rev-bounds))))
                     (pt-on-preserved-row-new-line
                      (and keep-explicit-row
                           pt-immediately-below
                           (<= (car prev-row-bounds) ps)
                           (<= pe (cdr prev-row-bounds))))
                     (reveal-full-now
                      (or pt-on-preserved-full-new-line
                          (and pt-in (not suppressed-here)
                               (or keep-explicit-full
                                   (and keep-revealed-at-point
                                        (eq rop-mode 'table)
                                        (not keep-explicit-row))))))
                     (reveal-row-now
                      (and (not reveal-full-now)
                           (not suppressed-here)
                           (or pt-on-preserved-row-new-line
                               (and pt-in
                                    (or keep-explicit-row
                                        (and keep-revealed-at-point
                                             (eq rop-mode 'row)))))))
                     (tbl (markdown-table-widget--create-table-record
                           parsed win reveal-full-now)))
                (when pt-on-preserved-full-new-line
                  (let ((new-end
                         (save-excursion
                           (goto-char pt)
                           (let ((eol (line-end-position)))
                             (if (markdown-table-widget--line-blank-p pt eol)
                                 eol
                               pt)))))
                    (set-marker (markdown-table-widget--table-end-marker tbl)
                                new-end)))
                (push tbl markdown-table-widget--tables)
                (cond
                 (suppressed-here
                  (setq markdown-table-widget--suppressed-table tbl))
                 (reveal-full-now
                  (setq markdown-table-widget--revealed-table tbl))
                 (pt-on-preserved-row-new-line
                  (markdown-table-widget--extend-row-edit-to-line tbl pe pt))
                 (reveal-row-now
                  (markdown-table-widget--enter-row-edit tbl pt nil t))))))
          (markdown-table-widget--sort-tables)))))
  (markdown-table-widget--update-sticky-header))

;;; Sticky header (`header-line-format')

(defun markdown-table-widget--render-sticky-for-window (tbl window)
  "Build the sticky header string of TBL tailored for WINDOW."
  (let* ((sdata (markdown-table-widget--table-sticky-data tbl))
         (graphic-p (markdown-table-widget--window-graphic-p window))
         (lnum-w (markdown-table-widget-layout-line-number-width
                  window graphic-p (current-buffer)))
         (lmargin (or (car (window-margins window)) 0))
         (hscroll (window-hscroll window)))
    (if sdata
        (markdown-table-widget-layout-render-sticky-from-data
         sdata lnum-w lmargin hscroll)
      (markdown-table-widget--table-sticky-header tbl))))

(defun markdown-table-widget--find-sticky-table-for-window (window &optional win-start)
  "Return the rendered table needing a sticky header in WINDOW, or nil.
Optional WIN-START overrides `(window-start window)' (used from
`window-scroll-functions')."
  (when (and markdown-table-widget-mode
             markdown-table-widget-sticky-header
             (window-live-p window)
             (eq (window-buffer window) (current-buffer)))
    (let ((wstart (or win-start (window-start window))))
      (cl-find-if
       (lambda (tbl)
         (and (not (markdown-table-widget--table-revealed-p tbl))
              (markdown-table-widget--table-has-data-rows-p tbl)
              (when-let* ((b (markdown-table-widget--table-bounds tbl))
                          (lmark (markdown-table-widget--table-last-row-bol-marker tbl))
                          (last-bol (and (markerp lmark)
                                         (marker-buffer lmark)
                                         (marker-position lmark))))
                ;; Header scrolled off above `wstart', and at least the final
                ;; data row's overlay (`last-bol')—or newly appended rows in
                ;; row-edit mode—is still visible at/below `wstart'.
                (and (< (car b) wstart)
                     (or (<= wstart last-bol)
                         (and (markdown-table-widget--table-row-edit-p tbl)
                              (< wstart (cdr b))))))))
       markdown-table-widget--tables))))

(defun markdown-table-widget--eval-header-line ()
  "Evaluate `header-line-format' for the currently redisplayed window."
  (or (window-parameter nil 'markdown-table-widget-sticky-header)
      markdown-table-widget--saved-header-line))

(defun markdown-table-widget--restore-header-line ()
  "Restore the buffer's original `header-line-format' and clear window params."
  (dolist (win (get-buffer-window-list (current-buffer) nil t))
    (when (window-live-p win)
      (set-window-parameter win 'markdown-table-widget-sticky-header nil)
      (set-window-parameter win 'markdown-table-widget-sticky-start nil)))
  (when markdown-table-widget--header-line-active
    (setq-local header-line-format markdown-table-widget--saved-header-line)
    (setq markdown-table-widget--header-line-active nil)))

(defun markdown-table-widget--update-sticky-header (&optional window win-start)
  "Update sticky header state for WINDOW (or all windows showing this buffer).
Optional WIN-START supplies the new start position for WINDOW."
  (if (not (and markdown-table-widget-mode
                markdown-table-widget-sticky-header
                markdown-table-widget--tables))
      (markdown-table-widget--restore-header-line)
    (let ((wins (if (and (window-live-p window)
                         (eq (window-buffer window) (current-buffer)))
                    (list window)
                  (get-buffer-window-list (current-buffer) nil t))))
      (dolist (win wins)
        (let* ((ws (if (eq win window) win-start nil))
               (tbl (markdown-table-widget--find-sticky-table-for-window win ws))
               (str (when tbl
                      (markdown-table-widget--render-sticky-for-window tbl win))))
          (set-window-parameter win 'markdown-table-widget-sticky-header str)
          (set-window-parameter
           win 'markdown-table-widget-sticky-start
           (and tbl (markdown-table-widget--table-start-marker tbl)))))
      ;; Enable `header-line-format' only when at least one window needs it.
      (let ((any-active
             (cl-some (lambda (w)
                        (and (window-live-p w)
                             (window-parameter
                              w 'markdown-table-widget-sticky-header)))
                      (get-buffer-window-list (current-buffer) nil t))))
        (if any-active
            (unless markdown-table-widget--header-line-active
              (setq markdown-table-widget--saved-header-line header-line-format
                    markdown-table-widget--header-line-active t)
              (setq-local header-line-format
                          '(:eval (markdown-table-widget--eval-header-line))))
          (markdown-table-widget--restore-header-line))))))

;;; Hooks & timers

(defun markdown-table-widget--cancel-timers ()
  "Cancel all buffer-local timers owned by `markdown-table-widget'."
  (when (timerp markdown-table-widget--relayout-timer)
    (cancel-timer markdown-table-widget--relayout-timer))
  (setq markdown-table-widget--relayout-timer nil)
  (when (timerp markdown-table-widget--change-timer)
    (cancel-timer markdown-table-widget--change-timer))
  (setq markdown-table-widget--change-timer nil))

(defun markdown-table-widget--clear-dirty-region ()
  "Release marker pair stored in `markdown-table-widget--dirty-region'."
  (when markdown-table-widget--dirty-region
    (let ((bm (car markdown-table-widget--dirty-region))
          (em (cdr markdown-table-widget--dirty-region)))
      (when (markerp bm) (set-marker bm nil))
      (when (markerp em) (set-marker em nil)))
    (setq markdown-table-widget--dirty-region nil)))

;;; Row-by-row vertical navigation across rendered widgets

(defun markdown-table-widget--row-overlay-at (tbl pos)
  "Return (INDEX . OVERLAY) for the rendered row of TBL containing POS, or nil.
Row overlays are adjacent half-open ranges `[bol, next-bol)', with a
special boundary match at `point-max' for EOF tables lacking a trailing
newline.  Uses O(1) overlay property lookup when available."
  (or
   (when-let* ((ov (markdown-table-widget--row-overlay-only-at tbl pos))
               (idx (overlay-get ov 'markdown-table-widget-row-index)))
     (when (integerp idx)
       (cons idx ov)))
   (let ((ovs (markdown-table-widget--table-row-ovs tbl))
         (idx 0)
         (found nil))
     (while (and ovs (not found))
       (let ((ov (car ovs)))
         (when (and (overlay-buffer ov)
                    (<= (overlay-start ov) pos)
                    (< pos (overlay-end ov)))
           (setq found (cons idx ov))))
       (setq ovs (cdr ovs)
             idx (1+ idx)))
     (or found
         (when (and (> pos (point-min))
                    (= pos (point-max))
                    (not (eq (char-before pos) ?\n)))
           (let* ((all (markdown-table-widget--table-row-ovs tbl))
                  (last-idx (1- (length all)))
                  (last-ov (and (>= last-idx 0) (nth last-idx all))))
             (when (and last-ov (overlay-buffer last-ov)
                        (= (overlay-end last-ov) pos))
               (cons last-idx last-ov))))))))

(defun markdown-table-widget--step-rows (tbl row-idx delta &optional noerror)
  "Move DELTA rows from ROW-IDX inside rendered table TBL.
Pins point to the target row's beginning (left edge) and exits cleanly
above or below TBL when DELTA crosses the table boundary.  Unless
NOERROR is non-nil, signal `beginning-of-buffer' or `end-of-buffer' at
buffer boundaries."
  (let* ((ovs (markdown-table-widget--table-row-ovs tbl))
         (count (length ovs)))
    (when (> count 0)
      (let ((target (+ row-idx delta)))
        (cond
         ;; Zero motion: snap cleanly to current row's left edge.
         ((= delta 0)
          (let ((ov (nth row-idx ovs)))
            (when (and ov (overlay-buffer ov))
              (goto-char (overlay-start ov)))))

         ;; Target lies within this table's rendered rows.
         ((and (>= target 0) (< target count))
          (let ((ov (nth target ovs)))
            (when (and ov (overlay-buffer ov))
              (goto-char (overlay-start ov)))))

         ;; Exiting above the top of this table.
         ((< target 0)
          (let* ((first-ov (car ovs))
                 (first-start (and first-ov (overlay-buffer first-ov)
                                   (overlay-start first-ov)))
                 (steps-up (- target)))
            (if (or (null first-start) (<= first-start (point-min)))
                (progn
                  (when first-start (goto-char first-start))
                  (unless noerror
                    (signal 'beginning-of-buffer nil)))
              ;; Step onto the line immediately above `first-start'.
              (let* ((above-eol (1- first-start))
                     (above-tbl (markdown-table-widget--table-at-pos above-eol))
                     (above-hit (and above-tbl
                                     (not (eq above-tbl tbl))
                                     (not (markdown-table-widget--table-editing-p above-tbl))
                                     (markdown-table-widget--row-overlay-at
                                      above-tbl above-eol))))
                (if above-hit
                    (if (= steps-up 1)
                        (goto-char (overlay-start (cdr above-hit)))
                      (markdown-table-widget--step-rows
                       above-tbl (car above-hit) (- 1 steps-up) noerror))
                  (goto-char above-eol)
                  (if (and (not noninteractive) line-move-visual)
                      (beginning-of-visual-line)
                    (goto-char (line-beginning-position)))
                  (when (> steps-up 1)
                    (line-move (- 1 steps-up) noerror)))))))

         ;; Exiting below the bottom of this table.
         (t
          (let* ((last-ov (nth (1- count) ovs))
                 (last-start (and last-ov (overlay-buffer last-ov)
                                  (overlay-start last-ov)))
                 (last-end (and last-ov (overlay-buffer last-ov)
                                (overlay-end last-ov)))
                 (has-trailing-nl (and last-end
                                       (> last-end (or last-start 0))
                                       (eq (char-before last-end) ?\n)))
                 (excess (- target count)))
            (if has-trailing-nl
                (let* ((after-pos last-end)
                       (below-tbl (markdown-table-widget--table-at-pos after-pos))
                       (below-hit (and below-tbl
                                       (not (eq below-tbl tbl))
                                       (not (markdown-table-widget--table-editing-p below-tbl))
                                       (markdown-table-widget--row-overlay-at
                                        below-tbl after-pos))))
                  (if below-hit
                      (if (= excess 0)
                          (goto-char (overlay-start (cdr below-hit)))
                        (markdown-table-widget--step-rows
                         below-tbl (car below-hit) excess noerror))
                    (goto-char after-pos)
                    (when (> excess 0)
                      (line-move excess noerror))))
              ;; Table ends at EOF without a trailing newline.
              (when (and last-start (< row-idx (1- count)))
                (goto-char last-start))
              (unless noerror
                (signal 'end-of-buffer nil))))))))))

(defun markdown-table-widget--pre-command ()
  "Record point prior to command execution for table row navigation."
  (when markdown-table-widget-mode
    (setq markdown-table-widget--pre-point (point))))

(defun markdown-table-widget--adjust-motion-across-covered-rows ()
  "Keep vertical motion 1-to-1 across covered rows before reveal transitions.
Handles non-remapped vertical motions starting on a covered row (such as
Evil `j'/`k') and prevents `vertical-motion' from skipping a multi-line
covered row when moving down from an uncovered line (either outside a
table or from an uncovered row in row-edit mode)."
  (let* ((cmd this-command)
         (down-p (memq cmd markdown-table-widget--down-motion-commands))
         (up-p (memq cmd markdown-table-widget--up-motion-commands))
         (pre markdown-table-widget--pre-point))
    (when (and (or down-p up-p)
               (integerp pre)
               (<= (point-min) pre)
               (<= pre (point-max)))
      (let* ((pt (point))
             (pre-tbl (markdown-table-widget--table-at-pos pre))
             (pre-ov (and pre-tbl
                          (not (markdown-table-widget--table-revealed-p pre-tbl))
                          (markdown-table-widget--row-overlay-only-at pre-tbl pre)))
             (pre-hit (when (markdown-table-widget--row-overlay-covered-p pre-ov)
                        (or (when-let* ((idx (overlay-get
                                              pre-ov
                                              'markdown-table-widget-row-index)))
                              (when (integerp idx)
                                (cons idx pre-ov)))
                            (markdown-table-widget--row-overlay-at pre-tbl pre)))))
        (cond
         ;; Non-remapped vertical motion starting on a covered table row
         ;; (e.g. Evil `j'/`k' or `C-p' from EOF without trailing newline):
         ;; step cleanly 1 row in the requested direction.
         (pre-hit
          (let ((step (if down-p 1 -1)))
            (markdown-table-widget--step-rows pre-tbl (car pre-hit) step t)))
         ;; Moving down one line from an uncovered line (outside a table or
         ;; an uncovered row in row-edit mode): `vertical-motion' across a
         ;; multi-line `before-string' + `display' row can jump past that row;
         ;; land cleanly on its start.
         ((and down-p
               (null last-prefix-arg)
               (let ((next-bol (save-excursion
                                 (goto-char pre)
                                 (when (zerop (forward-line 1))
                                   (point)))))
                 (when (and next-bol (> pt next-bol))
                   (let* ((tbl (markdown-table-widget--table-at-pos next-bol))
                          (ov (and tbl
                                   (not (markdown-table-widget--table-revealed-p tbl))
                                   (markdown-table-widget--row-overlay-only-at
                                    tbl next-bol))))
                     (when (and (markdown-table-widget--row-overlay-covered-p ov)
                                (>= pt (overlay-end ov)))
                       (goto-char (overlay-start ov))
                       t)))))))))))

(defun markdown-table-widget--snap-point-to-covered-row ()
  "Pin cursor to the left edge if vertical motion landed inside a covered row."
  (let ((cmd this-command))
    (when (and (integerp markdown-table-widget--pre-point)
               (or (memq cmd markdown-table-widget--down-motion-commands)
                   (memq cmd markdown-table-widget--up-motion-commands)))
      (let* ((pt (point))
             (tbl (markdown-table-widget--table-at-pos pt))
             (ov (and tbl
                      (not (markdown-table-widget--table-revealed-p tbl))
                      (markdown-table-widget--row-overlay-only-at tbl pt))))
        (when (and (markdown-table-widget--row-overlay-covered-p ov)
                   (/= pt (overlay-start ov)))
          (goto-char (overlay-start ov)))))))

(defun markdown-table-widget--post-command ()
  "Handle point movement into/out of tables, display changes, and re-rendering."
  (when markdown-table-widget-mode
    (save-match-data
      ;; 0. React immediately if markup hiding or face remapping changed
      ;;    (e.g. `markdown-ts-toggle-hide-markup' or `variable-pitch-mode').
      (let ((disp-state (markdown-table-widget--display-state-key)))
        (unless (equal disp-state markdown-table-widget--last-display-state)
          (setq markdown-table-widget--last-display-state disp-state)
          (when (markdown-table-widget--should-render-p)
            (markdown-table-widget--render-buffer t t))))
      (unless (bound-and-true-p isearch-mode)
        ;; 1. Keep vertical motion 1-to-1 across covered rows before reveal
        ;;    transitions so multi-line overlays never skip a row.
        (markdown-table-widget--adjust-motion-across-covered-rows)
        (let ((pt (point))
              (rop-mode (markdown-table-widget--reveal-on-point-mode)))
          ;; 2. Clear manual-toggle suppression once point leaves that table.
          (when markdown-table-widget--suppressed-table
            (let ((b (markdown-table-widget--table-bounds
                      markdown-table-widget--suppressed-table)))
              (unless (and b (<= (car b) pt) (<= pt (cdr b)))
                (setq markdown-table-widget--suppressed-table nil))))
          ;; 3a. Check if point left the currently full-revealed table.
          (when-let* ((rev markdown-table-widget--revealed-table))
            (unless (markdown-table-widget--point-still-in-revealed-p rev pt)
              (let ((b (markdown-table-widget--table-bounds rev)))
                (setq markdown-table-widget--revealed-table nil)
                (if b
                    (markdown-table-widget--reconcile-region (car b) (cdr b) nil)
                  (markdown-table-widget--render-buffer nil)))))
          ;; 3b. Handle active row-edit table transitions.
          (when-let* ((rtbl markdown-table-widget--row-edit-table))
            (unless (markdown-table-widget--point-still-in-active-row-p rtbl pt)
              (let ((dirty (markdown-table-widget--table-active-row-dirty-p rtbl))
                    (b (markdown-table-widget--table-bounds rtbl)))
                (cond
                 ;; Active row was modified or its row boundary broke:
                 ;; re-parse/re-layout once, then re-open row if still inside.
                 (dirty
                  (let ((in-old-span (and b (<= (car b) pt) (<= pt (cdr b)))))
                    (markdown-table-widget--clear-row-edit-state rtbl)
                    (if b
                        (markdown-table-widget--reconcile-region (car b) (cdr b) nil)
                      (markdown-table-widget--render-buffer nil))
                    (when in-old-span
                      (when-let* ((new-tbl (markdown-table-widget--table-at-pos pt)))
                        (unless (markdown-table-widget--table-editing-p new-tbl)
                          (markdown-table-widget--enter-row-edit
                           new-tbl pt nil t))))))
                 ;; Unmodified row, point moved to another row in the same table:
                 ;; O(1) overlay swap without re-parsing or re-laying out.
                 ((and b (<= (car b) pt) (<= pt (cdr b))
                       (markdown-table-widget--row-overlay-only-at rtbl pt))
                  (markdown-table-widget--switch-active-row rtbl pt))
                 ;; Unmodified row, point moved outside the table:
                 ;; O(1) restore cached overlay and widget keymap.
                 (t
                  (markdown-table-widget--exit-row-edit rtbl t))))))
          ;; 4. If `reveal-on-point' is active, reveal any rendered table entered.
          (when (and rop-mode
                     (null markdown-table-widget--revealed-table)
                     (null markdown-table-widget--row-edit-table))
            (when-let* ((tbl (markdown-table-widget--table-at-pos pt)))
              (unless (or (markdown-table-widget--table-editing-p tbl)
                          (eq tbl markdown-table-widget--suppressed-table))
                (if (eq rop-mode 'row)
                    (markdown-table-widget--enter-row-edit tbl pt nil t)
                  (markdown-table-widget--reveal-table tbl nil)))))
          ;; 5. Pin cursor to left edge if motion landed inside a covered row.
          (markdown-table-widget--snap-point-to-covered-row)))
      ;; 6. Refresh sticky header in case scrolling or reveal changed state.
      (when markdown-table-widget-sticky-header
        (markdown-table-widget--update-sticky-header (selected-window))))))

(defun markdown-table-widget--flush-dirty-changes (buffer)
  "Reconcile accumulated `after-change-functions' edits in BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq markdown-table-widget--change-timer nil)
      (when (and markdown-table-widget-mode
                 markdown-table-widget--dirty-region)
        (let* ((bm (car markdown-table-widget--dirty-region))
               (em (cdr markdown-table-widget--dirty-region))
               (beg (and (markerp bm) (marker-buffer bm) (marker-position bm)))
               (end (and (markerp em) (marker-buffer em) (marker-position em))))
          (markdown-table-widget--clear-dirty-region)
          (when (and beg end)
            (markdown-table-widget--reconcile-region beg end t t)))))))

(defun markdown-table-widget--after-change (beg end _len)
  "Record edits in [BEG, END) for deferred reconciliation."
  (when (and markdown-table-widget-mode
             (not markdown-table-widget--inhibit-change))
    ;; Ignore edits occurring inside the currently revealed table or the
    ;; active row of a row-edited table; they reconcile when point leaves.
    (let* ((rev markdown-table-widget--revealed-table)
           (rev-bounds (and rev (markdown-table-widget--table-bounds rev)))
           (inside-revealed (and rev-bounds
                                 (>= beg (car rev-bounds))
                                 (<= end (cdr rev-bounds))))
           (rtbl markdown-table-widget--row-edit-table)
           (row-bounds (and rtbl (markdown-table-widget--active-row-bounds rtbl)))
           (inside-active-row (and row-bounds
                                   (>= beg (car row-bounds))
                                   (<= end (cdr row-bounds)))))
      (when inside-active-row
        (setf (markdown-table-widget--table-active-row-dirty-p rtbl) t))
      (unless (or inside-revealed inside-active-row)
        ;; If an edit outside the active row still touched the row-edit table
        ;; (e.g. `transpose-lines' or a programmatic edit on a covered row),
        ;; flag the table dirty so row switches will not reuse stale overlays.
        (when-let* ((tb (and rtbl (markdown-table-widget--table-bounds rtbl))))
          (when (and (<= beg (cdr tb)) (>= end (car tb)))
            (setf (markdown-table-widget--table-active-row-dirty-p rtbl) t)))
        (if (and markdown-table-widget--dirty-region
                 (markerp (car markdown-table-widget--dirty-region))
                 (marker-buffer (car markdown-table-widget--dirty-region))
                 (markerp (cdr markdown-table-widget--dirty-region))
                 (marker-buffer (cdr markdown-table-widget--dirty-region)))
            (let ((bm (car markdown-table-widget--dirty-region))
                  (em (cdr markdown-table-widget--dirty-region)))
              (when (< beg (marker-position bm))
                (set-marker bm beg))
              (when (> end (marker-position em))
                (set-marker em end)))
          (markdown-table-widget--clear-dirty-region)
          (setq markdown-table-widget--dirty-region
                (cons (copy-marker beg nil)
                      (copy-marker end t))))
        (unless (timerp markdown-table-widget--change-timer)
          (setq markdown-table-widget--change-timer
                (run-with-idle-timer
                 0 nil #'markdown-table-widget--flush-dirty-changes
                 (current-buffer))))))))

(defun markdown-table-widget--run-relayout (buffer)
  "Re-lay out tables in BUFFER if its layout geometry changed."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq markdown-table-widget--relayout-timer nil)
      (when markdown-table-widget-mode
        (let* ((win (markdown-table-widget--target-window))
               (new-key (markdown-table-widget--layout-key win)))
          (unless (equal new-key markdown-table-widget--last-layout-key)
            (markdown-table-widget--render-buffer t t)))))))

(defun markdown-table-widget--schedule-relayout (&optional force)
  "Schedule (or immediately run) a layout refresh for the current buffer.
When FORCE is non-nil, invalidate the cached layout key first."
  (when markdown-table-widget-mode
    (when force
      (setq markdown-table-widget--last-layout-key nil))
    (when (timerp markdown-table-widget--relayout-timer)
      (cancel-timer markdown-table-widget--relayout-timer)
      (setq markdown-table-widget--relayout-timer nil))
    (if (<= markdown-table-widget-relayout-delay 0)
        (markdown-table-widget--run-relayout (current-buffer))
      (setq markdown-table-widget--relayout-timer
            (run-with-idle-timer
             markdown-table-widget-relayout-delay nil
             #'markdown-table-widget--run-relayout (current-buffer))))))

(defun markdown-table-widget--window-size-change (frame-or-win)
  "React to window resize events on FRAME-OR-WIN."
  (when markdown-table-widget-mode
    (let* ((win (cond
                 ((windowp frame-or-win) frame-or-win)
                 ((framep frame-or-win)
                  (get-buffer-window (current-buffer) frame-or-win))
                 (t (markdown-table-widget--target-window)))))
      (when (and (window-live-p win)
                 (eq (window-buffer win) (current-buffer)))
        (unless (equal (markdown-table-widget--layout-key win)
                       markdown-table-widget--last-layout-key)
          (markdown-table-widget--schedule-relayout))))))

(defun markdown-table-widget--text-scale-change ()
  "React to `text-scale-mode' adjustments."
  (markdown-table-widget--schedule-relayout t))

(defun markdown-table-widget--window-scroll (window new-start)
  "Update sticky header and line-number layout when WINDOW scrolls to NEW-START."
  (when markdown-table-widget-mode
    (save-match-data
      (when markdown-table-widget-sticky-header
        (markdown-table-widget--update-sticky-header window new-start))
      (when (and (bound-and-true-p display-line-numbers)
                 (window-live-p window)
                 (eq (window-buffer window) (current-buffer))
                 (eq window (markdown-table-widget--target-window))
                 (not (equal (markdown-table-widget--layout-key window)
                             markdown-table-widget--last-layout-key)))
        (markdown-table-widget--schedule-relayout)))))

(defun markdown-table-widget--cleanup-buffer ()
  "Release all resources owned by `markdown-table-widget' in current buffer."
  (markdown-table-widget--cancel-timers)
  (markdown-table-widget--clear-dirty-region)
  (setq markdown-table-widget--last-layout-key nil
        markdown-table-widget--last-display-state nil
        markdown-table-widget--pre-point nil
        markdown-table-widget--isearch-temp-ov nil)
  (markdown-table-widget--clear-all-tables)
  (markdown-table-widget-layout-clear-cache (current-buffer))
  (markdown-table-widget--restore-header-line))

;;; Interactive commands

(defun markdown-table-widget-next-line (&optional arg)
  "Move down ARG rows across a rendered Markdown table widget."
  (interactive "^p")
  (let* ((n (or arg 1))
         (tbl (markdown-table-widget--table-at-pos (point)))
         (hit (and tbl
                   (not (markdown-table-widget--table-editing-p tbl))
                   (markdown-table-widget--row-overlay-at tbl (point)))))
    (if hit
        (markdown-table-widget--step-rows tbl (car hit) n)
      (line-move n))))

(defun markdown-table-widget-previous-line (&optional arg)
  "Move up ARG rows across a rendered Markdown table widget."
  (interactive "^p")
  (let* ((n (or arg 1))
         (tbl (markdown-table-widget--table-at-pos (point)))
         (hit (and tbl
                   (not (markdown-table-widget--table-editing-p tbl))
                   (markdown-table-widget--row-overlay-at tbl (point)))))
    (if hit
        (markdown-table-widget--step-rows tbl (car hit) (- n))
      (line-move (- n)))))

;;;###autoload
(defun markdown-table-widget-edit (&optional arg)
  "Reveal the raw Markdown source of the table widget at point for editing.
By default, follow `markdown-table-widget-edit-scope':
- When `table', reveal the entire table (`org-table-widget' style);
  with prefix argument ARG (`C-u e'), enter row-level edit mode instead.
- When `row', enter row-level edit mode (only the row under point opens
  as raw Markdown, switching rows as point moves within the table); with
  prefix argument ARG (`C-u e'), reveal the entire table instead.
Moving point outside the table automatically restores the widget."
  (interactive "P")
  (unless markdown-table-widget-mode
    (user-error "Markdown Table Widget mode is not enabled"))
  (when (timerp markdown-table-widget--change-timer)
    (cancel-timer markdown-table-widget--change-timer)
    (setq markdown-table-widget--change-timer nil))
  (when markdown-table-widget--dirty-region
    (let* ((bm (car markdown-table-widget--dirty-region))
           (em (cdr markdown-table-widget--dirty-region))
           (beg (and (markerp bm) (marker-buffer bm) (marker-position bm)))
           (end (and (markerp em) (marker-buffer em) (marker-position em))))
      (markdown-table-widget--clear-dirty-region)
      (when (and beg end)
        (markdown-table-widget--reconcile-region beg end t nil))))
  (let* ((pt (point))
         (tbl (markdown-table-widget--table-at-pos pt))
         (default-row-p (eq markdown-table-widget-edit-scope 'row))
         (want-row-p (if arg (not default-row-p) default-row-p)))
    (unless tbl
      (user-error "No Markdown table widget at point"))
    (cond
     ;; Already full-table revealed.
     ((markdown-table-widget--table-revealed-p tbl)
      (if want-row-p
          (let ((b (markdown-table-widget--table-bounds tbl)))
            (setq markdown-table-widget--revealed-table nil)
            (if b
                (markdown-table-widget--reconcile-region (car b) (cdr b) nil)
              (markdown-table-widget--render-buffer nil))
            (when-let* ((new-tbl (markdown-table-widget--table-at-pos pt)))
              (markdown-table-widget--enter-row-edit new-tbl pt nil)))
        (message "Table is already revealed for editing")))
     ;; Already in row-edit mode.
     ((markdown-table-widget--table-row-edit-p tbl)
      (if want-row-p
          (message "Table is already in row-edit mode")
        (markdown-table-widget--reveal-table tbl nil)))
     ;; Rendered widget -> enter requested edit mode.
     (want-row-p
      (setq markdown-table-widget--suppressed-table nil)
      (markdown-table-widget--enter-row-edit tbl pt t))
     (t
      (setq markdown-table-widget--suppressed-table nil)
      (markdown-table-widget--reveal-table tbl t)))))

;;;###autoload
(defun markdown-table-widget-toggle ()
  "Toggle between rendered widget and raw Markdown source for table at point."
  (interactive)
  (unless markdown-table-widget-mode
    (user-error "Markdown Table Widget mode is not enabled"))
  (when (timerp markdown-table-widget--change-timer)
    (cancel-timer markdown-table-widget--change-timer)
    (setq markdown-table-widget--change-timer nil))
  (when markdown-table-widget--dirty-region
    (markdown-table-widget--flush-dirty-changes (current-buffer)))
  (let ((tbl (markdown-table-widget--table-at-pos (point)))
        (rop-mode (markdown-table-widget--reveal-on-point-mode)))
    (cond
     ;; Currently rendered widget -> reveal according to edit/auto-reveal scope.
     ((and tbl (not (markdown-table-widget--table-editing-p tbl)))
      (setq markdown-table-widget--suppressed-table nil)
      (if (or (eq markdown-table-widget-edit-scope 'row)
              (eq rop-mode 'row))
          (markdown-table-widget--enter-row-edit tbl (point) t)
        (markdown-table-widget--reveal-table tbl t)))
     ;; Currently in row-edit mode -> restore widget (reconciling if edited).
     ((and tbl (markdown-table-widget--table-row-edit-p tbl))
      (if (markdown-table-widget--table-active-row-dirty-p tbl)
          (let ((b (markdown-table-widget--table-bounds tbl)))
            (markdown-table-widget--clear-row-edit-state tbl)
            (if b
                (markdown-table-widget--reconcile-region (car b) (cdr b) nil)
              (markdown-table-widget--render-buffer nil)))
        (markdown-table-widget--exit-row-edit tbl))
      (when rop-mode
        (setq markdown-table-widget--suppressed-table
              (markdown-table-widget--table-at-pos (point)))))
     ;; Currently full-revealed -> re-render into widget (suppressing auto-reveal
     ;; until point exits if `reveal-on-point' is enabled).
     (tbl
      (let ((b (markdown-table-widget--table-bounds tbl)))
        (setq markdown-table-widget--revealed-table nil)
        (if b
            (markdown-table-widget--reconcile-region (car b) (cdr b) nil)
          (markdown-table-widget--render-buffer nil))
        (when rop-mode
          (setq markdown-table-widget--suppressed-table
                (markdown-table-widget--table-at-pos (point))))))
     ;; Not yet tracked (e.g. newly typed table) -> parse and render it.
     ((when-let* ((parsed (markdown-table-widget-parse-table-at-point (point))))
        (markdown-table-widget--reconcile-region
         (markdown-table-widget-parsed-table-start parsed)
         (markdown-table-widget-parsed-table-end parsed)
         nil)
        (when rop-mode
          (setq markdown-table-widget--suppressed-table
                (markdown-table-widget--table-at-pos (point))))
        t))
     (t
      (user-error "No Markdown table at point")))))

;;;###autoload
(defun markdown-table-widget-refresh ()
  "Clear and re-lay out every Markdown table widget in the current buffer."
  (interactive)
  (unless markdown-table-widget-mode
    (user-error "Markdown Table Widget mode is not enabled"))
  (markdown-table-widget--cancel-timers)
  (markdown-table-widget--clear-dirty-region)
  (markdown-table-widget-parse-reset-caches)
  (markdown-table-widget-layout-clear-cache (current-buffer))
  (markdown-table-widget--render-buffer t))

;;; Minor mode definition

;;;###autoload
(define-minor-mode markdown-table-widget-mode
  "Display Markdown pipe tables as responsive, pixel-aligned widgets.
Underlying buffer text is never modified.  Move point row-by-row over a
table widget and press `e' (`markdown-table-widget-edit') to edit the
raw Markdown source (or `C-u e' to toggle between full-table and
single-row editing); moving point away re-renders the widget."
  :lighter " TblW"
  :keymap markdown-table-widget-mode-map
  :group 'markdown-table-widget
  (if markdown-table-widget-mode
      (progn
        (add-hook 'pre-command-hook #'markdown-table-widget--pre-command nil t)
        (add-hook 'post-command-hook #'markdown-table-widget--post-command nil t)
        (add-hook 'isearch-update-post-hook
                  #'markdown-table-widget--isearch-update-post nil t)
        (add-hook 'isearch-mode-end-hook
                  #'markdown-table-widget--isearch-end nil t)
        (add-hook 'after-change-functions #'markdown-table-widget--after-change nil t)
        (add-hook 'window-size-change-functions
                  #'markdown-table-widget--window-size-change nil t)
        (add-hook 'window-scroll-functions
                  #'markdown-table-widget--window-scroll nil t)
        (add-hook 'text-scale-mode-hook
                  #'markdown-table-widget--text-scale-change nil t)
        (add-hook 'buffer-face-mode-hook
                  #'markdown-table-widget--text-scale-change nil t)
        (add-hook 'kill-buffer-hook
                  #'markdown-table-widget--cleanup-buffer nil t)
        (add-hook 'change-major-mode-hook
                  #'markdown-table-widget--cleanup-buffer nil t)
        (markdown-table-widget--render-buffer t))
    (remove-hook 'pre-command-hook #'markdown-table-widget--pre-command t)
    (remove-hook 'post-command-hook #'markdown-table-widget--post-command t)
    (remove-hook 'isearch-update-post-hook
                 #'markdown-table-widget--isearch-update-post t)
    (remove-hook 'isearch-mode-end-hook
                 #'markdown-table-widget--isearch-end t)
    (remove-hook 'after-change-functions #'markdown-table-widget--after-change t)
    (remove-hook 'window-size-change-functions
                 #'markdown-table-widget--window-size-change t)
    (remove-hook 'window-scroll-functions
                 #'markdown-table-widget--window-scroll t)
    (remove-hook 'text-scale-mode-hook
                 #'markdown-table-widget--text-scale-change t)
    (remove-hook 'buffer-face-mode-hook
                 #'markdown-table-widget--text-scale-change t)
    (remove-hook 'kill-buffer-hook
                 #'markdown-table-widget--cleanup-buffer t)
    (remove-hook 'change-major-mode-hook
                 #'markdown-table-widget--cleanup-buffer t)
    (markdown-table-widget--cleanup-buffer)))

(provide 'markdown-table-widget)
;;; markdown-table-widget.el ends here
