;;; markdown-table-widget-layout.el --- Pixel-aligned table layout engine -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: markdown-table-widget contributors
;; Keywords: outlines, convenience, markdown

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

;; Self-contained, pixel-accurate layout, wrapping, and rendering engine for
;; `markdown-table-widget'.
;;
;; On graphical frames, widths are measured via a reusable hidden measurement
;; buffer synchronized with the source buffer's font remappings and faces, and
;; column borders are aligned to exact pixel coordinates via Emacs `display'
;; `(space :align-to (PX))' specifications.  On terminal frames, exact
;; character-column widths and space padding are used.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

;;; Hash-table test preserving text properties

(define-hash-table-test 'markdown-table-widget-string-props
  #'equal-including-properties
  #'sxhash-equal-including-properties)

;;; Border definitions

(cl-defstruct (markdown-table-widget-borders
               (:constructor markdown-table-widget-borders--create)
               (:copier nil))
  "Border glyphs for rendering a table."
  top-left top-mid top-right
  mid-left mid-mid mid-right
  bot-left bot-mid bot-right
  horiz vert)

(defconst markdown-table-widget-layout--unicode-borders
  (markdown-table-widget-borders--create
   :top-left "┌" :top-mid "┬" :top-right "┐"
   :mid-left "├" :mid-mid "┼" :mid-right "┤"
   :bot-left "└" :bot-mid "┴" :bot-right "┘"
   :horiz ?─ :vert "│")
  "Unicode box-drawing border characters.")

(defconst markdown-table-widget-layout--ascii-borders
  (markdown-table-widget-borders--create
   :top-left "+" :top-mid "+" :top-right "+"
   :mid-left "+" :mid-mid "+" :mid-right "+"
   :bot-left "+" :bot-mid "+" :bot-right "+"
   :horiz ?- :vert "|")
  "ASCII border characters.")

;;; Layout options & result structures

(cl-defstruct (markdown-table-widget-layout-opts
               (:constructor markdown-table-widget-layout-opts-create)
               (:copier nil))
  "Configuration parameters passed to the layout engine."
  (window nil)
  (graphic-p nil)
  (use-unicode-borders t)
  (zebra-stripe t)
  (row-separator nil)
  (wrap-columns t)
  (max-width-fraction 1.0)
  (cell-padding 1)
  (header-face nil)
  (border-face nil)
  (zebra-face nil))

(cl-defstruct (markdown-table-widget-rendered
               (:constructor markdown-table-widget-rendered--create)
               (:copier nil))
  "Rendered visual strings for a Markdown table."
  (header-string "" :type string)    ; Top border + header visual lines.
  (separator-string "" :type string) ; Delimiter rule (mid-rule, or bot-rule if no data rows).
  (row-strings nil)                  ; List of strings, one per data row (last includes bottom).
  (sticky-header "" :type string) ; Default single-line header for `header-line-format'.
  (sticky-data nil)               ; Plist of pre-measured geometry for per-window sticky headers.
  (total-width 0 :type integer)   ; Total rendered width (px or cols).
  (col-widths nil))               ; Vector of inner content widths (px or cols).

;;; Reusable hidden measurement buffer & persistent cache

(defconst markdown-table-widget-layout--measure-buffer-name
  " *markdown-table-widget-measure*"
  "Name of the reusable hidden buffer used for pixel-width measurement.")

(defconst markdown-table-widget-layout--measure-cache-max-size 8192
  "Maximum number of entries retained in a buffer's measurement cache.")

(defvar-local markdown-table-widget-layout--measure-cache nil
  "Buffer-local persistent string width measurement cache.")

(defvar-local markdown-table-widget-layout--measure-cache-key nil
  "Invalidation key for `markdown-table-widget-layout--measure-cache'.")

(cl-defstruct (markdown-table-widget-layout--ctx
               (:constructor markdown-table-widget-layout--ctx-create)
               (:copier nil))
  "Measurement context for a single table layout pass."
  window
  graphic-p
  measure-buf
  cache
  char-px
  vbar-px
  hbar-px
  pad-px)

(defun markdown-table-widget-layout--measure-cache-key (source-buf window
                                                        graphic-p)
  "Return a comparable invalidation key for SOURCE-BUF measurements in WINDOW.
GRAPHIC-P indicates whether pixel measurements on a graphical frame are used."
  (let ((frame (and graphic-p (window-live-p window) (window-frame window))))
    (list graphic-p
          (and frame (frame-parameter frame 'font))
          (and frame (frame-char-width frame))
          (and frame (frame-char-height frame))
          (buffer-local-value 'face-remapping-alist source-buf)
          (and (boundp 'text-scale-mode-amount)
               (buffer-local-value 'text-scale-mode-amount source-buf))
          (buffer-local-value 'buffer-invisibility-spec source-buf)
          (buffer-local-value 'tab-width source-buf)
          (buffer-local-value 'buffer-display-table source-buf)
          (buffer-local-value 'char-property-alias-alist source-buf)
          (buffer-local-value 'bidi-display-reordering source-buf)
          (buffer-local-value 'bidi-paragraph-direction source-buf)
          (bound-and-true-p custom-enabled-themes))))

(defun markdown-table-widget-layout--get-measure-cache (source-buf window
                                                        graphic-p)
  "Return the persistent bounded measurement cache for SOURCE-BUF in WINDOW.
Automatically invalidates the cache whenever font, face remapping,
text scale, display state, theme, or GRAPHIC-P changes."
  (let ((key (markdown-table-widget-layout--measure-cache-key
              source-buf window graphic-p)))
    (with-current-buffer source-buf
      (if (and (hash-table-p markdown-table-widget-layout--measure-cache)
               (equal key markdown-table-widget-layout--measure-cache-key))
          (progn
            (when (>= (hash-table-count markdown-table-widget-layout--measure-cache)
                      markdown-table-widget-layout--measure-cache-max-size)
              (clrhash markdown-table-widget-layout--measure-cache))
            markdown-table-widget-layout--measure-cache)
        (setq markdown-table-widget-layout--measure-cache-key key)
        (if (hash-table-p markdown-table-widget-layout--measure-cache)
            (clrhash markdown-table-widget-layout--measure-cache)
          (setq markdown-table-widget-layout--measure-cache
                (make-hash-table :test 'markdown-table-widget-string-props
                                 :size 256)))
        markdown-table-widget-layout--measure-cache))))

(defun markdown-table-widget-layout-clear-cache (&optional buffer)
  "Clear the persistent measurement cache in BUFFER (default current buffer)."
  (with-current-buffer (or buffer (current-buffer))
    (when (hash-table-p markdown-table-widget-layout--measure-cache)
      (clrhash markdown-table-widget-layout--measure-cache))
    (setq markdown-table-widget-layout--measure-cache nil
          markdown-table-widget-layout--measure-cache-key nil)))

(defun markdown-table-widget-layout--get-measure-buffer (source-buf)
  "Return the hidden measurement buffer synchronized with SOURCE-BUF."
  (let ((buf (get-buffer-create markdown-table-widget-layout--measure-buffer-name))
        (remaps (buffer-local-value 'face-remapping-alist source-buf))
        (invis (buffer-local-value 'buffer-invisibility-spec source-buf))
        (tabw (buffer-local-value 'tab-width source-buf))
        (disptab (buffer-local-value 'buffer-display-table source-buf))
        (alias (buffer-local-value 'char-property-alias-alist source-buf))
        (bidi-reord (buffer-local-value 'bidi-display-reordering source-buf))
        (bidi-dir (buffer-local-value 'bidi-paragraph-direction source-buf)))
    (with-current-buffer buf
      (setq-local buffer-read-only nil)
      (setq-local buffer-undo-list t)
      (setq-local truncate-lines t)
      (setq-local word-wrap nil)
      (setq-local display-line-numbers nil)
      (setq-local line-prefix nil)
      (setq-local wrap-prefix nil)
      (setq-local face-remapping-alist remaps)
      (setq-local buffer-invisibility-spec invis)
      (setq-local tab-width tabw)
      (setq-local buffer-display-table disptab)
      (setq-local char-property-alias-alist alias)
      (setq-local bidi-display-reordering bidi-reord)
      (setq-local bidi-paragraph-direction bidi-dir))
    buf))

(defun markdown-table-widget-layout--needs-buffer-measure-p (str)
  "Return non-nil if STR contains tabs or `display' properties."
  (or (string-search "\t" str)
      (text-property-not-all 0 (length str) 'display nil str)))

(defun markdown-table-widget-layout--measure (ctx str)
  "Return rendered width of STR in CTX (pixels on GUI, columns on terminal)."
  (if (or (null str) (string-empty-p str))
      0
    (let* ((cache (markdown-table-widget-layout--ctx-cache ctx))
           (cached (gethash str cache)))
      (or cached
          (let ((w
                 (if (or (markdown-table-widget-layout--ctx-graphic-p ctx)
                         (markdown-table-widget-layout--needs-buffer-measure-p str))
                     (let ((buf (markdown-table-widget-layout--ctx-measure-buf ctx))
                           (win (markdown-table-widget-layout--ctx-window ctx)))
                       (with-current-buffer buf
                         (let ((inhibit-modification-hooks t))
                           (erase-buffer)
                           (insert str))
                         (car (buffer-text-pixel-size buf win t))))
                   (string-width str))))
            (when (>= (hash-table-count cache)
                      markdown-table-widget-layout--measure-cache-max-size)
              (clrhash cache))
            (puthash str w cache)
            w)))))

(defun markdown-table-widget-layout--measure-multiline (ctx str)
  "Return maximum rendered line width across newline-separated lines of STR.
Measures each line in CTX (pixels on GUI, columns on terminal)."
  (if (or (null str) (string-empty-p str))
      0
    (if (not (string-search "\n" str))
        (markdown-table-widget-layout--measure ctx str)
      (let ((max-w 0))
        (dolist (sub (split-string str "\n"))
          (let ((w (markdown-table-widget-layout--measure ctx sub)))
            (when (> w max-w)
              (setq max-w w))))
        max-w))))

;;; Grapheme & display-run atomic unit splitter

(defun markdown-table-widget-layout--combining-or-modifier-p (ch)
  "Return non-nil if character CH attaches to the preceding grapheme."
  (or
   ;; Variation selectors (emoji / CJK presentation).
   (<= #xFE00 ch #xFE0F)
   (<= #xE0100 ch #xE01EF)
   ;; Emoji skin-tone modifiers.
   (<= #x1F3FB ch #x1F3FF)
   ;; Keycap combining enclosing mark.
   (= ch #x20E3)
   ;; Tag characters (flag sequences).
   (<= #xE0020 ch #xE007F)
   ;; Unicode combining mark categories (Mn, Mc, Me).
   (memq (get-char-code-property ch 'general-category) '(Mn Mc Me))))

(defun markdown-table-widget-layout--regional-indicator-p (ch)
  "Return non-nil if CH is a Unicode Regional Indicator symbol."
  (<= #x1F1E6 ch #x1F1FF))

(defun markdown-table-widget-layout--split-units (str)
  "Split STR into a vector of indivisible visual units preserving properties.
Contiguous runs sharing an `eq' `display' property are kept atomic so
inline images, SVGs, and display replacements are never torn apart.
Combining marks, variation selectors, skin-tone modifiers, flag pairs,
and ZWJ emoji sequences are kept together.  Guaranteed O(N) termination."
  (let ((len (length str))
        (pos 0)
        (units nil))
    (while (< pos len)
      (let ((disp (get-text-property pos 'display str)))
        (if disp
            ;; Keep the entire contiguous `display' run atomic.
            (let ((next (1+ pos)))
              (while (and (< next len)
                          (eq (get-text-property next 'display str) disp))
                (setq next (1+ next)))
              (push (substring str pos next) units)
              (setq pos next))
          ;; Collect one grapheme cluster starting at `pos'.
          (let ((start pos)
                (first-ch (aref str pos)))
            (setq pos (1+ pos))
            ;; Regional indicator pair (e.g. country flags).
            (when (and (markdown-table-widget-layout--regional-indicator-p first-ch)
                       (< pos len)
                       (not (get-text-property pos 'display str))
                       (markdown-table-widget-layout--regional-indicator-p (aref str pos)))
              (setq pos (1+ pos)))
            ;; Trailing modifiers, combining marks, and ZWJ sequences.
            (let ((continue t))
              (while (and continue (< pos len)
                          (not (get-text-property pos 'display str)))
                (let ((ch (aref str pos)))
                  (cond
                   ((markdown-table-widget-layout--combining-or-modifier-p ch)
                    (setq pos (1+ pos)))
                   ((and (= ch #x200D) (< (1+ pos) len)
                         (not (get-text-property (1+ pos) 'display str)))
                    ;; ZWJ joins with the following character.
                    (setq pos (+ pos 2)))
                   (t
                    (setq continue nil))))))
            (push (substring str start pos) units)))))
    (vconcat (nreverse units))))

;;; Word-aware & CJK-aware pixel-accurate cell wrapping

(defun markdown-table-widget-layout--whitespace-unit-p (unit)
  "Return non-nil if UNIT is plain breakable whitespace (without `display')."
  (and (= (length unit) 1)
       (memq (aref unit 0) '(?\s ?\t))
       (not (get-text-property 0 'display unit))))

(defun markdown-table-widget-layout--cjk-char-p (ch)
  "Return non-nil if character CH allows CJK line breaking."
  (and (characterp ch)
       (aref (char-category-set ch) ?|)))

(defun markdown-table-widget-layout--no-line-start-p (unit)
  "Return non-nil if UNIT should avoid starting a wrapped line (kinsoku)."
  (and (> (length unit) 0)
       (not (get-text-property 0 'display unit))
       (let ((ch (aref unit 0)))
         (or (memq ch '(?. ?, ?\; ?: ?! ?? ?\) ?\] ?\}
                        ?。 ?， ?、 ?； ?： ?！ ?？
                        ?） ?】 ?》 ?」 ?』 ?” ?’ ?… ?—))
             (aref (char-category-set ch) ?>)))))

(defun markdown-table-widget-layout--no-line-end-p (unit)
  "Return non-nil if UNIT should avoid ending a wrapped line (kinsoku)."
  (and (> (length unit) 0)
       (not (get-text-property 0 'display unit))
       (let ((ch (aref unit 0)))
         (or (memq ch '(?\( ?\[ ?\{
                        ?（ ?【 ?《 ?「 ?『 ?“ ?‘))
             (aref (char-category-set ch) ?<)))))

(defun markdown-table-widget-layout--break-after-unit-p (unit)
  "Return non-nil if a clean line break may occur right after UNIT."
  (and (> (length unit) 0)
       (not (get-text-property 0 'display unit))
       (not (markdown-table-widget-layout--no-line-end-p unit))
       (let ((ch (aref unit 0)))
         (or (memq ch '(?- ?/ ?—))
             (markdown-table-widget-layout--cjk-char-p ch)))))

(defun markdown-table-widget-layout--concat-units (units beg end)
  "Concatenate elements of UNITS vector in range [BEG, END)."
  (cond
   ((>= beg end) "")
   ((= (1+ beg) end) (aref units beg))
   (t
    (let ((parts nil)
          (i (1- end)))
      (while (>= i beg)
        (push (aref units i) parts)
        (setq i (1- i)))
      (apply #'concat parts)))))

(defun markdown-table-widget-layout--find-fit-end (ctx units start max-px)
  "Return largest END in [START+1, length(UNITS)] whose width <= MAX-PX.
Widths are measured using CTX.  Always advances at least one unit so
wrapping always terminates."
  (let ((n (length units)))
    (if (<= (markdown-table-widget-layout--measure
             ctx (markdown-table-widget-layout--concat-units units start n))
            max-px)
        n
      (let ((lo (1+ start))
            (hi (1- n))
            (best (1+ start)))
        (while (<= lo hi)
          (let* ((mid (/ (+ lo hi) 2))
                 (s (markdown-table-widget-layout--concat-units units start mid))
                 (w (markdown-table-widget-layout--measure ctx s)))
            (if (<= w max-px)
                (setq best mid
                      lo (1+ mid))
              (setq hi (1- mid)))))
        best))))

(defun markdown-table-widget-layout--wrap-single-line (ctx str max-px)
  "Wrap single-line STR into visual lines each fitting within MAX-PX in CTX.
Preserves all text properties and breaks cleanly at spaces, hyphens,
slashes, and CJK boundaries without splitting grapheme clusters or
`display' runs."
  (cond
   ((or (null str) (string-empty-p str))
    (list ""))
   ((<= (markdown-table-widget-layout--measure ctx str) max-px)
    (list str))
   (t
    (let* ((units (markdown-table-widget-layout--split-units str))
           (n (length units))
           (start 0)
           (lines nil))
      (while (< start n)
        ;; Skip leading whitespace on continuation lines.
        (when (> start 0)
          (while (and (< start n)
                      (markdown-table-widget-layout--whitespace-unit-p
                       (aref units start)))
            (setq start (1+ start))))
        (when (< start n)
          (let ((fit-end (markdown-table-widget-layout--find-fit-end
                          ctx units start max-px)))
            (if (>= fit-end n)
                ;; Remaining text fits on this line.
                (progn
                  (let ((trim-end n))
                    (while (and (> trim-end start)
                                (markdown-table-widget-layout--whitespace-unit-p
                                 (aref units (1- trim-end))))
                      (setq trim-end (1- trim-end)))
                    (push (markdown-table-widget-layout--concat-units
                           units start trim-end)
                          lines))
                  (setq start n))
              ;; Search backward from `fit-end' for a natural break point.
              (let ((bp nil)
                    (i fit-end))
                (while (and (> i start) (not bp))
                  (let ((prev-u (aref units (1- i)))
                        (next-u (aref units i)))
                    (cond
                     ;; Break at whitespace.
                     ((markdown-table-widget-layout--whitespace-unit-p prev-u)
                      (setq bp i))
                     ;; Break right before whitespace (so next line drops it).
                     ((markdown-table-widget-layout--whitespace-unit-p next-u)
                      (setq bp i))
                     ;; Break after CJK/hyphen/slash when next unit can start a line.
                     ((and (markdown-table-widget-layout--break-after-unit-p prev-u)
                           (not (markdown-table-widget-layout--no-line-start-p next-u)))
                      (setq bp i))
                     ;; Break before a CJK character (e.g. Latin followed by CJK)
                     ;; unless the preceding unit prohibits line-end break.
                     ((and (> (length next-u) 0)
                           (not (get-text-property 0 'display next-u))
                           (markdown-table-widget-layout--cjk-char-p (aref next-u 0))
                           (not (markdown-table-widget-layout--no-line-start-p next-u))
                           (not (markdown-table-widget-layout--no-line-end-p prev-u)))
                      (setq bp i))))
                  (setq i (1- i)))
                (let* ((break-at (or bp fit-end))
                       (trim-end break-at))
                  ;; Trim trailing whitespace on the emitted line.
                  (while (and (> trim-end start)
                              (markdown-table-widget-layout--whitespace-unit-p
                               (aref units (1- trim-end))))
                    (setq trim-end (1- trim-end)))
                  ;; Never emit an empty line if `start' was whitespace.
                  (if (= trim-end start)
                      (progn
                        (push (markdown-table-widget-layout--concat-units
                               units start fit-end)
                              lines)
                        (setq start fit-end))
                    (push (markdown-table-widget-layout--concat-units
                           units start trim-end)
                          lines)
                    (setq start break-at))))))))
      (or (nreverse lines) (list ""))))))

(defun markdown-table-widget-layout--wrap-cell (ctx str max-px)
  "Wrap STR into a list of visual lines each fitting within MAX-PX in CTX.
Splits explicit `\\n' line breaks (e.g. from GFM `<br>' tags) first, then
wraps each resulting sub-line."
  (cond
   ((or (null str) (string-empty-p str))
    (list ""))
   ((string-search "\n" str)
    (cl-mapcan (lambda (sub)
                 (markdown-table-widget-layout--wrap-single-line ctx sub max-px))
               (split-string str "\n")))
   (t
    (markdown-table-widget-layout--wrap-single-line ctx str max-px))))

(defun markdown-table-widget-layout--trim-units-right (units end)
  "Return largest index <= END excluding trailing plain whitespace in UNITS."
  (let ((i end))
    (while (and (> i 0)
                (markdown-table-widget-layout--whitespace-unit-p
                 (aref units (1- i))))
      (setq i (1- i)))
    i))

(defun markdown-table-widget-layout--truncate-single-line (ctx str max-px
                                                          &optional face)
  "Truncate STR to fit within MAX-PX in CTX on one line, adding `…' if needed.
Optional FACE is applied to the truncation ellipsis."
  (if (<= (markdown-table-widget-layout--measure ctx str) max-px)
      str
    (let* ((raw-ell (if (markdown-table-widget-layout--ctx-graphic-p ctx) "…" "..."))
           (ell (if face
                    (propertize raw-ell 'face face)
                  raw-ell))
           (ell-px (markdown-table-widget-layout--measure ctx ell))
           (budget (max 0 (- max-px ell-px))))
      (if (<= budget 0)
          (let ((units (markdown-table-widget-layout--split-units str)))
            (if (> (length units) 0) (aref units 0) ""))
        (let* ((units (markdown-table-widget-layout--split-units str))
               (end (markdown-table-widget-layout--find-fit-end ctx units 0 budget))
               (trimmed-end (markdown-table-widget-layout--trim-units-right units end))
               (prefix (markdown-table-widget-layout--concat-units units 0 trimmed-end)))
          ;; If even 1 unit exceeds `budget', trim cleanly to fit `max-px'.
          (if (<= (markdown-table-widget-layout--measure ctx (concat prefix ell))
                  max-px)
              (concat prefix ell)
            (if (> end 1)
                (let ((t2 (markdown-table-widget-layout--trim-units-right units (1- end))))
                  (concat (markdown-table-widget-layout--concat-units units 0 t2) ell))
              ell)))))))

;;; Face merging and spacing helpers

(defun markdown-table-widget-layout--apply-row-face (str row-face)
  "Apply ROW-FACE as a fallback face to a copy of STR.
Existing inline faces in STR retain higher precedence while inheriting
unspecified attributes (such as background or bold) from ROW-FACE."
  (if (or (null row-face) (string-empty-p str))
      (copy-sequence (or str ""))
    (let ((copy (copy-sequence str)))
      (add-face-text-property 0 (length copy) row-face t copy)
      copy)))

(defun markdown-table-widget-layout--align-to-space (target-px face)
  "Return a graphical space aligned to pixel TARGET-PX with FACE."
  (let ((s (propertize " " 'display `(space :align-to (,target-px)))))
    (when face
      (put-text-property 0 1 'face face s))
    s))

(defun markdown-table-widget-layout--width-space (width-px face)
  "Return a graphical space of relative width WIDTH-PX pixels with FACE."
  (if (<= width-px 0)
      ""
    (let ((s (propertize " " 'display `(space :width (,width-px)))))
      (when face
        (put-text-property 0 1 'face face s))
      s)))

(defun markdown-table-widget-layout--term-spaces (count face)
  "Return COUNT plain spaces with FACE for terminal rendering."
  (if (<= count 0)
      ""
    (let ((s (make-string count ?\s)))
      (when face
        (put-text-property 0 count 'face face s))
      s)))

(defun markdown-table-widget-layout--pad-prefix (ctx prefix target-px)
  "Pad PREFIX so its visual width matches TARGET-PX in CTX."
  (let ((w (markdown-table-widget-layout--measure ctx prefix)))
    (cond
     ((>= w target-px) prefix)
     ((markdown-table-widget-layout--ctx-graphic-p ctx)
      (concat prefix
              (markdown-table-widget-layout--align-to-space target-px nil)))
     (t
      (concat prefix (make-string (- target-px w) ?\s))))))

(defun markdown-table-widget-layout--escape-mode-line (str)
  "Escape `%' as `%%' in STR while preserving all text properties."
  (if (or (null str) (not (string-search "%" str)))
      (or str "")
    (let ((len (length str))
          (pos 0)
          (parts nil))
      (while (< pos len)
        (let ((idx (string-search "%" str pos)))
          (if idx
              (progn
                (when (< pos idx)
                  (push (substring str pos idx) parts))
                (let ((pct (substring str idx (1+ idx))))
                  (push pct parts)
                  (push (copy-sequence pct) parts))
                (setq pos (1+ idx)))
            (push (substring str pos len) parts)
            (setq pos len))))
      (apply #'concat (nreverse parts)))))

(defun markdown-table-widget-layout--flatten-newlines (str)
  "Flatten newline characters in STR for single-line display, keeping properties.
Trims leading and trailing newlines and collapses consecutive newline
runs into a single space."
  (if (or (null str) (not (string-search "\n" str)))
      (or str "")
    (let ((len (length str))
          (start 0)
          (end (length str)))
      (while (and (< start len) (eq (aref str start) ?\n))
        (setq start (1+ start)))
      (while (and (> end start) (eq (aref str (1- end)) ?\n))
        (setq end (1- end)))
      (if (>= start end)
          ""
        (let ((pos start)
              (parts nil))
          (while (< pos end)
            (let ((nl (string-search "\n" str pos)))
              (if (and nl (< nl end))
                  (progn
                    (when (< pos nl)
                      (push (substring str pos nl) parts))
                    (push " " parts)
                    (setq pos (1+ nl))
                    (while (and (< pos end) (eq (aref str pos) ?\n))
                      (setq pos (1+ pos))))
                (push (substring str pos end) parts)
                (setq pos end))))
          (apply #'concat (nreverse parts)))))))

(defun markdown-table-widget-layout--column-min-widths (ctx header-cells data-rows)
  "Compute minimum indivisible content widths per column in CTX.
Inspects HEADER-CELLS and DATA-ROWS.  On terminal frames, ensures
columns containing wide (2-column) CJK characters reserve at least 2
columns so borders remain aligned even when cell padding is zero."
  (let* ((ncols (length header-cells))
         (char-px (max 1 (markdown-table-widget-layout--ctx-char-px ctx)))
         (mins (make-vector ncols char-px)))
    (unless (markdown-table-widget-layout--ctx-graphic-p ctx)
      (let ((check-row
             (lambda (row)
               (dotimes (j ncols)
                 (when (< (aref mins j) 2)
                   (let ((s (aref row j)))
                     (when (and (stringp s) (multibyte-string-p s))
                       (let ((len (length s))
                             (i 0)
                             (wide nil))
                         (while (and (< i len) (not wide))
                           (when (> (char-width (aref s i)) 1)
                             (setq wide t))
                           (setq i (1+ i)))
                         (when wide
                           (aset mins j 2))))))))))
        (funcall check-row header-cells)
        (dolist (row data-rows)
          (funcall check-row row))))
    mins))

;;; Column width allocation

(defun markdown-table-widget-layout--allocate-columns (ctx nat-widths
                                                       min-content-widths
                                                       avail-table-px
                                                       prefix-px
                                                       wrap-columns
                                                       cell-padding
                                                       borders
                                                       border-face)
  "Compute snapped column geometry in CTX for NAT-WIDTHS within AVAIL-TABLE-PX.
MIN-CONTENT-WIDTHS is a vector of minimum content widths per column.
PREFIX-PX is the line prefix width, WRAP-COLUMNS enables wrapping,
CELL-PADDING is the horizontal padding in space widths, BORDERS is the
`markdown-table-widget-borders' struct, and BORDER-FACE styles border rules.
Returns a plist with:
  :hbar-segs      vector of propertized horizontal rule segments per column
  :seg-widths     vector of measured widths of each horizontal rule segment
  :content-widths vector of usable content widths per column
  :border-xs      vector of length (NCOLS + 1) of exact border X offsets
  :total-width    total rendered width of the table (excluding prefix)."
  (let* ((ncols (length nat-widths))
         (hbar-char (markdown-table-widget-borders-horiz borders))
         (top-left (propertize (markdown-table-widget-borders-top-left borders)
                               'face border-face))
         (top-mid (propertize (markdown-table-widget-borders-top-mid borders)
                              'face border-face))
         (char-px (max 1 (markdown-table-widget-layout--ctx-char-px ctx)))
         (vbar-px (max 1 (markdown-table-widget-layout--ctx-vbar-px ctx)))
         (hbar-px (max 1 (markdown-table-widget-layout--ctx-hbar-px ctx)))
         (pad-px (markdown-table-widget-layout--ctx-pad-px ctx))
         (pad-both (* 2 pad-px))
         (borders-total (* (1+ ncols) vbar-px))
         (min-bars-vec (make-vector ncols 1))
         (sum-min-content 0)
         (sum-min-inner 0))
    (dotimes (j ncols)
      (let* ((mc (max char-px (aref min-content-widths j)))
             (mb (max 1 (ceiling (+ mc pad-both) hbar-px))))
        (aset min-bars-vec j mb)
        (setq sum-min-content (+ sum-min-content mc)
              sum-min-inner (+ sum-min-inner (* mb hbar-px)))))
    (let* ((avail-inner (max sum-min-inner
                             (- avail-table-px prefix-px borders-total)))
           (avail-content (max sum-min-content
                               (- avail-inner (* ncols pad-both))))
           (sum-nat 0)
           (raw-content (make-vector ncols char-px)))
      (dotimes (j ncols)
        (let ((w (max (aref min-content-widths j) (aref nat-widths j))))
          (aset raw-content j w)
          (setq sum-nat (+ sum-nat w))))
      ;; Allocate content widths via water-filling + proportional shrinking.
      (let ((alloc (copy-sequence raw-content))
            (constrained (and wrap-columns (> sum-nat avail-content))))
        (when constrained
          (let ((locked (make-vector ncols nil))
                (remaining avail-content)
                (active-count ncols)
                (changed t))
            ;; Iteratively lock columns whose natural width fits within fair share.
            (while (and changed (> active-count 0))
              (setq changed nil)
              (let ((fair (/ remaining active-count)))
                (dotimes (j ncols)
                  (when (and (not (aref locked j))
                             (<= (aref raw-content j) fair))
                    (aset locked j t)
                    (aset alloc j (aref raw-content j))
                    (setq remaining (- remaining (aref raw-content j))
                          active-count (1- active-count)
                          changed t)))))
            ;; Distribute remaining budget proportionally among remaining wide columns.
            (when (> active-count 0)
              (let ((wide-sum 0)
                    (min-wide (max char-px (min (* 4 char-px)
                                                (/ (max remaining char-px)
                                                   active-count)))))
                (dotimes (j ncols)
                  (unless (aref locked j)
                    (setq wide-sum (+ wide-sum (aref raw-content j)))))
                (let ((used 0)
                      (last-active nil))
                  (dotimes (j ncols)
                    (unless (aref locked j)
                      (setq last-active j)
                      (let ((share (max (aref min-content-widths j)
                                        min-wide
                                        (if (> wide-sum 0)
                                            (/ (* remaining (aref raw-content j))
                                               wide-sum)
                                          (/ remaining active-count)))))
                        (aset alloc j share)
                        (setq used (+ used share)))))
                  ;; Fix rounding shortfall/overshoot on the widest active column.
                  (when (and last-active (/= used remaining))
                    (let ((diff (- remaining used)))
                      (aset alloc last-active
                            (max (aref min-content-widths last-active)
                                 (+ (aref alloc last-active) diff))))))))))
        ;; Snap each column's inner width (content + 2*padding) to an exact
        ;; integer count of horizontal bar characters so box rules have no gaps.
        (let ((bar-counts (make-vector ncols 1)))
          (dotimes (j ncols)
            (let* ((desired-inner (+ (aref alloc j) pad-both))
                   (min-bars (aref min-bars-vec j))
                   (bars (if constrained
                             (max min-bars (floor desired-inner hbar-px))
                           (max min-bars (ceiling desired-inner hbar-px)))))
              (aset bar-counts j bars)))
          ;; When constrained, verify total bars fit within `avail-inner' and
          ;; distribute any spare bar slots to the most-compressed columns.
          (when constrained
            (let ((max-total-bars (max (cl-loop for mb across min-bars-vec sum mb)
                                       (floor avail-inner hbar-px)))
                  (total-bars (cl-loop for b across bar-counts sum b)))
              ;; Shrink widest columns if snapping overshot `max-total-bars'.
              (while (> total-bars max-total-bars)
                (let ((best-j -1)
                      (best-excess 0))
                  (dotimes (j ncols)
                    (let ((excess (- (aref bar-counts j) (aref min-bars-vec j))))
                      (when (> excess best-excess)
                        (setq best-excess excess
                              best-j j))))
                  (if (>= best-j 0)
                      (progn
                        (aset bar-counts best-j (1- (aref bar-counts best-j)))
                        (setq total-bars (1- total-bars)))
                    (setq total-bars max-total-bars))))
              ;; Give spare bars to columns with largest deficit vs natural width.
              (let ((can-grow t))
                (while (and can-grow (< total-bars max-total-bars))
                  (let ((best-j -1)
                        (best-deficit 0))
                    (dotimes (j ncols)
                      (let* ((cur-content (- (* (aref bar-counts j) hbar-px) pad-both))
                             (deficit (- (aref raw-content j) cur-content)))
                        (when (> deficit best-deficit)
                          (setq best-deficit deficit
                                best-j j))))
                    (if (>= best-j 0)
                        (progn
                          (aset bar-counts best-j (1+ (aref bar-counts best-j)))
                          (setq total-bars (1+ total-bars)))
                      (setq can-grow nil)))))))
          ;; Build actual propertized border segments and compute exact cumulative
          ;; border X coordinates (measuring cumulative rule prefix on GUI so
          ;; corner glyphs and sub-pixel rounding never drift!).
          (let ((hbar-segs (make-vector ncols ""))
                (seg-widths (make-vector ncols 0))
                (content-widths (make-vector ncols char-px))
                (border-xs (make-vector (1+ ncols) prefix-px))
                (graphic-p (markdown-table-widget-layout--ctx-graphic-p ctx))
                (rule-acc top-left)
                (cur-x prefix-px))
            (dotimes (j ncols)
              (let* ((seg (propertize (make-string (aref bar-counts j) hbar-char)
                                      'face border-face))
                     (seg-w (markdown-table-widget-layout--measure ctx seg))
                     (cw (max (aref min-content-widths j) (- seg-w pad-both))))
                (aset hbar-segs j seg)
                (aset seg-widths j seg-w)
                (aset content-widths j cw)
                (if graphic-p
                    (progn
                      (setq rule-acc (concat rule-acc seg))
                      (setq cur-x (+ prefix-px
                                     (markdown-table-widget-layout--measure ctx rule-acc)))
                      (aset border-xs (1+ j) cur-x)
                      (when (< (1+ j) ncols)
                        (setq rule-acc (concat rule-acc top-mid))))
                  (setq cur-x (+ cur-x vbar-px seg-w))
                  (aset border-xs (1+ j) cur-x))))
            (list :hbar-segs hbar-segs
                  :seg-widths seg-widths
                  :content-widths content-widths
                  :border-xs border-xs
                  :prefix-px prefix-px
                  :cell-padding cell-padding
                  :total-width (- (+ cur-x vbar-px) prefix-px))))))))

;;; Horizontal rule & row formatting

(defun markdown-table-widget-layout--make-rule (prefix left mid right
                                                hbar-segs border-face)
  "Build a rule line from PREFIX, LEFT, MID, RIGHT, HBAR-SEGS, BORDER-FACE."
  (let* ((ncols (length hbar-segs))
         (parts (list (propertize left 'face border-face) prefix))
         (mid-prop (propertize mid 'face border-face)))
    (dotimes (j ncols)
      (push (aref hbar-segs j) parts)
      (when (< (1+ j) ncols)
        (push mid-prop parts)))
    (push (propertize right 'face border-face) parts)
    (apply #'concat (nreverse parts))))

(defun markdown-table-widget-layout--render-visual-line (ctx
                                                         prefix
                                                         cells-line
                                                         alignments
                                                         geom
                                                         vbar
                                                         row-face)
  "Render one horizontal visual line of a table row using CTX.
PREFIX is prepended before the left border.  CELLS-LINE is a vector of
strings (one per column, already wrapped to fit).  ALIGNMENTS is a vector
of `left', `center', or `right'.  GEOM is the plist from
`markdown-table-widget-layout--allocate-columns'.  VBAR is the propertized
vertical border string.  ROW-FACE is the optional row background/style face."
  (let* ((ncols (length cells-line))
         (graphic-p (markdown-table-widget-layout--ctx-graphic-p ctx))
         (vbar-px (markdown-table-widget-layout--ctx-vbar-px ctx))
         (pad-px (markdown-table-widget-layout--ctx-pad-px ctx))
         (cell-padding (plist-get geom :cell-padding))
         (seg-widths (plist-get geom :seg-widths))
         (content-widths (plist-get geom :content-widths))
         (border-xs (plist-get geom :border-xs))
         (parts (list vbar prefix)))
    (dotimes (j ncols)
      (let* ((styled (aref cells-line j))
             (align (aref alignments j))
             (seg-w (aref seg-widths j))
             (cw (aref content-widths j))
             (text-w (markdown-table-widget-layout--measure ctx styled))
             (slack (max 0 (- cw text-w)))
             (left-extra (pcase align
                           ('right slack)
                           ('center (/ slack 2))
                           (_ 0))))
        (if graphic-p
            ;; Graphical frame with exact absolute `:align-to' alignment.
            (let* ((cell-start (+ (aref border-xs j) vbar-px))
                   (next-border (aref border-xs (1+ j)))
                   (text-start (+ cell-start pad-px left-extra)))
              ;; Left padding + alignment offset.
              (when (> text-start cell-start)
                (push (markdown-table-widget-layout--align-to-space
                       text-start row-face)
                      parts))
              ;; Cell text.
              (unless (string-empty-p styled)
                (push styled parts))
              ;; Right padding aligned strictly to `next-border'.
              (if (< (+ text-start text-w) next-border)
                  (push (markdown-table-widget-layout--align-to-space
                         next-border row-face)
                        parts)
                ;; Oversized atomic glyph fallback: still keep minimal right gap.
                (when (> pad-px 0)
                  (push (markdown-table-widget-layout--width-space pad-px row-face)
                        parts)))
              (push vbar parts))
          ;; Terminal / non-graphical frame: exact space characters.
          (let* ((left-cols (+ cell-padding left-extra))
                 (right-cols (max 0 (- seg-w left-cols text-w))))
            (push (markdown-table-widget-layout--term-spaces left-cols row-face)
                  parts)
            (unless (string-empty-p styled)
              (push styled parts))
            (push (markdown-table-widget-layout--term-spaces right-cols row-face)
                  parts)
            (push vbar parts)))))
    (apply #'concat (nreverse parts))))

(defun markdown-table-widget-layout--render-row-lines (ctx
                                                       first-prefix
                                                       cont-prefix
                                                       row-cells
                                                       alignments
                                                       geom
                                                       vbar
                                                       row-face
                                                       wrap-columns)
  "Render ROW-CELLS (vector of strings) into a list of visual line strings.
Uses measurement context CTX, prefixes FIRST-PREFIX and CONT-PREFIX,
column ALIGNMENTS, layout GEOM, vertical border VBAR, ROW-FACE, and
WRAP-COLUMNS."
  (let* ((ncols (length row-cells))
         (content-widths (plist-get geom :content-widths))
         (wrapped (make-vector ncols nil))
         (max-lines 1))
    ;; Wrap each cell in the row (measuring with `row-face' applied!).
    (dotimes (j ncols)
      (let* ((cell-styled (markdown-table-widget-layout--apply-row-face
                           (aref row-cells j) row-face))
             (wlines (if wrap-columns
                         (markdown-table-widget-layout--wrap-cell
                          ctx cell-styled (aref content-widths j))
                       (if (string-search "\n" cell-styled)
                           (split-string cell-styled "\n")
                         (list cell-styled)))))
        (aset wrapped j wlines)
        (setq max-lines (max max-lines (length wlines)))))
    ;; Assemble each visual line across all columns.
    (let ((result nil))
      (dotimes (line-idx max-lines)
        (let ((line-vec (make-vector ncols "")))
          (dotimes (j ncols)
            (let ((cell-lines (aref wrapped j)))
              (when (< line-idx (length cell-lines))
                (aset line-vec j (nth line-idx cell-lines)))))
          (push (markdown-table-widget-layout--render-visual-line
                 ctx
                 (if (= line-idx 0) first-prefix cont-prefix)
                 line-vec
                 alignments
                 geom
                 vbar
                 row-face)
                result)))
      (nreverse result))))

;;; Public layout entry point

(defun markdown-table-widget-layout-line-number-width (window graphic-p
                                                       &optional buffer)
  "Return the `display-line-numbers' gutter width in WINDOW.
Returns integer pixels when GRAPHIC-P is non-nil, or integer columns
otherwise (including the 2-column display padding).  When BUFFER is
non-nil, return 0 if WINDOW is not displaying BUFFER."
  (if (and (window-live-p window)
           (or (null buffer) (eq (window-buffer window) buffer))
           (fboundp 'line-number-display-width)
           (buffer-local-value 'display-line-numbers (window-buffer window)))
      (with-selected-window window
        (if graphic-p
            (or (line-number-display-width 'pixel) 0)
          (ceiling (or (line-number-display-width 'columns) 0))))
    0))

(defun markdown-table-widget-layout-available-width (window graphic-p
                                                     max-width-fraction)
  "Compute available table width in WINDOW (pixels if GRAPHIC-P, else cols).
Subtracts any active `display-line-numbers' gutter width, applies
MAX-WIDTH-FRACTION, and reserves a small safety margin so lines do not
trigger unwanted Emacs right-edge continuation wrapping."
  (let* ((raw-body
          (if (window-live-p window)
              (if graphic-p
                  (window-body-width window t)
                (window-body-width window))
            (if graphic-p
                (* (frame-width) (frame-char-width))
              (frame-width))))
         (lnum-w (markdown-table-widget-layout-line-number-width
                  window graphic-p (current-buffer)))
         (eff-body (max 0 (- raw-body lnum-w)))
         (char-w (if graphic-p
                     (max 1 (if (window-live-p window)
                                (frame-char-width (window-frame window))
                              (frame-char-width)))
                   1))
         (margin (if graphic-p (max 4 char-w) 1))
         (frac (max 0.1 (min 1.0 (or max-width-fraction 1.0)))))
    (max (* 10 char-w)
         (- (floor (* eff-body frac)) margin))))

(defun markdown-table-widget-layout-render (header-cells data-rows alignments
                                            first-prefix cont-prefix
                                            opts)
  "Lay out and render a Markdown table into `markdown-table-widget-rendered'.
HEADER-CELLS is a vector of propertized strings.
DATA-ROWS is a list of vectors of propertized strings.
ALIGNMENTS is a vector of `left', `center', or `right'.
FIRST-PREFIX is the prefix before the first line of the table;
CONT-PREFIX is the prefix on all continuation/subsequent lines.
OPTS is a `markdown-table-widget-layout-opts' struct."
  (let* ((source-buf (current-buffer))
         (window (or (markdown-table-widget-layout-opts-window opts)
                     (get-buffer-window source-buf t)
                     (selected-window)))
         (graphic-p (markdown-table-widget-layout-opts-graphic-p opts))
         (borders (if (markdown-table-widget-layout-opts-use-unicode-borders opts)
                      markdown-table-widget-layout--unicode-borders
                    markdown-table-widget-layout--ascii-borders))
         (border-face (markdown-table-widget-layout-opts-border-face opts))
         (header-face (markdown-table-widget-layout-opts-header-face opts))
         (zebra-face (markdown-table-widget-layout-opts-zebra-face opts))
         (zebra-p (markdown-table-widget-layout-opts-zebra-stripe opts))
         (row-sep-p (markdown-table-widget-layout-opts-row-separator opts))
         (wrap-p (markdown-table-widget-layout-opts-wrap-columns opts))
         (cell-padding (max 0 (or (markdown-table-widget-layout-opts-cell-padding opts) 1)))
         (vbar (propertize (markdown-table-widget-borders-vert borders)
                           'face border-face))
         (hbar-char (markdown-table-widget-borders-horiz borders))
         (hbar-one (propertize (char-to-string hbar-char) 'face border-face))
         (pad-str (make-string cell-padding ?\s))
         (measure-buf (markdown-table-widget-layout--get-measure-buffer source-buf))
         (cache (markdown-table-widget-layout--get-measure-cache
                 source-buf window graphic-p))
         (ctx (markdown-table-widget-layout--ctx-create
               :window window
               :graphic-p graphic-p
               :measure-buf measure-buf
               :cache cache
               :char-px 1
               :vbar-px 1
               :hbar-px 1
               :pad-px 0)))
    ;; Measure fundamental metric units in the current buffer/window context.
    (setf (markdown-table-widget-layout--ctx-char-px ctx)
          (max 1 (markdown-table-widget-layout--measure ctx "M")))
    (setf (markdown-table-widget-layout--ctx-vbar-px ctx)
          (max 1 (markdown-table-widget-layout--measure ctx vbar)))
    (setf (markdown-table-widget-layout--ctx-hbar-px ctx)
          (max 1 (markdown-table-widget-layout--measure ctx hbar-one)))
    (setf (markdown-table-widget-layout--ctx-pad-px ctx)
          (if (> cell-padding 0)
              (markdown-table-widget-layout--measure ctx pad-str)
            0))
    ;; Measure natural column widths (including header with header-face!).
    (let* ((ncols (length header-cells))
           (nat-widths (make-vector ncols 0))
           (min-widths (markdown-table-widget-layout--column-min-widths
                        ctx header-cells data-rows))
           (prefix-px (max (markdown-table-widget-layout--measure ctx first-prefix)
                           (markdown-table-widget-layout--measure ctx cont-prefix)))
           (padded-first (markdown-table-widget-layout--pad-prefix
                          ctx first-prefix prefix-px))
           (padded-cont (markdown-table-widget-layout--pad-prefix
                         ctx cont-prefix prefix-px)))
      (dotimes (j ncols)
        (let* ((hc (markdown-table-widget-layout--apply-row-face
                    (aref header-cells j) header-face))
               (w (markdown-table-widget-layout--measure-multiline ctx hc)))
          (aset nat-widths j (max (aref nat-widths j) w))))
      (dolist (row data-rows)
        (dotimes (j ncols)
          (let ((w (markdown-table-widget-layout--measure-multiline
                    ctx (aref row j))))
            (when (> w (aref nat-widths j))
              (aset nat-widths j w)))))
      ;; Compute column geometry.
      (let* ((avail-px (markdown-table-widget-layout-available-width
                        window graphic-p
                        (markdown-table-widget-layout-opts-max-width-fraction opts)))
             (geom (markdown-table-widget-layout--allocate-columns
                    ctx nat-widths min-widths avail-px prefix-px wrap-p
                    cell-padding borders border-face))
             (hbar-segs (plist-get geom :hbar-segs))
             (content-widths (plist-get geom :content-widths))
             (top-rule (markdown-table-widget-layout--make-rule
                        padded-first
                        (markdown-table-widget-borders-top-left borders)
                        (markdown-table-widget-borders-top-mid borders)
                        (markdown-table-widget-borders-top-right borders)
                        hbar-segs border-face))
             (mid-rule (markdown-table-widget-layout--make-rule
                        padded-cont
                        (markdown-table-widget-borders-mid-left borders)
                        (markdown-table-widget-borders-mid-mid borders)
                        (markdown-table-widget-borders-mid-right borders)
                        hbar-segs border-face))
             (bot-rule (markdown-table-widget-layout--make-rule
                        padded-cont
                        (markdown-table-widget-borders-bot-left borders)
                        (markdown-table-widget-borders-bot-mid borders)
                        (markdown-table-widget-borders-bot-right borders)
                        hbar-segs border-face))
             ;; Render header visual lines.
             (header-lines (markdown-table-widget-layout--render-row-lines
                            ctx padded-cont padded-cont
                            header-cells alignments geom vbar
                            header-face wrap-p))
             ;; Header overlay shows: top-rule + header lines.
             ;; Delimiter row gets its own overlay showing mid-rule (or bot-rule if no data rows).
             (header-str (string-join (cons top-rule header-lines) "\n"))
             (separator-str (if data-rows mid-rule bot-rule))
             ;; Render data rows (last row carries the bottom border).
             (num-rows (length data-rows))
             (row-idx 0)
             (rendered-rows nil))
        (dolist (row data-rows)
          (let* ((is-zebra (and zebra-p (= (mod row-idx 2) 1)))
                 (rface (when is-zebra zebra-face))
                 (rlines (markdown-table-widget-layout--render-row-lines
                          ctx padded-cont padded-cont
                          row alignments geom vbar rface wrap-p))
                 (is-last (= (1+ row-idx) num-rows))
                 (suffix-rule (cond
                               (is-last (list bot-rule))
                               (row-sep-p (list mid-rule))
                               (t nil)))
                 (row-str (string-join (append rlines suffix-rule) "\n")))
            (push row-str rendered-rows)
            (setq row-idx (1+ row-idx))))
        ;; Pre-compute truncated single-line sticky header cells and metrics so
        ;; per-window sticky headers align pixel-accurately with fringes,
        ;; margins, line numbers, and horizontal scroll.
        (let ((sticky-cells (make-vector ncols ""))
              (sticky-cell-widths (make-vector ncols 0)))
          (dotimes (j ncols)
            (let* ((raw-hc (aref header-cells j))
                   (has-nl (and (stringp raw-hc) (string-search "\n" raw-hc)))
                   (flat-hc (markdown-table-widget-layout--flatten-newlines raw-hc))
                   (hc (markdown-table-widget-layout--apply-row-face
                        flat-hc header-face))
                   (sc (if (or wrap-p has-nl)
                           (markdown-table-widget-layout--truncate-single-line
                            ctx hc (aref content-widths j) header-face)
                         hc)))
              (aset sticky-cells j sc)
              (aset sticky-cell-widths j
                    (markdown-table-widget-layout--measure ctx sc))))
          (let* ((sticky-data
                  (list :graphic-p graphic-p
                        :char-px (markdown-table-widget-layout--ctx-char-px ctx)
                        :vbar-px (markdown-table-widget-layout--ctx-vbar-px ctx)
                        :pad-px (markdown-table-widget-layout--ctx-pad-px ctx)
                        :cell-padding cell-padding
                        :cont-prefix cont-prefix
                        :cont-prefix-w (markdown-table-widget-layout--measure
                                        ctx cont-prefix)
                        :padded-cont padded-cont
                        :sticky-cells sticky-cells
                        :cell-widths sticky-cell-widths
                        :alignments alignments
                        :geom geom
                        :vbar vbar
                        :header-face header-face))
                 (sticky-str
                  (markdown-table-widget-layout-render-sticky-from-data
                   sticky-data 0 0 0)))
            (markdown-table-widget-rendered--create
             :header-string header-str
             :separator-string separator-str
             :row-strings (nreverse rendered-rows)
             :sticky-header sticky-str
             :sticky-data sticky-data
             :total-width (plist-get geom :total-width)
             :col-widths content-widths)))))))

(defun markdown-table-widget-layout--slice-terminal-cols (str drop-cols)
  "Drop DROP-COLS display columns from the left of terminal string STR."
  (if (<= drop-cols 0)
      str
    (let ((len (length str))
          (pos 0)
          (cols 0))
      (while (and (< pos len) (< cols drop-cols))
        (setq cols (+ cols (max 1 (char-width (aref str pos))))
              pos (1+ pos)))
      (let ((rest (substring str pos)))
        (if (> cols drop-cols)
            (concat (make-string (- cols drop-cols) ?\s) rest)
          rest)))))

(defun markdown-table-widget-layout-render-sticky-from-data (sticky-data
                                                             lnum-offset
                                                             lmargin-cols
                                                             hscroll-cols)
  "Render a single-line sticky header string from STICKY-DATA.
LNUM-OFFSET is the line-number gutter width (pixels on GUI, cols on
terminal).  LMARGIN-COLS is the left window margin width in columns
\(used on terminal frames; graphical `:align-to' skips fringes and
margins automatically).  HSCROLL-COLS is the window's horizontal scroll
in columns.  The returned string is safe for `header-line-format'
\(with `%' escaped as `%%')."
  (let* ((graphic-p (plist-get sticky-data :graphic-p))
         (char-px (plist-get sticky-data :char-px))
         (vbar-px (plist-get sticky-data :vbar-px))
         (pad-px (plist-get sticky-data :pad-px))
         (cell-padding (plist-get sticky-data :cell-padding))
         (cont-prefix (plist-get sticky-data :cont-prefix))
         (padded-cont (plist-get sticky-data :padded-cont))
         (sticky-cells (plist-get sticky-data :sticky-cells))
         (cell-widths (plist-get sticky-data :cell-widths))
         (alignments (plist-get sticky-data :alignments))
         (geom (plist-get sticky-data :geom))
         (vbar (plist-get sticky-data :vbar))
         (header-face (plist-get sticky-data :header-face))
         (ncols (length sticky-cells))
         (seg-widths (plist-get geom :seg-widths))
         (content-widths (plist-get geom :content-widths))
         (border-xs (plist-get geom :border-xs))
         (prefix-px (plist-get geom :prefix-px)))
    (if graphic-p
        ;; Graphical frame: use absolute `:align-to' pixel coordinates shifted
        ;; by `lnum-offset' and `hscroll-px'.  In Emacs `header-line-format',
        ;; `:align-to (X)' measures from the left edge of the text area,
        ;; automatically skipping left-fringe, left-margin, and left-scroll-bar.
        (let* ((hscroll-px (* (max 0 hscroll-cols) char-px))
               (shift (- lnum-offset hscroll-px))
               (parts nil)
               (first-border-x (+ (aref border-xs 0) shift)))
          ;; Position to start of prefix / left border.
          (cond
           ((<= hscroll-px 0)
            (push (markdown-table-widget-layout--align-to-space lnum-offset nil)
                  parts)
            (unless (string-empty-p cont-prefix)
              (push cont-prefix parts))
            (when (> prefix-px (plist-get sticky-data :cont-prefix-w))
              (push (markdown-table-widget-layout--align-to-space
                     (+ lnum-offset prefix-px) nil)
                    parts))
            (push vbar parts))
           ((>= first-border-x lnum-offset)
            (push (markdown-table-widget-layout--align-to-space
                   first-border-x nil)
                  parts)
            (push vbar parts))
           (t
            (push (markdown-table-widget-layout--align-to-space lnum-offset nil)
                  parts)))
          (dotimes (j ncols)
            (let* ((styled (aref sticky-cells j))
                   (align (aref alignments j))
                   (cw (aref content-widths j))
                   (text-w (aref cell-widths j))
                   (slack (max 0 (- cw text-w)))
                   (left-extra (pcase align
                                 ('right slack)
                                 ('center (/ slack 2))
                                 (_ 0)))
                   (cell-start (+ (aref border-xs j) vbar-px shift))
                   (next-border (+ (aref border-xs (1+ j)) shift))
                   (text-start (+ cell-start pad-px left-extra)))
              ;; Only emit columns that end past the left edge of the text area.
              (when (> next-border lnum-offset)
                (if (>= text-start lnum-offset)
                    (progn
                      (when (> text-start (max cell-start lnum-offset))
                        (push (markdown-table-widget-layout--align-to-space
                               text-start header-face)
                              parts))
                      (unless (string-empty-p styled)
                        (push styled parts))
                      (if (< (+ text-start text-w) next-border)
                          (push (markdown-table-widget-layout--align-to-space
                                 next-border header-face)
                                parts)
                        (when (> pad-px 0)
                          (push (markdown-table-widget-layout--width-space
                                 pad-px header-face)
                                parts))))
                  ;; Cell text start scrolled off left; fill cleanly to border.
                  (push (markdown-table-widget-layout--align-to-space
                         next-border header-face)
                        parts))
                (push vbar parts))))
          (markdown-table-widget-layout--escape-mode-line
           (apply #'concat (nreverse parts))))
      ;; Terminal frame: exact character-column spaces + optional hscroll slice.
      (let ((parts (list vbar padded-cont)))
        (dotimes (j ncols)
          (let* ((styled (aref sticky-cells j))
                 (align (aref alignments j))
                 (seg-w (aref seg-widths j))
                 (cw (aref content-widths j))
                 (text-w (aref cell-widths j))
                 (slack (max 0 (- cw text-w)))
                 (left-extra (pcase align
                               ('right slack)
                               ('center (/ slack 2))
                               (_ 0)))
                 (left-cols (+ cell-padding left-extra))
                 (right-cols (max 0 (- seg-w left-cols text-w))))
            (push (markdown-table-widget-layout--term-spaces left-cols header-face)
                  parts)
            (unless (string-empty-p styled)
              (push styled parts))
            (push (markdown-table-widget-layout--term-spaces right-cols header-face)
                  parts)
            (push vbar parts)))
        (let* ((line (apply #'concat (nreverse parts)))
               (sliced (markdown-table-widget-layout--slice-terminal-cols
                        line hscroll-cols))
               (gutter (+ (max 0 lmargin-cols) (max 0 lnum-offset))))
          (markdown-table-widget-layout--escape-mode-line
           (if (> gutter 0)
               (concat (make-string gutter ?\s) sliced)
             sliced)))))))

(provide 'markdown-table-widget-layout)
;;; markdown-table-widget-layout.el ends here
