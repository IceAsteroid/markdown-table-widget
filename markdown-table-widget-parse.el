;;; markdown-table-widget-parse.el --- Markdown table parsing for markdown-table-widget -*- lexical-binding: t; -*-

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

;; Parsing and cell-content extraction for GitHub Flavored Markdown (GFM)
;; pipe tables.  Uses tree-sitter (`pipe_table' nodes) when a `markdown'
;; parser is active in the current buffer, and falls back to a linear-time
;; GFM line scanner otherwise (e.g., in `markdown-mode' or `gfm-mode').
;;
;; Even when tree-sitter locates the table boundaries, individual pipe rows
;; are split with a deterministic GFM row splitter to avoid upstream
;; tree-sitter-markdown quirks on adjacent empty cells such as `|| 2 ||'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'treesit nil t)

(declare-function treesit-available-p "treesit")
(declare-function treesit-parser-create "treesit")
(declare-function treesit-parser-root-node "treesit")
(declare-function treesit-parser-list "treesit")
(declare-function treesit-parser-included-ranges "treesit")
(declare-function treesit-buffer-root-node "treesit")
(declare-function treesit-query-capture "treesit")
(declare-function treesit-node-at "treesit")
(declare-function treesit-node-type "treesit")
(declare-function treesit-node-parent "treesit")
(declare-function treesit-node-start "treesit")
(declare-function treesit-node-end "treesit")
(declare-function treesit-node-children "treesit")
(declare-function treesit-language-available-p "treesit")
(declare-function treesit-language-at "treesit")
(declare-function treesit-update-ranges "treesit")
(declare-function button-at "button")
(declare-function markdown-ts--follow-fragment "markdown-ts-mode")
(declare-function markdown-ts--resolve-link-ref "markdown-ts-mode")

;;; Data structures

(cl-defstruct (markdown-table-widget-parsed-row
               (:constructor markdown-table-widget-parsed-row--create)
               (:copier nil))
  "A single parsed row from a Markdown pipe table."
  (bol 0 :type integer)
  (eol 0 :type integer)
  (delim-bol nil) ; For header rows: line-beginning-position of the delimiter row.
  (delim-eol nil) ; For header rows: line-end-position of the delimiter row.
  (prefix-beg 0 :type integer)
  (prefix-end 0 :type integer)
  (cells nil)) ; Vector of (BEG . END) buffer positions per cell.

(cl-defstruct (markdown-table-widget-parsed-table
               (:constructor markdown-table-widget-parsed-table--create)
               (:copier nil))
  "A parsed GitHub Flavored Markdown pipe table."
  (start 0 :type integer) ; Line-beginning-position of header row.
  (end 0 :type integer)   ; Line-end-position of final row.
  (prefix "" :type string)      ; Visual prefix on the first line.
  (cont-prefix "" :type string) ; Visual prefix on continuation/subsequent lines.
  (alignments nil) ; Vector of `left', `center', or `right'.
  (header nil)     ; `markdown-table-widget-parsed-row'.
  (rows nil))      ; List of `markdown-table-widget-parsed-row' for data rows.

;;; Link and button interaction for widget cells

(defun markdown-table-widget-parse--open-url (url &optional target-win)
  "Open Markdown link URL, using TARGET-WIN when live.
Supports `#fragment' anchors, URI schemes (`https:', `mailto:', etc.),
and local/relative file paths."
  (when (and (stringp url) (not (string-empty-p url)))
    (let ((buf (if (and (window-live-p target-win)
                        (window-buffer target-win))
                   (window-buffer target-win)
                 (current-buffer))))
      (cond
       ((string-prefix-p "#" url)
        (when (window-live-p target-win)
          (select-window target-win))
        (if (fboundp 'markdown-ts--follow-fragment)
            (markdown-ts--follow-fragment (substring url 1))
          (message "Markdown fragment link: %s" url)))
       ((string-match-p "\\`[a-zA-Z][a-zA-Z0-9+.-]*:" url)
        (browse-url url))
       (t
        (with-current-buffer buf
          (find-file url)))))))

(defun markdown-table-widget-parse--open-link (event-or-pos)
  "Open the Markdown link URL at EVENT-OR-POS.
Supports `#fragment' anchors, URI schemes (`https:', `mailto:', etc.),
and local/relative file paths."
  (interactive "e")
  (let* ((target-win (when (mouse-event-p event-or-pos)
                       (posn-window (event-start event-or-pos))))
         (url
          (cond
           ((mouse-event-p event-or-pos)
            (let* ((posn (event-start event-or-pos))
                   (str-info (posn-string posn)))
              (when str-info
                (get-text-property (cdr str-info)
                                   'markdown-table-widget-url
                                   (car str-info)))))
           (t
            (get-text-property (point) 'markdown-table-widget-url)))))
    (markdown-table-widget-parse--open-url url target-win)))

(defvar markdown-table-widget-parse--link-keymap
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] #'markdown-table-widget-parse--open-link)
    (define-key map [mouse-2] #'markdown-table-widget-parse--open-link)
    (define-key map [header-line mouse-1] #'markdown-table-widget-parse--open-link)
    (define-key map [header-line mouse-2] #'markdown-table-widget-parse--open-link)
    map)
  "Keymap placed on inline links rendered inside table widget cells.")

(defun markdown-table-widget-parse--activate-button (event-or-pos)
  "Activate a copied Emacs button inside a table widget at EVENT-OR-POS.
Emacs's `button-at' inspects buffer text rather than overlay
`before-string's; this handler reads `mouse-action', `action',
`button-data', and `help-echo' from the clicked string span and
resolves the live buffer button via row-relative offset."
  (interactive "e")
  (let* ((mouse-p (mouse-event-p event-or-pos))
         (posn (and mouse-p (event-start event-or-pos)))
         (target-win (and posn (posn-window posn)))
         (str-info (and posn (posn-string posn)))
         (str (and str-info (car str-info)))
         (idx (and str-info (cdr str-info))))
    (when (and (stringp str) (integerp idx)
               (<= 0 idx) (< idx (length str)))
      (let* ((mouse-action (and mouse-p
                                (get-text-property idx 'mouse-action str)))
             (action (or mouse-action
                         (get-text-property idx 'action str)))
             (data (get-text-property idx 'button-data str))
             (help (get-text-property idx 'help-echo str))
             (offset (get-text-property idx 'markdown-table-widget-button-offset str))
             (buf (if (and (window-live-p target-win)
                           (window-buffer target-win))
                      (window-buffer target-win)
                    (current-buffer)))
             (run-in-buf
              (lambda (fn)
                (if (and (window-live-p target-win)
                         (eq (window-buffer target-win) buf))
                    (progn
                      (unless (eq target-win (selected-window))
                        (select-window target-win))
                      (with-current-buffer buf
                        (funcall fn)))
                  (with-current-buffer buf
                    (funcall fn))))))
        (cond
         ((and (markerp action) (marker-buffer action))
          (save-selected-window
            (select-window (display-buffer (marker-buffer action)))
            (goto-char action)
            (recenter 0)))
         ((and (functionp action) (not (eq action #'ignore)))
          (funcall
           run-in-buf
           (lambda ()
             (let* ((pt (and posn (posn-point posn)))
                    (row-base
                     (cond
                      ((and (integerp pt)
                            (<= (point-min) pt)
                            (<= pt (point-max)))
                       (save-excursion
                         (goto-char pt)
                         (line-beginning-position)))
                      ((and (window-live-p target-win)
                            (let ((m (window-parameter
                                      target-win
                                      'markdown-table-widget-sticky-start)))
                              (and (markerp m)
                                   (eq (marker-buffer m) (current-buffer))
                                   (marker-position m)))))))
                    (live-pos (and (integerp row-base)
                                   (integerp offset)
                                   (+ row-base offset)))
                    (live-btn (and (integerp live-pos)
                                   (<= (point-min) live-pos)
                                   (< live-pos (point-max))
                                   (require 'button nil t)
                                   (fboundp 'button-at)
                                   (button-at live-pos)))
                    (area-btn
                     (unless (or data live-btn)
                       (let ((bbeg (or (previous-single-property-change
                                        (1+ idx) 'button str)
                                       0))
                             (bend (or (next-single-property-change
                                        idx 'button str)
                                       (length str))))
                         (cons (substring str bbeg bend) (- idx bbeg)))))
                    (arg (or data live-btn area-btn)))
               (funcall action arg)))))
         ((and (stringp help)
               (or (string-prefix-p "#" help)
                   (string-match-p "\\`[a-zA-Z][a-zA-Z0-9+.-]*:" help)))
          (markdown-table-widget-parse--open-url help target-win)))))))

(defvar markdown-table-widget-parse--button-keymap
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] #'markdown-table-widget-parse--activate-button)
    (define-key map [mouse-2] #'markdown-table-widget-parse--activate-button)
    (define-key map [header-line mouse-1]
                #'markdown-table-widget-parse--activate-button)
    (define-key map [header-line mouse-2]
                #'markdown-table-widget-parse--activate-button)
    map)
  "Keymap placed on copied Emacs buttons rendered inside table widgets.")

;;; Low-level GFM row and delimiter parsing

(defun markdown-table-widget-parse--count-backslashes-before (pos limit)
  "Count consecutive backslashes immediately before POS, stopping at LIMIT."
  (let ((count 0)
        (p (1- pos)))
    (while (and (>= p limit) (eq (char-after p) ?\\))
      (setq count (1+ count)
            p (1- p)))
    count))

(defun markdown-table-widget-parse--trim-bounds (beg end)
  "Trim horizontal whitespace (and stray CR) from buffer range [BEG, END).
Whitespace carrying a `display' property is preserved."
  (while (and (< beg end)
              (memq (char-after beg) '(?\s ?\t ?\r))
              (not (get-text-property beg 'display)))
    (setq beg (1+ beg)))
  (while (and (> end beg)
              (memq (char-before end) '(?\s ?\t ?\r))
              (not (get-text-property (1- end) 'display)))
    (setq end (1- end)))
  (cons beg end))

(defun markdown-table-widget-parse--split-row (beg end)
  "Split GFM pipe-table row content in buffer range [BEG, END).
Return a list of (CELL-BEG . CELL-END) cons cells for each cell,
or nil if the range is empty/blank.  Handles optional leading and
trailing pipes, consecutive empty cells (`||'), and backslash-escaped
pipes (`\\|' vs `\\\\|')."
  (let ((s beg)
        (e end))
    (while (and (< s e) (memq (char-after s) '(?\s ?\t ?\r)))
      (setq s (1+ s)))
    (while (and (> e s) (memq (char-before e) '(?\s ?\t ?\r)))
      (setq e (1- e)))
    (when (< s e)
      ;; Strip optional leading pipe.
      (when (eq (char-after s) ?|)
        (setq s (1+ s)))
      ;; Strip optional unescaped trailing pipe.
      (when (and (< s e)
                 (eq (char-before e) ?|)
                 (cl-evenp (markdown-table-widget-parse--count-backslashes-before
                            (1- e) s)))
        (setq e (1- e)))
      (let ((cells nil)
            (cell-start s)
            (pos s))
        (while (< pos e)
          (let ((ch (char-after pos)))
            (cond
             ((and (eq ch ?\\) (< (1+ pos) e))
              (setq pos (+ pos 2)))
             ((eq ch ?|)
              (push (markdown-table-widget-parse--trim-bounds cell-start pos)
                    cells)
              (setq cell-start (1+ pos)
                    pos (1+ pos)))
             (t
              (setq pos (1+ pos))))))
        (push (markdown-table-widget-parse--trim-bounds cell-start e) cells)
        (nreverse cells)))))

(defun markdown-table-widget-parse--has-unescaped-pipe-p (beg end)
  "Return non-nil if buffer range [BEG, END) contains an unescaped `|'."
  (let ((pos beg)
        (found nil))
    (while (and (< pos end) (not found))
      (let ((ch (char-after pos)))
        (cond
         ((and (eq ch ?\\) (< (1+ pos) end))
          (setq pos (+ pos 2)))
         ((eq ch ?|)
          (setq found t))
         (t
          (setq pos (1+ pos))))))
    found))

(defun markdown-table-widget-parse--parse-delimiter-row (beg end)
  "Parse GFM table delimiter row in buffer range [BEG, END).
Return a vector of alignment symbols (`left', `center', `right') if
[BEG, END) is a valid GFM delimiter row, or nil otherwise."
  (when (markdown-table-widget-parse--has-unescaped-pipe-p beg end)
    (let ((cells (markdown-table-widget-parse--split-row beg end))
          (aligns nil)
          (valid t))
      (when cells
        (dolist (cell cells)
          (when valid
            (let* ((cbeg (car cell))
                   (cend (cdr cell))
                   (len (- cend cbeg)))
              (if (<= len 0)
                  (setq valid nil)
                (let* ((left-colon (eq (char-after cbeg) ?:))
                       (right-colon (and (> len (if left-colon 1 0))
                                         (eq (char-before cend) ?:)))
                       (dash-beg (if left-colon (1+ cbeg) cbeg))
                       (dash-end (if right-colon (1- cend) cend))
                       (pos dash-beg))
                  (if (<= dash-end dash-beg)
                      (setq valid nil)
                    (while (and (< pos dash-end)
                                (eq (char-after pos) ?-))
                      (setq pos (1+ pos)))
                    (if (< pos dash-end)
                        (setq valid nil)
                      (push (cond
                             ((and left-colon right-colon) 'center)
                             (right-colon 'right)
                             (t 'left))
                            aligns))))))))
        (when (and valid aligns)
          (vconcat (nreverse aligns)))))))

(defun markdown-table-widget-parse--line-prefix-end (bol eol)
  "Return buffer position after blockquote markers and indentation on [BOL, EOL).
Only consumes blockquote prefixes (`> ') and horizontal whitespace."
  (let ((pos bol)
        (continue t))
    (while (and continue (< pos eol))
      (let ((start pos))
        (while (and (< pos eol) (memq (char-after pos) '(?\s ?\t)))
          (setq pos (1+ pos)))
        (if (and (< pos eol) (eq (char-after pos) ?>))
            (progn
              (setq pos (1+ pos))
              (when (and (< pos eol) (eq (char-after pos) ?\s))
                (setq pos (1+ pos))))
          (setq pos start)
          (while (and (< pos eol) (memq (char-after pos) '(?\s ?\t)))
            (setq pos (1+ pos)))
          (setq continue nil))))
    pos))

(defun markdown-table-widget-parse--blockquote-depth (bol eol)
  "Return the count of `>' blockquote markers at the start of [BOL, EOL)."
  (let ((pos bol)
        (depth 0)
        (continue t))
    (while (and continue (< pos eol))
      (while (and (< pos eol) (memq (char-after pos) '(?\s ?\t)))
        (setq pos (1+ pos)))
      (if (and (< pos eol) (eq (char-after pos) ?>))
          (setq depth (1+ depth)
                pos (1+ pos))
        (setq continue nil)))
    depth))

(defun markdown-table-widget-parse--fence-info (pos eol)
  "Check if [POS, EOL) starts a fenced code block delimiter.
Return (CHAR . COUNT) if it opens/closes a fence, or nil."
  (let ((p pos)
        (spaces 0))
    (while (and (< p eol) (< spaces 4) (eq (char-after p) ?\s))
      (setq p (1+ p)
            spaces (1+ spaces)))
    (when (and (< spaces 4) (< p eol) (memq (char-after p) '(?` ?~)))
      (let ((ch (char-after p))
            (count 0))
        (while (and (< p eol) (eq (char-after p) ch))
          (setq p (1+ p)
                count (1+ count)))
        (when (>= count 3)
          ;; Backtick fence info string cannot contain backticks.
          (let ((valid t)
                (q p))
            (when (eq ch ?`)
              (while (and (< q eol) valid)
                (when (eq (char-after q) ?`)
                  (setq valid nil))
                (setq q (1+ q))))
            (when valid
              (cons ch count))))))))

(defun markdown-table-widget-parse--closing-fence-p (pos eol fence-char fence-len)
  "Return non-nil if [POS, EOL) closes a fence of FENCE-CHAR and FENCE-LEN."
  (let ((p pos)
        (spaces 0))
    (while (and (< p eol) (< spaces 4) (eq (char-after p) ?\s))
      (setq p (1+ p)
            spaces (1+ spaces)))
    (when (and (< spaces 4) (< p eol) (eq (char-after p) fence-char))
      (let ((count 0))
        (while (and (< p eol) (eq (char-after p) fence-char))
          (setq p (1+ p)
                count (1+ count)))
        (when (>= count fence-len)
          (while (and (< p eol) (memq (char-after p) '(?\s ?\t)))
            (setq p (1+ p)))
          (= p eol))))))

(defun markdown-table-widget-parse--column-width (beg end)
  "Return visual column width of indentation in buffer range [BEG, END).
Expands tab characters using `tab-width'."
  (let ((col 0)
        (tw (max 1 tab-width))
        (p beg))
    (while (< p end)
      (let ((ch (char-after p)))
        (cond
         ((eq ch ?\s) (setq col (1+ col)))
         ((eq ch ?\t) (setq col (* (1+ (/ col tw)) tw)))
         (t (setq col (1+ col)))))
      (setq p (1+ p)))
    col))

(defun markdown-table-widget-parse--list-marker-end (pos eol)
  "Return buffer position after a Markdown list marker at [POS, EOL), or nil.
Matches unordered markers (`- ', `* ', `+ ') and ordered markers (`1. ', `1) ')."
  (when (< pos eol)
    (let ((ch (char-after pos)))
      (cond
       ;; Unordered list marker: `-', `*', or `+' followed by space/tab.
       ((and (memq ch '(?- ?* ?+))
             (< (1+ pos) eol)
             (memq (char-after (1+ pos)) '(?\s ?\t)))
        (let ((p (+ pos 2)))
          (while (and (< p eol) (memq (char-after p) '(?\s ?\t)))
            (setq p (1+ p)))
          p))
       ;; Ordered list marker: 1-9 ASCII digits followed by `.' or `)' + space/tab.
       ((and (>= ch ?0) (<= ch ?9))
        (let ((p pos)
              (digits 0))
          (while (and (< p eol) (< digits 9)
                      (let ((c (char-after p)))
                        (and (>= c ?0) (<= c ?9))))
            (setq p (1+ p)
                  digits (1+ digits)))
          (when (and (> digits 0)
                     (< (1+ p) eol)
                     (memq (char-after p) '(?. ?\)))
                     (memq (char-after (1+ p)) '(?\s ?\t)))
            (setq p (+ p 2))
            (while (and (< p eol) (memq (char-after p) '(?\s ?\t)))
              (setq p (1+ p)))
            p)))))))

(defun markdown-table-widget-parse--bq-prefix-end (bol eol)
  "Return position after blockquote markers (`> ') on [BOL, EOL), before indent."
  (let ((pos bol)
        (after-bq bol)
        (continue t))
    (while (and continue (< pos eol))
      (while (and (< pos eol) (memq (char-after pos) '(?\s ?\t)))
        (setq pos (1+ pos)))
      (if (and (< pos eol) (eq (char-after pos) ?>))
          (progn
            (setq pos (1+ pos))
            (when (and (< pos eol) (eq (char-after pos) ?\s))
              (setq pos (1+ pos)))
            (setq after-bq pos))
        (setq continue nil)))
    after-bq))

(defun markdown-table-widget-parse--block-interrupt-p (pos eol)
  "Return non-nil if content [POS, EOL) interrupts a GFM pipe table."
  (if (>= pos eol)
      t
    (let ((ch (char-after pos)))
      (or
       ;; Blank line.
       (let ((p pos))
         (while (and (< p eol) (memq (char-after p) '(?\s ?\t ?\r)))
           (setq p (1+ p)))
         (= p eol))
       ;; Fenced code block.
       (markdown-table-widget-parse--fence-info pos eol)
       ;; ATX heading (`# ...').
       (and (eq ch ?#)
            (let ((p pos)
                  (hashes 0))
              (while (and (< p eol) (< hashes 7) (eq (char-after p) ?#))
                (setq p (1+ p) hashes (1+ hashes)))
              (and (<= hashes 6)
                   (or (= p eol) (memq (char-after p) '(?\s ?\t ?\r))))))
       ;; Thematic break (no pipe on line, >= 3 matching `-`, `*`, or `_`).
       (and (memq ch '(?- ?* ?_))
            (not (markdown-table-widget-parse--has-unescaped-pipe-p pos eol))
            (let ((p pos)
                  (cnt 0)
                  (ok t))
              (while (and (< p eol) ok)
                (let ((c (char-after p)))
                  (cond
                   ((eq c ch) (setq cnt (1+ cnt)))
                   ((memq c '(?\s ?\t ?\r)) nil)
                   (t (setq ok nil))))
                (setq p (1+ p)))
              (and ok (>= cnt 3))))
       ;; List item (`- ...', `* ...', `+ ...', `1. ...') interrupts a table
       ;; even if the list item text happens to contain `|'.
       (and (markdown-table-widget-parse--list-marker-end pos eol) t)
       ;; Require an unescaped pipe on body rows in the fallback scanner.
       (not (markdown-table-widget-parse--has-unescaped-pipe-p pos eol))))))

;;; Unified table builder from a span of lines

(defun markdown-table-widget-parse--normalize-cells (cells ncols)
  "Normalize list CELLS to a vector of length NCOLS.
Missing cells are padded with empty spans `(0 . 0)'."
  (let ((vec (make-vector ncols '(0 . 0)))
        (i 0))
    (while (and cells (< i ncols))
      (aset vec i (car cells))
      (setq cells (cdr cells)
            i (1+ i)))
    vec))

(defun markdown-table-widget-parse--build-table (header-bol header-eol
                                                delim-bol delim-eol
                                                alignments
                                                body-line-bounds
                                                &optional header-content-start)
  "Construct a `markdown-table-widget-parsed-table' from line bounds.
HEADER-BOL..HEADER-EOL is the header row, DELIM-BOL..DELIM-EOL is the
delimiter row with ALIGNMENTS, and BODY-LINE-BOUNDS is a list of
\(BOL . EOL) pairs for subsequent body rows.
Optional HEADER-CONTENT-START overrides where header content starts
after any leading prefix (useful for tree-sitter `pipe_table' nodes)."
  (let* ((h-pref-end (or header-content-start
                         (markdown-table-widget-parse--line-prefix-end
                          header-bol header-eol)))
         (d-pref-end (markdown-table-widget-parse--line-prefix-end
                      delim-bol delim-eol))
         (header-cells (markdown-table-widget-parse--split-row
                        h-pref-end header-eol))
         (body-parsed nil)
         (ncols (max (length alignments) (length header-cells))))
    (when header-cells
      (dolist (bounds body-line-bounds)
        (let* ((rbol (car bounds))
               (reol (cdr bounds))
               (rpref-end (markdown-table-widget-parse--line-prefix-end
                           rbol reol))
               (rcells (markdown-table-widget-parse--split-row rpref-end reol)))
          (when rcells
            (setq ncols (max ncols (length rcells)))
            (push (list rbol reol rpref-end rcells) body-parsed))))
      (setq body-parsed (nreverse body-parsed))
      ;; Normalize alignment vector to ncols.
      (let* ((norm-aligns
              (let ((v (make-vector ncols 'left)))
                (dotimes (i (min ncols (length alignments)))
                  (aset v i (aref alignments i)))
                v))
             (prefix-str (markdown-table-widget-parse--clean-prefix
                          header-bol h-pref-end))
             (cont-prefix-str (markdown-table-widget-parse--clean-prefix
                               delim-bol d-pref-end))
             (header-row
              (markdown-table-widget-parsed-row--create
               :bol header-bol
               :eol header-eol
               :delim-bol delim-bol
               :delim-eol delim-eol
               :prefix-beg header-bol
               :prefix-end h-pref-end
               :cells (markdown-table-widget-parse--normalize-cells
                       header-cells ncols)))
             (data-rows
              (mapcar
               (lambda (item)
                 (markdown-table-widget-parsed-row--create
                  :bol (nth 0 item)
                  :eol (nth 1 item)
                  :prefix-beg (nth 0 item)
                  :prefix-end (nth 2 item)
                  :cells (markdown-table-widget-parse--normalize-cells
                          (nth 3 item) ncols)))
               body-parsed))
             (final-eol (if data-rows
                            (markdown-table-widget-parsed-row-eol
                             (car (last data-rows)))
                          delim-eol)))
        (markdown-table-widget-parsed-table--create
         :start header-bol
         :end final-eol
         :prefix prefix-str
         :cont-prefix cont-prefix-str
         :alignments norm-aligns
         :header header-row
         :rows data-rows)))))

;;; Tree-sitter backend (`markdown-ts-mode' and any `markdown' parser)

(defun markdown-table-widget-parse--treesit-available-p ()
  "Return non-nil if the current buffer has an active `markdown' ts parser."
  (and (require 'treesit nil t)
       (fboundp 'treesit-available-p)
       (treesit-available-p)
       (fboundp 'treesit-parser-list)
       (fboundp 'treesit-buffer-root-node)
       (fboundp 'treesit-node-at)
       (treesit-parser-list nil 'markdown)
       t))

(defun markdown-table-widget-parse--from-ts-node (node)
  "Parse a tree-sitter `pipe_table' NODE into a parsed table struct.
Return nil if NODE does not form a valid pipe table or lies outside the
accessible (narrowed) region of the current buffer."
  (save-excursion
    (let* ((t-start (treesit-node-start node))
           (raw-end (treesit-node-end node))
           ;; `pipe_table' often includes the trailing newline; accept it if
           ;; narrowing stops right before that final newline.
           (t-end (if (and (> raw-end (point-max))
                           (= raw-end (1+ (point-max))))
                      (point-max)
                    raw-end)))
      (when (and (>= t-start (point-min))
                 (<= t-end (point-max)))
        (goto-char t-start)
        (let* ((header-bol (line-beginning-position))
               (header-eol (line-end-position)))
          ;; Advance to delimiter row (line immediately following header).
          (when (zerop (forward-line 1))
            (let* ((delim-bol (line-beginning-position))
                   (delim-eol (line-end-position))
                   (d-pref-end (markdown-table-widget-parse--line-prefix-end
                                delim-bol delim-eol))
                   (alignments (markdown-table-widget-parse--parse-delimiter-row
                                d-pref-end delim-eol)))
              (when alignments
                ;; Collect all remaining lines within node bounds.
                ;; Note: `t-end' often sits on the newline after the final row,
                ;; or at the start of the next line.
                (let ((body-bounds nil)
                      (limit (save-excursion
                               (goto-char t-end)
                               (if (and (> t-end delim-eol) (bolp))
                                   (1- t-end)
                                 t-end))))
                  (while (and (zerop (forward-line 1))
                              (bolp)
                              (not (eobp))
                              (<= (point) limit))
                    (let ((rbol (line-beginning-position))
                          (reol (line-end-position)))
                      (when (and (< rbol reol) (<= rbol limit))
                        (let ((rpref (markdown-table-widget-parse--line-prefix-end
                                      rbol reol)))
                          (when (< rpref reol)
                            (push (cons rbol reol) body-bounds))))))
                  (markdown-table-widget-parse--build-table
                   header-bol header-eol
                   delim-bol delim-eol
                   alignments
                   (nreverse body-bounds)
                   t-start))))))))))

(defun markdown-table-widget-parse--tables-treesit (beg end)
  "Find all parsed Markdown tables overlapping [BEG, END) via tree-sitter."
  (let* ((root (treesit-buffer-root-node 'markdown))
         (captures (and root
                        (treesit-query-capture
                         root '((pipe_table) @table) beg end)))
         (tables nil)
         (seen-starts nil))
    (dolist (cap captures)
      (let* ((node (cdr cap))
             (nstart (treesit-node-start node)))
        (unless (member nstart seen-starts)
          (push nstart seen-starts)
          (when-let* ((tbl (markdown-table-widget-parse--from-ts-node node)))
            (push tbl tables)))))
    (nreverse tables)))

(defun markdown-table-widget-parse--table-at-point-treesit (pos)
  "Return the parsed Markdown table at POS using tree-sitter, or nil."
  (let ((node (treesit-node-at pos 'markdown)))
    (while (and node (not (equal (treesit-node-type node) "pipe_table")))
      (setq node (treesit-node-parent node)))
    ;; If POS is in a leading prefix (`> ', indent, or list marker `- ')
    ;; before the table on the same line, check the content start as well.
    (unless node
      (save-excursion
        (goto-char pos)
        (let* ((bol (line-beginning-position))
               (eol (line-end-position))
               (pref-end (markdown-table-widget-parse--line-prefix-end bol eol))
               (list-end (markdown-table-widget-parse--list-marker-end pref-end eol))
               (target (or list-end pref-end)))
          (when (and (< pos target) (< target eol))
            (setq node (treesit-node-at target 'markdown))
            (while (and node (not (equal (treesit-node-type node) "pipe_table")))
              (setq node (treesit-node-parent node)))))))
    (when node
      (markdown-table-widget-parse--from-ts-node node))))

;;; Linear-time fallback scanner (for `markdown-mode' / non-ts buffers)

(defun markdown-table-widget-parse--tables-fallback (beg end)
  "Find all GFM pipe tables overlapping [BEG, END) via a linear line scan.
Skips fenced code blocks (` ``` ' and `~~~') and top-level indented code
blocks (4+ columns outside list items), while supporting tables inside
blockquotes and list items (including tables starting on a list marker)."
  (save-excursion
    (goto-char (point-min))
    (let ((tables nil)
          (in-fence nil) ; (CHAR . LEN) or nil
          (fence-bq-depth 0)
          (list-content-col nil) ; Indentation column of active list context, or nil.
          (list-bq-depth 0)
          (prev-bol nil)
          (prev-eol nil)
          (prev-pref-end nil)
          (prev-bq-depth nil)
          (prev-eligible nil))
      (while (and (not (eobp))
                  (or (<= (point) end)
                      (and prev-eligible prev-bol (<= prev-bol end))))
        (let* ((bol (line-beginning-position))
               (eol (line-end-position))
               (bq-end (markdown-table-widget-parse--bq-prefix-end bol eol))
               (pref-end (markdown-table-widget-parse--line-prefix-end bol eol))
               (bq-depth (markdown-table-widget-parse--blockquote-depth bol eol))
               (indent-cols (markdown-table-widget-parse--column-width bq-end pref-end))
               (line-blank (or (= pref-end eol)
                               (and (= (1+ pref-end) eol)
                                    (eq (char-after pref-end) ?\r))))
               (list-end (and (not line-blank)
                              (markdown-table-widget-parse--list-marker-end
                               pref-end eol))))
          ;; Exit list context when blockquote depth changes or non-blank text
          ;; dedents below the active list item's content indentation.
          (when (and list-content-col (not line-blank))
            (when (or (/= bq-depth list-bq-depth)
                      (and (< indent-cols list-content-col)
                           (not list-end)))
              (setq list-content-col nil)))
          (cond
           ;; Inside a fenced code block: watch for closing fence or blockquote exit.
           (in-fence
            (when (or (< bq-depth fence-bq-depth)
                      (markdown-table-widget-parse--closing-fence-p
                       pref-end eol (car in-fence) (cdr in-fence)))
              (setq in-fence nil))
            (setq prev-eligible nil)
            (forward-line 1))

           ;; Blank line.
           (line-blank
            (setq prev-eligible nil)
            (forward-line 1))

           ;; Indented code / >= 4-column indented line outside list content
           ;; cannot start or form a GFM pipe table.
           ((>= indent-cols (if list-content-col (+ list-content-col 4) 4))
            (setq prev-eligible nil)
            (forward-line 1))

           ;; Opening a fenced code block.
           ((let ((finfo (markdown-table-widget-parse--fence-info pref-end eol)))
              (when finfo
                (setq in-fence finfo
                      fence-bq-depth bq-depth
                      prev-eligible nil)
                (forward-line 1)
                t)))

           ;; Potential delimiter row following an eligible header row.
           ((and prev-eligible
                 (= bq-depth prev-bq-depth)
                 (let ((aligns (markdown-table-widget-parse--parse-delimiter-row
                                pref-end eol)))
                   (when aligns
                     (let ((hcells (markdown-table-widget-parse--split-row
                                    prev-pref-end prev-eol)))
                       (when (and hcells (= (length hcells) (length aligns)))
                         ;; Valid GFM table! Consume contiguous body rows.
                         (let ((body-bounds nil)
                               (delim-bol bol)
                               (delim-eol eol))
                           (forward-line 1)
                           (let ((scanning t))
                             (while (and scanning (not (eobp)))
                               (let* ((rbol (line-beginning-position))
                                      (reol (line-end-position))
                                      (rbq (markdown-table-widget-parse--blockquote-depth
                                            rbol reol))
                                      (rpref (markdown-table-widget-parse--line-prefix-end
                                              rbol reol)))
                                 (if (and (= rbq bq-depth)
                                          (not (markdown-table-widget-parse--block-interrupt-p
                                                rpref reol)))
                                     (progn
                                       (push (cons rbol reol) body-bounds)
                                       (forward-line 1))
                                   (setq scanning nil)))))
                           (let ((tbl (markdown-table-widget-parse--build-table
                                       prev-bol prev-eol
                                       delim-bol delim-eol
                                       aligns
                                       (nreverse body-bounds)
                                       prev-pref-end)))
                             (when (and tbl
                                        (>= (markdown-table-widget-parsed-table-end tbl) beg)
                                        (<= (markdown-table-widget-parsed-table-start tbl) end))
                               (push tbl tables)))
                           (setq prev-eligible nil)
                           t)))))))

           ;; Regular line (or list item starting with a table header):
           ;; record as potential header row for the next line.
           (t
            (let ((content-start (or list-end pref-end)))
              (when list-end
                (setq list-content-col
                      (markdown-table-widget-parse--column-width bq-end list-end)
                      list-bq-depth bq-depth))
              (setq prev-bol bol
                    prev-eol eol
                    prev-pref-end content-start
                    prev-bq-depth bq-depth
                    prev-eligible
                    (and (< content-start eol)
                         (not (markdown-table-widget-parse--block-interrupt-p
                               content-start eol))
                         t)))
            (forward-line 1)))))
      (nreverse tables))))

;;; Public parsing entry points

(defun markdown-table-widget-parse-tables (&optional beg end)
  "Parse all Markdown pipe tables overlapping [BEG, END) in current buffer.
BEG and END default to `point-min' and `point-max'.
Returns a list of `markdown-table-widget-parsed-table' structs in buffer order."
  (let ((beg (or beg (point-min)))
        (end (or end (point-max))))
    (if (markdown-table-widget-parse--treesit-available-p)
        (markdown-table-widget-parse--tables-treesit beg end)
      (markdown-table-widget-parse--tables-fallback beg end))))

(defun markdown-table-widget-parse-table-at-point (&optional pos)
  "Return the `markdown-table-widget-parsed-table' containing POS, or nil.
POS defaults to `point'."
  (let ((pos (or pos (point))))
    (if (markdown-table-widget-parse--treesit-available-p)
        (markdown-table-widget-parse--table-at-point-treesit pos)
      (let* ((tables (markdown-table-widget-parse--tables-fallback
                      (save-excursion (goto-char pos) (line-beginning-position))
                      (save-excursion (goto-char pos) (line-end-position)))))
        (cl-find-if (lambda (tbl)
                      (and (<= (markdown-table-widget-parsed-table-start tbl) pos)
                           (<= pos (markdown-table-widget-parsed-table-end tbl))))
                    tables)))))

;;; Cell text extraction, overlay merging, invisibility, and inline fontification

(defconst markdown-table-widget-parse--table-only-faces
  '(markdown-ts-table
    markdown-ts-table-header
    markdown-ts-table-cell
    markdown-ts-table-delimiter-cell
    markdown-ts-in-table
    markdown-table-face)
  "Faces representing generic table styling rather than inline markup.")

(defun markdown-table-widget-parse--strip-table-faces (face-val)
  "Remove generic table wrapper faces from FACE-VAL.
Preserves all inline faces, anonymous face plists, and custom faces."
  (cond
   ((null face-val) nil)
   ((symbolp face-val)
    (unless (memq face-val markdown-table-widget-parse--table-only-faces)
      face-val))
   ((and (listp face-val) (keywordp (car face-val)))
    face-val)
   ((listp face-val)
    (let ((kept (cl-remove-if
                 (lambda (f)
                   (and (symbolp f)
                        (memq f markdown-table-widget-parse--table-only-faces)))
                 face-val)))
      (cond
       ((null kept) nil)
       ((null (cdr kept)) (car kept))
       (t kept))))
   (t face-val)))

(defun markdown-table-widget-parse--overlay-priority-parts (ov)
  "Return (PRIMARY . SECONDARY) numeric priority pair for overlay OV."
  (let ((p (overlay-get ov 'priority)))
    (cond
     ((null p) '(0 . 0))
     ((numberp p) (cons p 0))
     ((consp p)
      (cons (if (numberp (car p)) (car p) 0)
            (if (numberp (cdr p)) (cdr p) 0)))
     (t '(0 . 0)))))

(defun markdown-table-widget-parse--overlay-priority-less-p (a b)
  "Return non-nil if overlay A has lower display precedence than overlay B.
Follows Emacs's `(PRIMARY . SECONDARY)' overlay priority and nesting rules."
  (let* ((pa (markdown-table-widget-parse--overlay-priority-parts a))
         (pb (markdown-table-widget-parse--overlay-priority-parts b))
         (pri-a (car pa))
         (pri-b (car pb)))
    (cond
     ((/= pri-a pri-b) (< pri-a pri-b))
     ;; Equal primary priority: a strictly outer overlay has lower precedence
     ;; than a nested inner overlay.
     ((and (<= (overlay-start a) (overlay-start b))
           (>= (overlay-end a) (overlay-end b))
           (or (< (overlay-start a) (overlay-start b))
               (> (overlay-end a) (overlay-end b))))
      t)
     ((and (<= (overlay-start b) (overlay-start a))
           (>= (overlay-end b) (overlay-end a))
           (or (< (overlay-start b) (overlay-start a))
               (> (overlay-end b) (overlay-end a))))
      nil)
     (t (< (cdr pa) (cdr pb))))))

(defun markdown-table-widget-parse--merge-face-value (existing extra)
  "Merge EXTRA face specification onto EXISTING face specification."
  (cond
   ((null extra) existing)
   ((null existing) extra)
   ((equal existing extra) existing)
   ((listp existing)
    (if (keywordp (car existing))
        (list extra existing)
      (cons extra existing)))
   (t (list extra existing))))

(defun markdown-table-widget-parse--wrap-copied-buttons (str cell-beg row-bol)
  "Install a `before-string'-aware click keymap on copied button spans in STR.
CELL-BEG is the source buffer start position corresponding to index 0
of STR, and ROW-BOL is the line-beginning position of the row."
  (let ((len (length str)))
    (when (text-property-not-all 0 len 'button nil str)
      (let ((pos 0)
            (btn-map (bound-and-true-p button-map)))
        (while (< pos len)
          (let ((next (or (next-single-property-change pos 'button str len) len)))
            (when (get-text-property pos 'button str)
              (let ((p pos))
                (while (< p next)
                  (let* ((knxt (min next
                                    (or (next-property-change p str next)
                                        next)))
                         (km (get-text-property p 'keymap str)))
                    (put-text-property
                     p knxt 'markdown-table-widget-button-offset
                     (- (+ cell-beg p) row-bol) str)
                    (when (or (null km)
                              (eq km btn-map)
                              (and (keymapp km)
                                   (eq (lookup-key km [mouse-2]) #'push-button)))
                      (put-text-property
                       p knxt 'keymap markdown-table-widget-parse--button-keymap str))
                    (unless (get-text-property p 'follow-link str)
                      (put-text-property p knxt 'follow-link t str))
                    (unless (get-text-property p 'mouse-face str)
                      (put-text-property p knxt 'mouse-face 'highlight str))
                    (setq p knxt)))))
            (setq pos next))))))
  str)

(defun markdown-table-widget-parse--copy-cell-props (beg end row-bol row-eol
                                                     allowed-props)
  "Extract substring [BEG, END) keeping ALLOWED-PROPS and cell overlays.
ROW-BOL and ROW-EOL delimit the source line so table-wide and row-wide
overlays (such as `markdown-table-widget' or `markdown-ts-table-mode')
are excluded while cell-scoped overlays (such as `markdown-ts-appear'
or inline math SVG previews) are preserved.  Generic table wrapper faces
such as `markdown-ts-table' are stripped so widget faces and
`variable-pitch-mode' apply cleanly.
Returns a cons (STRING . HAS-CELL-OVERLAY)."
  (if (>= beg end)
      (cons "" nil)
    (let* ((len (- end beg))
           (raw (buffer-substring-no-properties beg end))
           (result (copy-sequence raw))
           (has-cell-ov nil))
      ;; 1. Copy whitelisted text properties from source buffer.
      (let ((pos beg))
        (while (< pos end)
          (let ((next (min end (or (next-property-change pos nil end) end))))
            (when (text-properties-at pos)
              (let ((rel-beg (- pos beg))
                    (rel-end (- next beg)))
                (dolist (prop allowed-props)
                  (let ((val (get-text-property pos prop)))
                    (when (memq prop '(face font-lock-face))
                      (setq val (markdown-table-widget-parse--strip-table-faces val)))
                    (when val
                      (put-text-property rel-beg rel-end prop val result))))))
            (setq pos next))))
      ;; 2. Merge cell-scoped overlays ordered from lowest to highest precedence.
      (let ((raw-ovs (overlays-in beg end)))
        (when raw-ovs
          (let ((ovs (seq-filter
                      (lambda (ov)
                        (and (not (overlay-get ov 'markdown-table-widget))
                             ;; Exclude overlays covering the whole row or wider
                             ;; (table-mode keymap overlays, external table renderers).
                             (not (and (<= (overlay-start ov) row-bol)
                                       (>= (overlay-end ov) row-eol)))))
                      raw-ovs)))
            (when ovs
              (when (cdr ovs)
                (setq ovs (sort ovs #'markdown-table-widget-parse--overlay-priority-less-p)))
              (dolist (ov ovs)
                (let ((ov-beg (max 0 (- (overlay-start ov) beg)))
                      (ov-end (min len (- (overlay-end ov) beg))))
                  (when (< ov-beg ov-end)
                    (dolist (prop allowed-props)
                      (let ((val (overlay-get ov prop)))
                        (when (memq prop '(face font-lock-face))
                          (setq val (markdown-table-widget-parse--strip-table-faces val)))
                        (when val
                          (setq has-cell-ov t)
                          (if (eq prop 'face)
                              ;; Merge face span by span so we don't erase existing faces.
                              (let ((p ov-beg))
                                (while (< p ov-end)
                                  (let* ((nxt (min ov-end
                                                   (or (next-single-property-change
                                                        p 'face result ov-end)
                                                       ov-end)))
                                         (cur (get-text-property p 'face result)))
                                    (put-text-property
                                     p nxt 'face
                                     (markdown-table-widget-parse--merge-face-value cur val)
                                     result)
                                    (setq p nxt))))
                            (put-text-property ov-beg ov-end prop val result))))))))))))
      ;; 3. Wrap any copied native Emacs buttons so clicks inside `before-string' work.
      (markdown-table-widget-parse--wrap-copied-buttons result beg row-bol)
      (cons result has-cell-ov))))

(defun markdown-table-widget-parse--resolve-invisibility (str)
  "Resolve `invisible' text properties in STR using current buffer's spec.
Characters whose `invisible' property is active in `buffer-invisibility-spec'
are omitted (or replaced by \"...\" when an ellipsis is specified).
Inactive `invisible' properties are stripped so pixel measurement is accurate."
  (let ((len (length str)))
    (if (or (= len 0) (not (text-property-not-all 0 len 'invisible nil str)))
        str
      (let ((pos 0)
            (parts nil))
        (while (< pos len)
          (let* ((next (or (next-single-property-change pos 'invisible str len) len))
                 (inv (get-text-property pos 'invisible str))
                 (state (and inv (invisible-p inv))))
            (cond
             ;; Hidden without ellipsis: omit completely.
             ((eq state t)
              nil)
             ;; Hidden with ellipsis: replace run with "...".
             (state
              (let ((ell (copy-sequence "...")))
                (when-let* ((face (get-text-property pos 'face str)))
                  (put-text-property 0 3 'face face ell))
                (push ell parts)))
             ;; Visible: copy slice and strip inactive `invisible' property.
             (t
              (let ((slice (substring str pos next)))
                (when inv
                  (remove-text-properties 0 (length slice) '(invisible nil) slice))
                (push slice parts))))
            (setq pos next)))
        (if parts
            (apply #'concat (nreverse parts))
          "")))))

(defun markdown-table-widget-parse--unescape-pipes (str)
  "Unescape GFM escaped pipes `\\|' in STR to literal `|' while keeping props.
Even counts of preceding backslashes (e.g. `\\\\|') are preserved as-is."
  (if (not (string-search "\\" str))
      str
    (let ((len (length str))
          (pos 0)
          (parts nil))
      (while (< pos len)
        (let ((ch (aref str pos)))
          (if (and (eq ch ?\\)
                   (< (1+ pos) len)
                   (not (get-text-property pos 'display str)))
              (let ((next-ch (aref str (1+ pos))))
                (cond
                 ((eq next-ch ?|)
                  ;; Drop the escaping backslash, keep the `|' with its properties.
                  (push (substring str (1+ pos) (+ pos 2)) parts)
                  (setq pos (+ pos 2)))
                 ((eq next-ch ?\\)
                  ;; Keep escaped backslash pair intact so `\\|' does not unescape `|'.
                  (push (substring str pos (+ pos 2)) parts)
                  (setq pos (+ pos 2)))
                 (t
                  (push (substring str pos (1+ pos)) parts)
                  (setq pos (1+ pos)))))
            (let ((run-start pos))
              (setq pos (1+ pos))
              (while (and (< pos len) (not (eq (aref str pos) ?\\)))
                (setq pos (1+ pos)))
              (push (substring str run-start pos) parts)))))
      (if parts
          (apply #'concat (nreverse parts))
        ""))))

(defun markdown-table-widget-parse--has-inline-styling-p (str)
  "Return non-nil if STR already carries inline markup properties or faces."
  (let ((len (length str)))
    (when (and (> len 0)
               (or (text-properties-at 0 str)
                   (next-property-change 0 str)))
      (let ((pos 0)
            (found nil))
        (while (and (< pos len) (not found))
          (when (or (get-text-property pos 'display str)
                    (get-text-property pos 'keymap str)
                    (get-text-property pos 'follow-link str)
                    (get-text-property pos 'button str)
                    (markdown-table-widget-parse--strip-table-faces
                     (get-text-property pos 'face str))
                    (markdown-table-widget-parse--strip-table-faces
                     (get-text-property pos 'font-lock-face str)))
            (setq found t))
          (setq pos (or (next-property-change pos str len) len)))
        found))))

(defconst markdown-table-widget-parse--br-exact-regexp
  "\\`<[Bb][Rr][ \t]*/?>\\'"
  "Regexp matching a standalone GFM HTML line-break tag.")

(defconst markdown-table-widget-parse--br-at-point-regexp
  "<[Bb][Rr][ \t]*/?>"
  "Regexp matching a GFM HTML line-break tag at a string position.")

(defconst markdown-table-widget-parse--code-faces
  '(markdown-code-face
    markdown-inline-code-face
    markdown-ts-code-span
    markdown-pre-face)
  "Faces identifying inline code where `<br>' tags must remain literal.")

(defun markdown-table-widget-parse--code-face-p (face-val)
  "Return non-nil if FACE-VAL includes any inline-code face."
  (cond
   ((null face-val) nil)
   ((symbolp face-val)
    (memq face-val markdown-table-widget-parse--code-faces))
   ((and (listp face-val) (not (keywordp (car face-val))))
    (cl-some (lambda (f)
               (and (symbolp f)
                    (memq f markdown-table-widget-parse--code-faces)))
             face-val))
   (t nil)))

(defun markdown-table-widget-parse--code-face-at-p (pos str)
  "Return non-nil if POS in STR carries an inline-code face."
  (or (markdown-table-widget-parse--code-face-p
       (get-text-property pos 'face str))
      (markdown-table-widget-parse--code-face-p
       (get-text-property pos 'font-lock-face str))))

(defun markdown-table-widget-parse--ascii-letter-p (ch)
  "Return non-nil if CH is an ASCII letter."
  (or (<= ?a ch ?z) (<= ?A ch ?Z)))

(defun markdown-table-widget-parse--ascii-tag-char-p (ch)
  "Return non-nil if CH is valid inside an HTML tag name."
  (or (<= ?a ch ?z) (<= ?A ch ?Z) (<= ?0 ch ?9) (eq ch ?-)))

(defun markdown-table-widget-parse--html-tag-end (str pos)
  "If POS in STR starts a complete inline HTML construct, return its end index.
Handles HTML comments (`<!-- ... -->'), CDATA (`<![CDATA[ ... ]]>'),
processing instructions (`<? ... ?>'), declarations (`<!NAME ...>'),
closing tags (`</tag>'), and opening tags (`<tag ...>') with quoted
attributes, while returning nil on non-HTML `<' expressions such as
`a < b <br> c'."
  (let ((len (length str)))
    (when (< (1+ pos) len)
      (let ((c1 (aref str (1+ pos))))
        (cond
         ;; Comment: `<!-- ... -->'
         ((and (<= (+ pos 4) len)
               (eq c1 ?!)
               (eq (aref str (+ pos 2)) ?-)
               (eq (aref str (+ pos 3)) ?-))
          (when-let* ((end (string-search "-->" str (+ pos 4))))
            (+ end 3)))
         ;; CDATA: `<![CDATA[ ... ]]>'
         ((and (<= (+ pos 9) len)
               (string-prefix-p "<![CDATA[" (substring-no-properties str pos (+ pos 9))))
          (when-let* ((end (string-search "]]>" str (+ pos 9))))
            (+ end 3)))
         ;; Processing instruction: `<? ... ?>'
         ((eq c1 ??)
          (when-let* ((end (string-search "?>" str (+ pos 2))))
            (+ end 2)))
         ;; Declaration: `<!NAME ...>'
         ((and (eq c1 ?!)
               (< (+ pos 2) len)
               (markdown-table-widget-parse--ascii-letter-p (aref str (+ pos 2))))
          (when-let* ((end (string-search ">" str (+ pos 3))))
            (1+ end)))
         ;; Closing tag: `</tagname[ \t]*>'
         ((and (eq c1 ?/)
               (< (+ pos 2) len)
               (markdown-table-widget-parse--ascii-letter-p (aref str (+ pos 2))))
          (let ((p (+ pos 3)))
            (while (and (< p len)
                        (markdown-table-widget-parse--ascii-tag-char-p (aref str p)))
              (setq p (1+ p)))
            (while (and (< p len) (memq (aref str p) '(?\s ?\t)))
              (setq p (1+ p)))
            (when (and (< p len) (eq (aref str p) ?>))
              (1+ p))))
         ;; Opening / self-closing tag: `<tagname ...>' respecting quoted attrs.
         ((markdown-table-widget-parse--ascii-letter-p c1)
          (let ((p (+ pos 2)))
            (while (and (< p len)
                        (markdown-table-widget-parse--ascii-tag-char-p (aref str p)))
              (setq p (1+ p)))
            (when (and (< p len) (memq (aref str p) '(?\s ?\t ?/ ?>)))
              (let ((quote-ch nil)
                    (done nil)
                    (result nil))
                (while (and (< p len) (not done))
                  (let ((c (aref str p)))
                    (cond
                     (quote-ch
                      (when (eq c quote-ch)
                        (setq quote-ch nil))
                      (setq p (1+ p)))
                     ((memq c '(?\" ?'))
                      (setq quote-ch c
                            p (1+ p)))
                     ((eq c ?>)
                      (setq result (1+ p)
                            done t))
                     ((eq c ?<)
                      ;; Unquoted `<' inside tag means this is not valid HTML.
                      (setq done t))
                     ((get-text-property p 'display str)
                      (setq done t))
                     (t
                      (setq p (1+ p))))))
                result)))))))))

(defun markdown-table-widget-parse--replace-br (str)
  "Replace GFM `<br>' / `<br/>' / `<br />' tags in STR with newlines.
Tags inside backtick code spans, code-styled spans, `display' runs,
active-invisible spans, HTML comments/tag attributes, or preceded by
a backslash escape are kept literal."
  (if (or (null str) (not (string-search "<" str)))
      (or str "")
    (let ((len (length str))
          (pos 0)
          (parts nil)
          (changed nil))
      (while (< pos len)
        (let ((ch (aref str pos)))
          (cond
           ;; Preserve contiguous `display' runs atomically.
           ((get-text-property pos 'display str)
            (let ((disp (get-text-property pos 'display str))
                  (end (1+ pos)))
              (while (and (< end len)
                          (eq (get-text-property end 'display str) disp))
                (setq end (1+ end)))
              (push (substring str pos end) parts)
              (setq pos end)))
           ;; Skip backslash-escaped characters (e.g. `\<br>').
           ((and (eq ch ?\\) (< (1+ pos) len))
            (push (substring str pos (+ pos 2)) parts)
            (setq pos (+ pos 2)))
           ;; CommonMark backtick code span: match exact backtick run length.
           ((eq ch ?`)
            (let ((tick-end (1+ pos)))
              (while (and (< tick-end len)
                          (eq (aref str tick-end) ?`)
                          (not (get-text-property tick-end 'display str)))
                (setq tick-end (1+ tick-end)))
              (let* ((tick-len (- tick-end pos))
                     (scan tick-end)
                     (close-end nil))
                (while (and (< scan len) (not close-end))
                  (if (and (eq (aref str scan) ?`)
                           (not (get-text-property scan 'display str)))
                      (let ((run-end (1+ scan)))
                        (while (and (< run-end len)
                                    (eq (aref str run-end) ?`)
                                    (not (get-text-property run-end 'display str)))
                          (setq run-end (1+ run-end)))
                        (if (= (- run-end scan) tick-len)
                            (setq close-end run-end)
                          (setq scan run-end)))
                    (setq scan (1+ scan))))
                (let ((end (or close-end tick-end)))
                  (push (substring str pos end) parts)
                  (setq pos end)))))
           ;; Potential `<br>' tag or other HTML construct outside code spans.
           ((eq ch ?<)
            (if (and (not (markdown-table-widget-parse--code-face-at-p pos str))
                     (let ((case-fold-search t))
                       (and (string-match markdown-table-widget-parse--br-at-point-regexp
                                          str pos)
                            (= (match-beginning 0) pos)))
                     (let ((mend (match-end 0))
                           (ok t)
                           (k pos))
                       (while (and (< k mend) ok)
                         (let ((inv (get-text-property k 'invisible str)))
                           (when (or (get-text-property k 'display str)
                                     (markdown-table-widget-parse--code-face-at-p k str)
                                     (and inv (invisible-p inv)))
                             (setq ok nil)))
                         (setq k (1+ k)))
                       ok))
                (progn
                  (push "\n" parts)
                  (setq changed t
                        pos (match-end 0)))
              (let ((html-end (markdown-table-widget-parse--html-tag-end str pos)))
                (if html-end
                    (progn
                      (push (substring str pos html-end) parts)
                      (setq pos html-end))
                  (push (substring str pos (1+ pos)) parts)
                  (setq pos (1+ pos))))))
           ;; Plain text run until next `<', backtick, or backslash.
           (t
            (let ((run-start pos))
              (setq pos (1+ pos))
              (while (and (< pos len)
                          (not (memq (aref str pos) '(?< ?` ?\\)))
                          (not (get-text-property pos 'display str)))
                (setq pos (1+ pos)))
              (push (substring str run-start pos) parts))))))
      (if changed
          (apply #'concat (nreverse parts))
        str))))

(defun markdown-table-widget-parse--resolve-face (preferred fallback)
  "Return PREFERRED if it is a defined face, otherwise FALLBACK."
  (if (facep preferred) preferred fallback))

(defun markdown-table-widget-parse--hide-markup-p ()
  "Return non-nil if Markdown inline markup hiding is active in current buffer."
  (or (and (bound-and-true-p markdown-ts-hide-markup)
           (invisible-p 'markdown-ts--markup))
      (and (bound-and-true-p markdown-hide-markup)
           (invisible-p 'markdown-markup))))

(defconst markdown-table-widget-parse--inline-buffer-name
  " *markdown-table-widget-inline*"
  "Reusable hidden buffer hosting a persistent `markdown-inline' ts parser.")

(defvar markdown-table-widget-parse--inline-ts-cache nil
  "Cached `(EXTRA-LOAD-PATH . AVAILABLE-P)' for `markdown-inline' parser.")

(defun markdown-table-widget-parse-reset-caches ()
  "Reset cached tree-sitter grammar availability checks."
  (setq markdown-table-widget-parse--inline-ts-cache nil))

(defun markdown-table-widget-parse--inline-ts-available-p ()
  "Return non-nil if the `markdown-inline' tree-sitter parser is usable."
  (let ((extra (bound-and-true-p treesit-extra-load-path)))
    (if (and markdown-table-widget-parse--inline-ts-cache
             (equal (car markdown-table-widget-parse--inline-ts-cache) extra))
        (cdr markdown-table-widget-parse--inline-ts-cache)
      (let ((ok (and (require 'treesit nil t)
                     (fboundp 'treesit-available-p)
                     (treesit-available-p)
                     (fboundp 'treesit-parser-create)
                     (fboundp 'treesit-parser-root-node)
                     (fboundp 'treesit-node-children)
                     (fboundp 'treesit-language-available-p)
                     (treesit-language-available-p 'markdown-inline)
                     t)))
        (setq markdown-table-widget-parse--inline-ts-cache
              (cons (copy-sequence extra) ok))
        ok))))

(cl-defstruct (markdown-table-widget-parse--inline-ctx
               (:constructor markdown-table-widget-parse--inline-ctx-create)
               (:copier nil))
  "Reusable per-table context for `markdown-inline' fontification."
  source-buf
  inline-buf
  parser
  hide-markup
  render-br
  f-bold
  f-ital
  f-code
  f-strike
  f-link
  f-url
  f-delim
  f-html
  f-entity
  f-numref
  cache)

(defun markdown-table-widget-parse--make-inline-ctx (&optional render-br
                                                               with-cache)
  "Build a reusable `markdown-inline' context for the current buffer.
RENDER-BR controls whether `<br>' HTML tags become newlines.
When WITH-CACHE is non-nil, attach a per-table string deduplication table.
Return nil if the `markdown-inline' parser is unavailable."
  (when (markdown-table-widget-parse--inline-ts-available-p)
    (let* ((source-buf (current-buffer))
           (inline-buf (get-buffer-create
                        markdown-table-widget-parse--inline-buffer-name))
           (parser
            (with-current-buffer inline-buf
              (setq-local buffer-undo-list t)
              (or (car (treesit-parser-list inline-buf 'markdown-inline))
                  (condition-case nil
                      (treesit-parser-create 'markdown-inline inline-buf)
                    (error nil))))))
      (when parser
        (markdown-table-widget-parse--inline-ctx-create
         :source-buf source-buf
         :inline-buf inline-buf
         :parser parser
         :hide-markup (markdown-table-widget-parse--hide-markup-p)
         :render-br (and render-br t)
         :f-bold (markdown-table-widget-parse--resolve-face
                  'markdown-ts-bold 'bold)
         :f-ital (markdown-table-widget-parse--resolve-face
                  'markdown-ts-emphasis 'italic)
         :f-code (markdown-table-widget-parse--resolve-face
                  'markdown-ts-code-span 'fixed-pitch)
         :f-strike (markdown-table-widget-parse--resolve-face
                    'markdown-ts-strikethrough '(:strike-through t))
         :f-link (markdown-table-widget-parse--resolve-face
                  'markdown-ts-link 'link)
         :f-url (markdown-table-widget-parse--resolve-face
                 'markdown-ts-link-destination 'shadow)
         :f-delim (markdown-table-widget-parse--resolve-face
                   'markdown-ts-delimiter 'shadow)
         :f-html (markdown-table-widget-parse--resolve-face
                  'markdown-ts-html-tag 'font-lock-type-face)
         :f-entity (markdown-table-widget-parse--resolve-face
                    'markdown-ts-entity-reference 'font-lock-variable-name-face)
         :f-numref (markdown-table-widget-parse--resolve-face
                    'markdown-ts-numeric-character-reference
                    'font-lock-variable-name-face)
         :cache (when with-cache (make-hash-table :test 'equal :size 64)))))))

(defun markdown-table-widget-parse--resolve-link-reference (label)
  "Resolve Markdown reference link LABEL in the current buffer, or nil."
  (when (and (stringp label)
             (not (string-empty-p label))
             (derived-mode-p 'markdown-ts-mode)
             (fboundp 'markdown-ts--resolve-link-ref))
    (markdown-ts--resolve-link-ref label)))

(defun markdown-table-widget-parse--fontify-inline-ts (str &optional render-br
                                                           inline-ctx)
  "Fontify Markdown inline constructs in STR using `markdown-inline' parser.
Applies native `markdown-ts-*' faces when available (falling back to
standard faces), makes links clickable, omits markup delimiters when
buffer markup-hiding is active, and replaces `<br>' tags outside code
spans with newlines when RENDER-BR is non-nil.
Optional INLINE-CTX provides a pre-built reusable parser context."
  (if (or (string-empty-p str)
          ;; Fast skip: if STR contains no Markdown inline trigger character,
          ;; skip tree-sitter invocation completely.
          (not (string-match-p "[*_`~[<\\&!]" str)))
      str
    (let ((ctx (or inline-ctx
                   (markdown-table-widget-parse--make-inline-ctx render-br))))
      (if (null ctx)
          (if render-br
              (markdown-table-widget-parse--replace-br str)
            str)
        (let* ((cache (markdown-table-widget-parse--inline-ctx-cache ctx))
               (plain-p (and cache
                             (null (text-properties-at 0 str))
                             (null (next-property-change 0 str))))
               (cached (and plain-p (gethash str cache))))
          (if cached
              (copy-sequence cached)
            (let* ((source-buf (markdown-table-widget-parse--inline-ctx-source-buf ctx))
                   (inline-buf (markdown-table-widget-parse--inline-ctx-inline-buf ctx))
                   (parser (markdown-table-widget-parse--inline-ctx-parser ctx))
                   (hide-markup (markdown-table-widget-parse--inline-ctx-hide-markup ctx))
                   (do-br (or render-br
                              (markdown-table-widget-parse--inline-ctx-render-br ctx)))
                   (f-bold (markdown-table-widget-parse--inline-ctx-f-bold ctx))
                   (f-ital (markdown-table-widget-parse--inline-ctx-f-ital ctx))
                   (f-code (markdown-table-widget-parse--inline-ctx-f-code ctx))
                   (f-strike (markdown-table-widget-parse--inline-ctx-f-strike ctx))
                   (f-link (markdown-table-widget-parse--inline-ctx-f-link ctx))
                   (f-url (markdown-table-widget-parse--inline-ctx-f-url ctx))
                   (f-delim (markdown-table-widget-parse--inline-ctx-f-delim ctx))
                   (f-html (markdown-table-widget-parse--inline-ctx-f-html ctx))
                   (f-entity (markdown-table-widget-parse--inline-ctx-f-entity ctx))
                   (f-numref (markdown-table-widget-parse--inline-ctx-f-numref ctx))
                   (res (copy-sequence str))
                   (len (length res))
                   (root (with-current-buffer inline-buf
                           (let ((inhibit-modification-hooks t))
                             (erase-buffer)
                             (insert res))
                           (treesit-parser-root-node parser)))
                   (replacements nil))
              (if (null root)
                  (if do-br
                      (markdown-table-widget-parse--replace-br res)
                    res)
                (cl-labels
                    ((node-bounds (n)
                       (cons (max 0 (1- (treesit-node-start n)))
                             (min len (1- (treesit-node-end n)))))
                     (mark-hidden (b e)
                       (when (and hide-markup (< b e))
                         (push (list b e "") replacements)))
                     (clear-stale-link-props (b e)
                       ;; Clear any bare-URI button properties placed by `markdown-ts-mode'
                       ;; inside raw unparsed `pipe_table_cell' spans before applying the
                       ;; properly parsed link/code properties.
                       (remove-text-properties
                        b e '(face nil font-lock-face nil button nil category nil
                                   action nil mouse-action nil button-data nil
                                   help-echo nil mouse-face nil keymap nil
                                   follow-link nil markdown-table-widget-button-offset nil)
                        res))
                     (apply-link-props (b e url)
                       (add-face-text-property b e f-link nil res)
                       (when (and (stringp url) (not (string-empty-p url)))
                         (add-text-properties
                          b e
                          (list 'mouse-face 'highlight
                                'help-echo url
                                'follow-link t
                                'markdown-table-widget-url url
                                'keymap markdown-table-widget-parse--link-keymap)
                          res)))
                     (walk (node &optional in-strike)
                       (let* ((type (treesit-node-type node))
                              (bounds (node-bounds node))
                              (beg (car bounds))
                              (end (cdr bounds)))
                         (pcase type
                           ("strong_emphasis"
                            (add-face-text-property beg end f-bold nil res)
                            (dolist (ch (treesit-node-children node))
                              (walk ch in-strike)))
                           ("emphasis"
                            (add-face-text-property beg end f-ital nil res)
                            (dolist (ch (treesit-node-children node))
                              (walk ch in-strike)))
                           ("strikethrough"
                            (unless in-strike
                              (add-face-text-property beg end f-strike nil res))
                            (dolist (ch (treesit-node-children node))
                              (walk ch t)))
                           ("code_span"
                            (clear-stale-link-props beg end)
                            (add-face-text-property beg end f-code nil res)
                            (dolist (ch (treesit-node-children node))
                              (when (equal (treesit-node-type ch) "code_span_delimiter")
                                (let ((db (node-bounds ch)))
                                  (add-face-text-property (car db) (cdr db) f-delim nil res)
                                  (mark-hidden (car db) (cdr db))))))
                           ((or "emphasis_delimiter" "code_span_delimiter")
                            (add-face-text-property beg end f-delim nil res)
                            (mark-hidden beg end))
                           ("backslash_escape"
                            (when (> (- end beg) 1)
                              (add-face-text-property beg (1+ beg) f-delim nil res)
                              (mark-hidden beg (1+ beg))))
                           ((or "inline_link" "image")
                            (let ((text-node nil)
                                  (dest-node nil))
                              (dolist (ch (treesit-node-children node))
                                (pcase (treesit-node-type ch)
                                  ((or "link_text" "image_description")
                                   (setq text-node ch))
                                  ("link_destination" (setq dest-node ch))))
                              (let* ((url (when dest-node
                                            (let ((db (node-bounds dest-node)))
                                              (string-trim
                                               (substring-no-properties res (car db) (cdr db))
                                               "<" ">"))))
                                     (tb (when text-node (node-bounds text-node))))
                                (when tb
                                  (clear-stale-link-props beg end)
                                  (apply-link-props (car tb) (cdr tb) url)
                                  ;; Opening `[' or `![' before text/description.
                                  (when (< beg (car tb))
                                    (add-face-text-property beg (car tb) f-delim nil res)
                                    (mark-hidden beg (car tb)))
                                  ;; Closing `](url ...)' after text/description.
                                  (when (< (cdr tb) end)
                                    (add-face-text-property (cdr tb) end f-delim nil res)
                                    (when dest-node
                                      (let ((db (node-bounds dest-node)))
                                        (add-face-text-property (car db) (cdr db) f-url nil res)))
                                    (mark-hidden (cdr tb) end))
                                  ;; Recurse into text/description for nested bold/code.
                                  (dolist (ch (treesit-node-children text-node))
                                    (walk ch in-strike))))))
                           ((or "full_reference_link" "collapsed_reference_link" "shortcut_link")
                            (let ((text-node nil)
                                  (label-node nil))
                              (dolist (ch (treesit-node-children node))
                                (pcase (treesit-node-type ch)
                                  ("link_text" (setq text-node ch))
                                  ("link_label" (setq label-node ch))))
                              (when text-node
                                (let* ((tb (node-bounds text-node))
                                       (raw-label
                                        (if label-node
                                            (let ((lb (node-bounds label-node)))
                                              (string-trim
                                               (substring-no-properties res (car lb) (cdr lb))
                                               "\\[" "\\]"))
                                          (substring-no-properties res (car tb) (cdr tb))))
                                       (url (with-current-buffer source-buf
                                              (markdown-table-widget-parse--resolve-link-reference
                                               raw-label))))
                                  ;; Avoid turning plain bracketed tokens like `[OK]'
                                  ;; into links unless a matching definition exists.
                                  (when (or (not (equal type "shortcut_link")) url)
                                    (clear-stale-link-props beg end)
                                    (apply-link-props (car tb) (cdr tb) url)
                                    (when (< beg (car tb))
                                      (add-face-text-property beg (car tb) f-delim nil res)
                                      (mark-hidden beg (car tb)))
                                    (when (< (cdr tb) end)
                                      (add-face-text-property (cdr tb) end f-delim nil res)
                                      (mark-hidden (cdr tb) end))
                                    (dolist (ch (treesit-node-children text-node))
                                      (walk ch in-strike)))))))
                           ((or "uri_autolink" "email_autolink")
                            (clear-stale-link-props beg end)
                            (let* ((raw-url (substring-no-properties res beg end))
                                   (inner (string-trim raw-url "<" ">"))
                                   (url (if (and (equal type "email_autolink")
                                                 (not (string-prefix-p "mailto:" inner t)))
                                            (concat "mailto:" inner)
                                          inner))
                                   (inner-beg (if (and (< beg end) (eq (aref res beg) ?<))
                                                  (1+ beg)
                                                beg))
                                   (inner-end (if (and (> end inner-beg)
                                                       (eq (aref res (1- end)) ?>))
                                                  (1- end)
                                                end)))
                              (when (< beg inner-beg)
                                (add-face-text-property beg inner-beg f-delim nil res)
                                (mark-hidden beg inner-beg))
                              (when (< inner-end end)
                                (add-face-text-property inner-end end f-delim nil res)
                                (mark-hidden inner-end end))
                              (apply-link-props inner-beg inner-end url)))
                           ("html_tag"
                            (if (and do-br
                                     (string-match-p
                                      markdown-table-widget-parse--br-exact-regexp
                                      (substring-no-properties res beg end)))
                                (push (list beg end "\n") replacements)
                              (add-face-text-property beg end f-html nil res)))
                           ("entity_reference"
                            (add-face-text-property beg end f-entity nil res))
                           ("numeric_character_reference"
                            (add-face-text-property beg end f-numref nil res))
                           (_
                            (dolist (ch (treesit-node-children node))
                              (walk ch in-strike)))))))
                  (walk root))
                ;; Apply hidden-delimiter omissions and `<br>' newline replacements.
                (let ((out
                       (if (null replacements)
                           res
                         (let* ((sorted (sort replacements
                                              (lambda (a b) (< (car a) (car b)))))
                                (parts nil)
                                (cursor 0))
                           (dolist (rep sorted)
                             (let ((rb (nth 0 rep))
                                   (re (nth 1 rep))
                                   (rstr (nth 2 rep)))
                               (when (<= cursor rb)
                                 (when (< cursor rb)
                                   (push (substring res cursor rb) parts))
                                 (unless (string-empty-p rstr)
                                   (push rstr parts))
                                 (setq cursor re))
                               (when (< cursor re)
                                 (setq cursor re))))
                           (when (< cursor len)
                             (push (substring res cursor len) parts))
                           (apply #'concat (nreverse parts))))))
                  (when (and plain-p (< (hash-table-count cache) 2048))
                    (puthash str (copy-sequence out) cache))
                  out)))))))))

(defun markdown-table-widget-parse--normalize-tabs (str)
  "Replace raw tab characters (without `display') in STR with spaces.
Tab characters have column-position-dependent width and would otherwise
cause measurement mismatches between column 0 and rendered table columns."
  (if (not (string-search "\t" str))
      str
    (let ((res (copy-sequence str))
          (len (length str))
          (i 0))
      (while (< i len)
        (when (and (eq (aref res i) ?\t)
                   (not (get-text-property i 'display res)))
          (aset res i ?\s))
        (setq i (1+ i)))
      res)))

(defun markdown-table-widget-parse--table-has-inline-ranges-p (start end)
  "Update ts ranges on [START, END); return non-nil if inline parser overlaps."
  (when (and (derived-mode-p 'markdown-ts-mode)
             (fboundp 'treesit-update-ranges))
    (treesit-update-ranges start end)
    (if (and (fboundp 'treesit-parser-list)
             (fboundp 'treesit-parser-included-ranges))
        (let* ((arity (cdr (func-arity #'treesit-parser-list)))
               (parsers (if (or (eq arity 'many)
                                (and (integerp arity) (>= arity 3)))
                            (treesit-parser-list nil 'markdown-inline t)
                          ;; Emacs 29 lacks the INCLUDE-LOCAL arg; conservatively
                          ;; fall back to per-cell `treesit-language-at'.
                          'unknown)))
          (if (eq parsers 'unknown)
              t
            (cl-some
             (lambda (parser)
               (let ((ranges (treesit-parser-included-ranges parser)))
                 (or (null ranges)
                     (cl-some (lambda (rng)
                                (and (< (car rng) end) (> (cdr rng) start)))
                              ranges))))
             parsers)))
      t)))

(defun markdown-table-widget-parse--cell-needs-inline-ts-p (beg end copied
                                                          has-cell-ov
                                                          had-active-inv
                                                          &optional
                                                          ranges-state)
  "Return non-nil if cell [BEG, END) should be fontified by `markdown-inline'.
COPIED is the extracted cell string, HAS-CELL-OV indicates whether any
cell-scoped overlay (e.g. `markdown-ts-appear' or math preview) styled
the cell, and HAD-ACTIVE-INV indicates active invisibility in the cell.
Optional RANGES-STATE optimizes table-level extraction in `markdown-ts-mode':
- nil: update ts ranges for [BEG, END) and check `treesit-language-at'.
- `no-inline': ranges already updated and no `markdown-inline' covers table.
- `check-lang': ranges already updated; check `treesit-language-at' at BEG."
  (and (not has-cell-ov)
       (not had-active-inv)
       (not (text-property-not-all 0 (length copied) 'display nil copied))
       (if (and (derived-mode-p 'markdown-ts-mode)
                (fboundp 'treesit-language-at))
           ;; In `markdown-ts-mode', default range rules leave `pipe_table_cell'
           ;; under `markdown' (not `markdown-inline'), where only a bare-URI
           ;; regexp runs.  Fontify with `markdown-inline' whenever the buffer's
           ;; own `markdown-inline' parser does not already cover this cell.
           (pcase ranges-state
             ('no-inline t)
             ('check-lang
              (not (eq (treesit-language-at beg) 'markdown-inline)))
             (_
              (when (fboundp 'treesit-update-ranges)
                (treesit-update-ranges beg end))
              (not (eq (treesit-language-at beg) 'markdown-inline))))
         (not (markdown-table-widget-parse--has-inline-styling-p copied)))))

(defun markdown-table-widget-parse--extract-cell-internal (cell-bounds
                                                           row-bol row-eol
                                                           allowed-props
                                                           unescape-pipes
                                                           fontify-inline
                                                           render-br
                                                           inline-ctx
                                                           ranges-state)
  "Extract a cell using optional shared INLINE-CTX and RANGES-STATE.
Arguments CELL-BOUNDS, ROW-BOL, ROW-EOL, ALLOWED-PROPS, UNESCAPE-PIPES,
FONTIFY-INLINE, and RENDER-BR match `markdown-table-widget-parse-extract-cell'."
  (let ((beg (car cell-bounds))
        (end (cdr cell-bounds)))
    (if (or (<= beg 0) (>= beg end))
        ""
      (let* ((copy-res (markdown-table-widget-parse--copy-cell-props
                        beg end row-bol row-eol allowed-props))
             (copied (car copy-res))
             (has-cell-ov (cdr copy-res))
             (had-active-inv
              (and (text-property-not-all 0 (length copied) 'invisible nil copied)
                   (let ((p 0) (l (length copied)) (found nil))
                     (while (and (< p l) (not found))
                       (let ((inv (get-text-property p 'invisible copied)))
                         (when (and inv (invisible-p inv))
                           (setq found t)))
                       (setq p (or (next-single-property-change p 'invisible copied l) l)))
                     found))))
        (if had-active-inv
            ;; When active invisibility is present (e.g. `markdown-hide-markup'
            ;; or `markdown-ts-appear'), run `<br>' replacement BEFORE stripping
            ;; invisible backticks or escape backslashes so `` `<br>` `` and
            ;; `\<br>' stay literal, while skipping active-invisible `<br>' tags.
            (let* ((with-br (if render-br
                                (markdown-table-widget-parse--replace-br copied)
                              copied))
                   (visible (markdown-table-widget-parse--normalize-tabs
                             (markdown-table-widget-parse--resolve-invisibility with-br))))
              (if unescape-pipes
                  (markdown-table-widget-parse--unescape-pipes visible)
                visible))
          (let* ((visible (markdown-table-widget-parse--normalize-tabs
                           (markdown-table-widget-parse--resolve-invisibility copied)))
                 (unescaped (if unescape-pipes
                                (markdown-table-widget-parse--unescape-pipes visible)
                              visible)))
            (if (and fontify-inline
                     (string-match-p "[*_`~[<\\&!]" unescaped)
                     (markdown-table-widget-parse--cell-needs-inline-ts-p
                      beg end copied has-cell-ov nil ranges-state))
                (markdown-table-widget-parse--fontify-inline-ts
                 unescaped render-br inline-ctx)
              (if render-br
                  (markdown-table-widget-parse--replace-br unescaped)
                unescaped))))))))

(defun markdown-table-widget-parse-extract-cell (cell-bounds row-bol row-eol
                                                 allowed-props
                                                 &optional unescape-pipes
                                                 fontify-inline
                                                 render-br)
  "Extract display-ready cell string for CELL-BOUNDS on line [ROW-BOL, ROW-EOL).
Copies properties listed in ALLOWED-PROPS (and cell-scoped overlays),
resolves active buffer invisibility, optionally unescapes GFM `\\|' pipes
when UNESCAPE-PIPES is non-nil, optionally applies tree-sitter inline
fontification when FONTIFY-INLINE is non-nil, and optionally breaks GFM
`<br>' tags into newlines when RENDER-BR is non-nil."
  (markdown-table-widget-parse--extract-cell-internal
   cell-bounds row-bol row-eol allowed-props
   unescape-pipes fontify-inline render-br nil nil))

(defun markdown-table-widget-parse-extract-table (parsed allowed-props
                                                  &optional unescape-pipes
                                                  fontify-inline
                                                  render-br)
  "Extract all header and data cells for PARSED table in one batched pass.
Updates tree-sitter ranges once for the whole table and reuses a single
`markdown-inline' parser context across every cell.
ALLOWED-PROPS, UNESCAPE-PIPES, FONTIFY-INLINE, and RENDER-BR control cell
extraction.  Returns a cons (HEADER-CELLS . DATA-ROWS)."
  (let* ((start (markdown-table-widget-parsed-table-start parsed))
         (end (markdown-table-widget-parsed-table-end parsed))
         (ranges-state
          (when (and fontify-inline (derived-mode-p 'markdown-ts-mode))
            (if (markdown-table-widget-parse--table-has-inline-ranges-p start end)
                'check-lang
              'no-inline)))
         (inline-ctx (when fontify-inline
                       (markdown-table-widget-parse--make-inline-ctx
                        render-br t)))
         (extract-row
          (lambda (prow)
            (let* ((cells (markdown-table-widget-parsed-row-cells prow))
                   (bol (markdown-table-widget-parsed-row-bol prow))
                   (eol (markdown-table-widget-parsed-row-eol prow))
                   (n (length cells))
                   (out (make-vector n "")))
              (dotimes (i n)
                (aset out i
                      (markdown-table-widget-parse--extract-cell-internal
                       (aref cells i) bol eol allowed-props
                       unescape-pipes fontify-inline render-br
                       inline-ctx ranges-state)))
              out))))
    (cons (funcall extract-row (markdown-table-widget-parsed-table-header parsed))
          (mapcar extract-row (markdown-table-widget-parsed-table-rows parsed)))))

(defun markdown-table-widget-parse--expand-tabs-prefix (str)
  "Expand raw tab characters (without `display') in prefix STR to spaces.
Tab stops are computed from column 0 using `tab-width', preserving faces."
  (if (not (string-search "\t" str))
      str
    (let ((tw (max 1 tab-width))
          (len (length str))
          (col 0)
          (i 0)
          (parts nil))
      (while (< i len)
        (let ((ch (aref str i)))
          (if (and (eq ch ?\t)
                   (not (get-text-property i 'display str)))
              (let* ((next-col (* (1+ (/ col tw)) tw))
                     (spaces (make-string (- next-col col) ?\s))
                     (face (get-text-property i 'face str)))
                (when face
                  (put-text-property 0 (length spaces) 'face face spaces))
                (push spaces parts)
                (setq col next-col))
            (push (substring str i (1+ i)) parts)
            (setq col (+ col (max 1 (char-width ch))))))
        (setq i (1+ i)))
      (apply #'concat (nreverse parts)))))

(defun markdown-table-widget-parse--clean-prefix (beg end)
  "Extract display-ready prefix from buffer range [BEG, END)."
  (if (and (> beg 0) (< beg end))
      (markdown-table-widget-parse--expand-tabs-prefix
       (markdown-table-widget-parse--resolve-invisibility
        (buffer-substring beg end)))
    ""))

(defun markdown-table-widget-parse-extract-prefix (row)
  "Extract the display-ready line prefix string for parsed ROW."
  (markdown-table-widget-parse--clean-prefix
   (markdown-table-widget-parsed-row-prefix-beg row)
   (markdown-table-widget-parsed-row-prefix-end row)))

(provide 'markdown-table-widget-parse)
;;; markdown-table-widget-parse.el ends here
