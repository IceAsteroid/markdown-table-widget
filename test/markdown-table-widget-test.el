;;; markdown-table-widget-test.el --- ERT tests for markdown-table-widget -*- lexical-binding: t; -*-

;;; Commentary:

;; Comprehensive unit and integration tests for `markdown-table-widget'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'button)
(require 'markdown-table-widget)

(declare-function markdown-ts-mode "markdown-ts-mode")
(declare-function markdown-ts-toggle-hide-markup "markdown-ts-mode")
(declare-function markdown-ts--make-link-button "markdown-ts-mode")
(declare-function treesit-available-p "treesit")
(declare-function treesit-language-available-p "treesit")

(defconst mtw-test--has-markdown-ts
  (and (require 'markdown-ts-mode nil t)
       (fboundp 'treesit-language-available-p)
       (treesit-language-available-p 'markdown))
  "Non-nil when `markdown-ts-mode' and the `markdown' grammar are available.")

(defmacro mtw-test--with-buffer (content mode &rest body)
  "Create a temp buffer with CONTENT in MODE and run BODY.
Enables terminal rendering so tests run deterministically in batch Emacs."
  (declare (indent 2))
  `(with-temp-buffer
     (let ((markdown-table-widget-enable-in-terminal t)
           (markdown-table-widget-relayout-delay 0))
       (insert ,content)
       (goto-char (point-min))
       (funcall ,mode)
       ,@body)))

(defun mtw-test--table-cell-texts (parsed)
  "Return list of rows (header followed by data) as lists of raw cell strings."
  (let ((extract-row
         (lambda (row)
           (mapcar (lambda (b)
                     (if (and (> (car b) 0) (< (car b) (cdr b)))
                         (buffer-substring-no-properties (car b) (cdr b))
                       ""))
                   (append (markdown-table-widget-parsed-row-cells row) nil)))))
    (cons (funcall extract-row (markdown-table-widget-parsed-table-header parsed))
          (mapcar extract-row (markdown-table-widget-parsed-table-rows parsed)))))

(defun mtw-test--all-overlay-lines ()
  "Return all visual lines displayed by `markdown-table-widget' row overlays."
  (let* ((ovs (seq-filter (lambda (ov)
                            (and (overlay-get ov 'markdown-table-widget)
                                 (overlay-get ov 'before-string)))
                          (overlays-in (point-min) (point-max))))
         (sorted (sort ovs (lambda (a b) (< (overlay-start a) (overlay-start b))))))
    (cl-mapcan (lambda (ov)
                 (split-string (overlay-get ov 'before-string) "\n"))
               sorted)))

;;; ---------------------------------------------------------------------------
;;; 1. Parser tests (both tree-sitter and fallback scanner)
;;; ---------------------------------------------------------------------------

(defun mtw-test--run-core-parse-assertions (mode)
  "Run shared parser assertions in MODE."
  ;; Standard table with alignments.
  (mtw-test--with-buffer
      "| Name | Age | Score |\n| :--- | :---: | ---: |\n| Alice | 30 | 95 |\n| Bob | 25 | 88 |\n"
      mode
    (let ((tables (markdown-table-widget-parse-tables)))
      (should (= (length tables) 1))
      (let ((tbl (car tables)))
        (should (equal (markdown-table-widget-parsed-table-alignments tbl)
                       [left center right]))
        (should (equal (mtw-test--table-cell-texts tbl)
                       '(("Name" "Age" "Score")
                         ("Alice" "30" "95")
                         ("Bob" "25" "88")))))))

  ;; Borderless table (no leading or trailing pipes).
  (mtw-test--with-buffer
      "Col1 | Col2\n--- | ---:\nFoo | Bar\n"
      mode
    (let ((tables (markdown-table-widget-parse-tables)))
      (should (= (length tables) 1))
      (should (equal (markdown-table-widget-parsed-table-alignments (car tables))
                     [left right]))
      (should (equal (mtw-test--table-cell-texts (car tables))
                     '(("Col1" "Col2") ("Foo" "Bar"))))))

  ;; Header-only table (0 data rows).
  (mtw-test--with-buffer
      "| H1 | H2 |\n| --- | --- |\n"
      mode
    (let ((tables (markdown-table-widget-parse-tables)))
      (should (= (length tables) 1))
      (should (null (markdown-table-widget-parsed-table-rows (car tables))))
      (should (equal (mtw-test--table-cell-texts (car tables))
                     '(("H1" "H2"))))))

  ;; Table at EOF with no trailing newline.
  (mtw-test--with-buffer
      "| A | B |\n|---|---|\n| 1 | 2 |"
      mode
    (let ((tables (markdown-table-widget-parse-tables)))
      (should (= (length tables) 1))
      (should (equal (mtw-test--table-cell-texts (car tables))
                     '(("A" "B") ("1" "2"))))))

  ;; Empty cells, adjacent pipes `|| 2 ||', missing cells, extra cells.
  ;; Specifically guards against tree-sitter-markdown's `||' ERROR quirk!
  (mtw-test--with-buffer
      "| A | B | C |\n|---|---|---|\n| | | |\n|| 2 ||\n| 1 |\n| 1 | 2 | 3 | 4 |\n"
      mode
    (let ((tables (markdown-table-widget-parse-tables)))
      (should (= (length tables) 1))
      (should (equal (mtw-test--table-cell-texts (car tables))
                     '(("A" "B" "C" "")
                       ("" "" "" "")
                       ("" "2" "" "")
                       ("1" "" "" "")
                       ("1" "2" "3" "4"))))))

  ;; Escaped pipes vs double backslashes before pipe.
  (mtw-test--with-buffer
      "| Expr | Note |\n| --- | --- |\n| a\\|b | ok |\n| a\\\\|b |\n"
      mode
    (let ((tables (markdown-table-widget-parse-tables)))
      (should (= (length tables) 1))
      (should (equal (mtw-test--table-cell-texts (car tables))
                     '(("Expr" "Note")
                       ("a\\|b" "ok")
                       ("a\\\\" "b"))))))

  ;; Blockquote table.
  (mtw-test--with-buffer
      "> | A | B |\n> |---|---|\n> | 1 | 2 |\n"
      mode
    (let ((tables (markdown-table-widget-parse-tables)))
      (should (= (length tables) 1))
      (should (equal (substring-no-properties
                      (markdown-table-widget-parsed-table-prefix (car tables)))
                     "> "))
      (should (equal (mtw-test--table-cell-texts (car tables))
                     '(("A" "B") ("1" "2"))))))

  ;; Indented table inside a list item.
  (mtw-test--with-buffer
      "- item\n\n  | A | B |\n  |---|---|\n  | 1 | 2 |\n"
      mode
    (let ((tables (markdown-table-widget-parse-tables)))
      (should (= (length tables) 1))
      (should (equal (substring-no-properties
                      (markdown-table-widget-parsed-table-cont-prefix (car tables)))
                     "  "))
      (should (equal (mtw-test--table-cell-texts (car tables))
                     '(("A" "B") ("1" "2"))))))

  ;; Fenced code blocks MUST be ignored (both backtick and tilde fences).
  (mtw-test--with-buffer
      "```markdown\n| A | B |\n|---|---|\n| 1 | 2 |\n```\n\n~~~\n| C | D |\n|---|---|\n| 3 | 4 |\n~~~\n\n| Real | Table |\n|---|---|\n| Yes | Indeed |\n"
      mode
    (let ((tables (markdown-table-widget-parse-tables)))
      (should (= (length tables) 1))
      (should (equal (mtw-test--table-cell-texts (car tables))
                     '(("Real" "Table") ("Yes" "Indeed"))))))

  ;; Setext heading / thematic break (`Heading\n---') is NOT a table!
  (mtw-test--with-buffer
      "Heading\n---\n\nParagraph\n"
      mode
    (should (null (markdown-table-widget-parse-tables))))

  ;; Single-column piped table IS valid, and partial-range query hitting
  ;; only line 1 still finds the table!
  (mtw-test--with-buffer
      "Intro\n\n| Solo |\n| ---: |\n| 42 |\n"
      mode
    (let* ((hdr-pos (save-excursion (search-forward "| Solo") (line-beginning-position)))
           (hdr-eol (save-excursion (goto-char hdr-pos) (line-end-position)))
           (tables (markdown-table-widget-parse-tables hdr-pos hdr-eol)))
      (should (= (length tables) 1))
      (should (equal (markdown-table-widget-parsed-table-alignments (car tables))
                     [right]))
      (should (equal (mtw-test--table-cell-texts (car tables))
                     '(("Solo") ("42")))))))

(ert-deftest mtw-test-parse-fallback-scanner ()
  "Verify GFM table parsing with the linear-time fallback scanner."
  (mtw-test--run-core-parse-assertions #'text-mode))

(ert-deftest mtw-test-parse-treesit-backend ()
  "Verify GFM table parsing with `markdown-ts-mode' tree-sitter backend."
  (skip-unless mtw-test--has-markdown-ts)
  (mtw-test--run-core-parse-assertions #'markdown-ts-mode))

(ert-deftest mtw-test-parse-table-at-point ()
  "Verify `markdown-table-widget-parse-table-at-point' across positions."
  (dolist (mode (if mtw-test--has-markdown-ts
                    (list #'text-mode #'markdown-ts-mode)
                  (list #'text-mode)))
    (mtw-test--with-buffer
        "Before\n\n> | A | B |\n> |---|---|\n> | 1 | 2 |\n\nAfter\n"
        mode
      (should (null (markdown-table-widget-parse-table-at-point (point-min))))
      (search-forward "> | A")
      ;; Inside blockquote prefix `> ' on header line.
      (should (markdown-table-widget-parse-table-at-point (line-beginning-position)))
      ;; Inside header cell.
      (should (markdown-table-widget-parse-table-at-point (point)))
      ;; Inside data row.
      (forward-line 2)
      (should (markdown-table-widget-parse-table-at-point (point)))
      ;; On "After" line.
      (goto-char (point-max))
      (should (null (markdown-table-widget-parse-table-at-point (point)))))))

;;; ---------------------------------------------------------------------------
;;; 2. Cell extraction, invisibility, overlays, and `markdown-ts-appear' compat
;;; ---------------------------------------------------------------------------

(ert-deftest mtw-test-cell-extraction-invisibility-spec ()
  "Inactive `invisible' props are stripped; active ones omitted or ellipsized."
  (mtw-test--with-buffer "| **bold** | secret |\n|---|---|\n| a\\|b | x |\n" #'text-mode
    ;; Mark `**' with `'invisible 'markdown-ts--markup'.
    (put-text-property 3 5 'invisible 'markdown-ts--markup)
    (put-text-property 9 11 'invisible 'markdown-ts--markup)
    ;; Mark `secret' with ellipsis invisibility `'ell'.
    (put-text-property 14 20 'invisible 'ell)
    ;; Case 1: Only `'ell' is active (with ellipsis); `'markdown-ts--markup' is NOT!
    (setq-local buffer-invisibility-spec '((ell . t)))
    (let* ((tbl (car (markdown-table-widget-parse-tables)))
           (hrow (markdown-table-widget-parsed-table-header tbl))
           (c0 (markdown-table-widget-parse-extract-cell
                (aref (markdown-table-widget-parsed-row-cells hrow) 0)
                (markdown-table-widget-parsed-row-bol hrow)
                (markdown-table-widget-parsed-row-eol hrow)
                markdown-table-widget-cell-properties t nil))
           (c1 (markdown-table-widget-parse-extract-cell
                (aref (markdown-table-widget-parsed-row-cells hrow) 1)
                (markdown-table-widget-parsed-row-bol hrow)
                (markdown-table-widget-parsed-row-eol hrow)
                markdown-table-widget-cell-properties t nil)))
      ;; `**bold**' must remain visible and have its inactive `invisible' stripped!
      (should (equal c0 "**bold**"))
      (should-not (get-text-property 0 'invisible c0))
      ;; `secret' becomes "...".
      (should (equal c1 "...")))
    ;; Case 2: Activate `'markdown-ts--markup' in `buffer-invisibility-spec'.
    (add-to-invisibility-spec 'markdown-ts--markup)
    (let* ((tbl (car (markdown-table-widget-parse-tables)))
           (hrow (markdown-table-widget-parsed-table-header tbl))
           (c0 (markdown-table-widget-parse-extract-cell
                (aref (markdown-table-widget-parsed-row-cells hrow) 0)
                (markdown-table-widget-parsed-row-bol hrow)
                (markdown-table-widget-parsed-row-eol hrow)
                markdown-table-widget-cell-properties t nil)))
      (should (equal c0 "bold")))))

(ert-deftest mtw-test-cell-extraction-overlays-and-composability ()
  "Preserve cell-scoped overlays (e.g. `markdown-ts-appear') and ignore row overlays."
  (mtw-test--with-buffer "| $x^2$ | **hi** |\n|---|---|\n| a\\|b | plain |\n" #'text-mode
    (add-to-invisibility-spec 'appear-hide)
    ;; Simulate a cell-scoped math preview overlay on `$x^2$' (pos 3..8).
    (let ((math-ov (make-overlay 3 8)))
      (overlay-put math-ov 'display "x²")
      (overlay-put math-ov 'face 'italic))
    ;; Simulate `markdown-ts-appear' hiding `**' via cell-scoped overlays.
    (let ((d1 (make-overlay 11 13))
          (d2 (make-overlay 15 17))
          (bf (make-overlay 13 15)))
      (overlay-put d1 'invisible 'appear-hide)
      (overlay-put d2 'invisible 'appear-hide)
      (overlay-put bf 'face 'bold))
    ;; Simulate a row-wide overlay (e.g. `markdown-ts--in-table-mode-ov') that
    ;; MUST NOT bleed into cell strings!
    (let ((row-ov (make-overlay 1 (line-end-position))))
      (overlay-put row-ov 'display "SHOULD-BE-IGNORED"))
    (let* ((tbl (car (markdown-table-widget-parse-tables)))
           (hrow (markdown-table-widget-parsed-table-header tbl))
           (drow (car (markdown-table-widget-parsed-table-rows tbl)))
           (c0 (markdown-table-widget-parse-extract-cell
                (aref (markdown-table-widget-parsed-row-cells hrow) 0)
                (markdown-table-widget-parsed-row-bol hrow)
                (markdown-table-widget-parsed-row-eol hrow)
                markdown-table-widget-cell-properties t t))
           (c1 (markdown-table-widget-parse-extract-cell
                (aref (markdown-table-widget-parsed-row-cells hrow) 1)
                (markdown-table-widget-parsed-row-bol hrow)
                (markdown-table-widget-parsed-row-eol hrow)
                markdown-table-widget-cell-properties t t))
           (c-pipe (markdown-table-widget-parse-extract-cell
                    (aref (markdown-table-widget-parsed-row-cells drow) 0)
                    (markdown-table-widget-parsed-row-bol drow)
                    (markdown-table-widget-parsed-row-eol drow)
                    markdown-table-widget-cell-properties t nil)))
      (should (equal (get-text-property 0 'display c0) "x²"))
      (should (equal (get-text-property 0 'face c0) 'italic))
      (should (equal c1 "hi"))
      (should (equal (get-text-property 0 'face c1) 'bold))
      (should (equal c-pipe "a|b")))))

(ert-deftest mtw-test-inline-treesit-fontification ()
  "In `markdown-ts-mode', unfontified inline markup inside cells gets styled."
  (skip-unless (and mtw-test--has-markdown-ts
                    (treesit-language-available-p 'markdown-inline)))
  (mtw-test--with-buffer
      "| **Bold** | `a\\|b` | [Docs](https://example.com) | a_b_c |\n|---|---|---|---|\n| *Ital* | ~~Del~~ | <https://gnu.org> | ok |\n"
      #'markdown-ts-mode
    (font-lock-ensure)
    (let* ((tbl (car (markdown-table-widget-parse-tables)))
           (hrow (markdown-table-widget-parsed-table-header tbl))
           (drow (car (markdown-table-widget-parsed-table-rows tbl)))
           (extract (lambda (row idx)
                      (markdown-table-widget-parse-extract-cell
                       (aref (markdown-table-widget-parsed-row-cells row) idx)
                       (markdown-table-widget-parsed-row-bol row)
                       (markdown-table-widget-parsed-row-eol row)
                       markdown-table-widget-cell-properties t t))))
      ;; `**Bold**' styled with `markdown-ts-bold'.
      (let ((b (funcall extract hrow 0)))
        (should (equal b "**Bold**"))
        (should (memq 'markdown-ts-bold (ensure-list (get-text-property 3 'face b)))))
      ;; `` `a\|b` `` unescaped to `` `a|b` `` and styled as code span!
      (let ((c (funcall extract hrow 1)))
        (should (equal c "`a|b`"))
        (should (memq 'markdown-ts-code-span (ensure-list (get-text-property 2 'face c)))))
      ;; `[Docs](https://example.com)' has clickable link metadata!
      (let ((l (funcall extract hrow 2)))
        (should (equal (get-text-property 2 'help-echo l) "https://example.com"))
        (should (equal (get-text-property 2 'markdown-table-widget-url l)
                       "https://example.com"))
        (should (get-text-property 2 'keymap l)))
      ;; `*Ital*' styled with `markdown-ts-emphasis' and `a_b_c' is NOT italic.
      (let ((ital (funcall extract drow 0))
            (snake (funcall extract hrow 3)))
        (should (memq 'markdown-ts-emphasis (ensure-list (get-text-property 2 'face ital))))
        (should-not (memq 'markdown-ts-emphasis
                          (ensure-list (get-text-property 2 'face snake)))))
      ;; `~~Del~~' has single `markdown-ts-strikethrough' (no duplicate).
      (let* ((del (funcall extract drow 1))
             (faces (ensure-list (get-text-property 3 'face del))))
        (should (= (cl-count 'markdown-ts-strikethrough faces) 1)))
      ;; `[Docs](https://example.com)' uses `markdown-ts-link'.
      (let ((l (funcall extract hrow 2)))
        (should (memq 'markdown-ts-link (ensure-list (get-text-property 2 'face l)))))
      ;; With `markdown-ts-hide-markup' enabled, delimiters, autolink angles,
      ;; and link URLs hide!
      (markdown-ts-toggle-hide-markup)
      (let ((b-hidden (funcall extract hrow 0))
            (l-hidden (funcall extract hrow 2))
            (i-hidden (funcall extract drow 0))
            (d-hidden (funcall extract drow 1))
            (u-hidden (funcall extract drow 2)))
        (should (equal b-hidden "Bold"))
        (should (equal l-hidden "Docs"))
        (should (equal (get-text-property 0 'help-echo l-hidden)
                       "https://example.com"))
        (should (equal i-hidden "Ital"))
        (should (equal d-hidden "Del"))
        (should (equal u-hidden "https://gnu.org"))))))

;;; ---------------------------------------------------------------------------
;;; 3. Layout, alignment, CJK, emoji, wrapping, borders, graphical spacers
;;; ---------------------------------------------------------------------------

(ert-deftest mtw-test-layout-unicode-and-ascii-alignment ()
  "All visual lines of a rendered table align cleanly across mixed CJK/ASCII/emoji."
  (mtw-test--with-buffer "" #'text-mode
    (dolist (unicode '(t nil))
      (let* ((opts (markdown-table-widget-layout-opts-create
                    :graphic-p nil
                    :use-unicode-borders unicode
                    :zebra-stripe t
                    :wrap-columns t
                    :max-width-fraction 1.0
                    :cell-padding 1
                    :header-face 'markdown-table-widget-header
                    :border-face 'markdown-table-widget-border
                    :zebra-face 'markdown-table-widget-zebra))
             (res (markdown-table-widget-layout-render
                   ["Name" "语言" "Score"]
                   (list ["Alice" "中文测试" "100"]
                         ["Bob" "日本語" "9"]
                         ["Carol" "English" "42"])
                   [left center right]
                   "" "" opts))
             (lines (append (split-string (markdown-table-widget-rendered-header-string res) "\n")
                            (list (markdown-table-widget-rendered-separator-string res))
                            (cl-mapcan (lambda (r) (split-string r "\n"))
                                       (markdown-table-widget-rendered-row-strings res))))
             (expected-w (string-width (car lines))))
        ;; Every single line must have the exact same display column width!
        (dolist (line lines)
          (should (= (string-width line) expected-w)))
        ;; Check border glyph style.
        (if unicode
            (should (string-prefix-p "┌" (car lines)))
          (should (string-prefix-p "+" (car lines))))
        ;; Check alignment inside rows: "9" right-aligned in col 2 (preceded by spaces).
        (let ((bob-line (nth 4 lines)))
          (should (string-match-p "   9 " bob-line)))
        ;; Check zebra stripe: row 0 (Alice) has no zebra; row 1 (Bob) has zebra;
        ;; row 2 (Carol) has no zebra!
        (let ((alice-str (nth 0 (markdown-table-widget-rendered-row-strings res)))
              (bob-str (nth 1 (markdown-table-widget-rendered-row-strings res)))
              (carol-str (nth 2 (markdown-table-widget-rendered-row-strings res))))
          (should-not (memq 'markdown-table-widget-zebra
                            (ensure-list (get-text-property 2 'face alice-str))))
          (should (memq 'markdown-table-widget-zebra
                        (ensure-list (get-text-property 2 'face bob-str))))
          (should-not (memq 'markdown-table-widget-zebra
                            (ensure-list (get-text-property 2 'face carol-str)))))))))

(ert-deftest mtw-test-layout-wrapping-waterfill-cjk-and-emoji ()
  "Verify water-filling column widths, CJK kinsoku, ZWJ emoji, and display runs."
  (mtw-test--with-buffer "" #'text-mode
    (let* ((opts (markdown-table-widget-layout-opts-create
                  :graphic-p nil
                  :use-unicode-borders t
                  :wrap-columns t
                  :max-width-fraction 0.5 ; ~39 cols in 80-col batch frame
                  :cell-padding 1
                  :header-face 'markdown-table-widget-header
                  :border-face 'markdown-table-widget-border
                  :zebra-face 'markdown-table-widget-zebra))
           (zwj-emoji "👨‍👩‍👧‍👦")
           (atom-disp (propertize "raw-very-long-tex" 'display "[EQ]"))
           (res (markdown-table-widget-layout-render
                 ["ID" "Description"]
                 (list (vector "1" "This is a much longer English description that should wrap cleanly at word boundaries.")
                       (vector "2" "这是一段很长的中文描述，用于测试自动换行和标点避头尾规则。")
                       (vector "3" (concat zwj-emoji " " atom-disp " SuperLongUnbreakableTokenWithoutSpaces1234567890")))
                 [right left]
                 "" "" opts))
           (r0-lines (split-string (nth 0 (markdown-table-widget-rendered-row-strings res)) "\n"))
           (r1-lines (split-string (nth 1 (markdown-table-widget-rendered-row-strings res)) "\n"))
           (r2-lines (split-string (nth 2 (markdown-table-widget-rendered-row-strings res)) "\n")))
      ;; Water-filling keeps narrow "ID" column at natural width (>= 2), never wrapping "1"!
      (should (>= (aref (markdown-table-widget-rendered-col-widths res) 0) 2))
      ;; Wide description column wrapped onto multiple visual lines.
      (should (> (length r0-lines) 1))
      (should (> (length r1-lines) 1))
      (should (> (length r2-lines) 1))
      ;; CJK kinsoku: no wrapped line should start cell 1 with `，' or `。'.
      (dolist (ln r1-lines)
        (should-not (string-match-p "│ [，。]" ln)))
      ;; Atomic `display' run "[EQ]" must not be split apart!
      (let ((joined-r2 (string-join r2-lines "\n")))
        (should (string-search zwj-emoji joined-r2))
        (let ((pos (string-search "raw-very-long-tex" joined-r2)))
          (should pos)
          (should (equal (get-text-property pos 'display joined-r2) "[EQ]"))))
      ;; Sticky header is strictly single-line!
      (should-not (string-search "\n" (markdown-table-widget-rendered-sticky-header res))))))

(ert-deftest mtw-test-layout-ultra-narrow-and-no-wrap ()
  "Layout handles ultra-narrow windows without hanging, and honors `wrap-columns nil'."
  (mtw-test--with-buffer "" #'text-mode
    ;; Ultra-narrow stress test (fraction 0.1).
    (let* ((opts (markdown-table-widget-layout-opts-create
                  :graphic-p nil
                  :use-unicode-borders t
                  :wrap-columns t
                  :max-width-fraction 0.1
                  :cell-padding 1
                  :header-face 'markdown-table-widget-header
                  :border-face 'markdown-table-widget-border))
           (res (markdown-table-widget-layout-render
                 ["Alpha" "Beta" "Gamma" "Delta"]
                 (list ["1234567890" "abcdefghij" "中文测试数据" "🚀🎉🔥"])
                 [left left left left]
                 "" "" opts)))
      (should (stringp (markdown-table-widget-rendered-header-string res)))
      (should (= (length (markdown-table-widget-rendered-row-strings res)) 1)))
    ;; `wrap-columns nil' never wraps long cells.
    (let* ((opts (markdown-table-widget-layout-opts-create
                  :graphic-p nil
                  :use-unicode-borders t
                  :wrap-columns nil
                  :max-width-fraction 0.5
                  :cell-padding 1
                  :header-face 'markdown-table-widget-header
                  :border-face 'markdown-table-widget-border))
           (long-text (make-string 120 ?x))
           (res (markdown-table-widget-layout-render
                 ["H"] (list (vector long-text)) [left] "" "" opts))
           ;; Row string has 2 lines: the single unwrapped data line + bottom border.
           (r-lines (split-string (car (markdown-table-widget-rendered-row-strings res)) "\n")))
      (should (= (length r-lines) 2))
      (should (string-search long-text (car r-lines))))))

(ert-deftest mtw-test-layout-graphical-spacers-and-prefix ()
  "Graphical layout emits `:align-to' on rows, `:width' on sticky header, and keeps prefixes."
  (mtw-test--with-buffer "" #'text-mode
    (let* ((opts (markdown-table-widget-layout-opts-create
                  :graphic-p t
                  :use-unicode-borders t
                  :wrap-columns t
                  :max-width-fraction 0.5
                  :cell-padding 1
                  :header-face 'markdown-table-widget-header
                  :border-face 'markdown-table-widget-border
                  :zebra-face 'markdown-table-widget-zebra))
           (res (markdown-table-widget-layout-render
                 ["Col A" "Very Long Header Title That Might Truncate"]
                 (list ["Short" "A long blockquote table row that definitely wraps across multiple lines."])
                 [left right]
                 "> " "> " opts))
           (row0 (car (markdown-table-widget-rendered-row-strings res)))
           (sticky (markdown-table-widget-rendered-sticky-header res)))
      ;; Every visual line preserves the `> ' blockquote prefix!
      (dolist (ln (append (split-string (markdown-table-widget-rendered-header-string res) "\n")
                          (list (markdown-table-widget-rendered-separator-string res))
                          (split-string row0 "\n")))
        (should (string-prefix-p "> " ln)))
      ;; Graphical data rows use `(space :align-to (...))' display specs.
      (let ((has-align-to nil)
            (pos 0)
            (len (length row0)))
        (while (< pos len)
          (let ((disp (get-text-property pos 'display row0)))
            (when (and (listp disp) (eq (car disp) 'space) (plist-get (cdr disp) :align-to))
              (setq has-align-to t)))
          (setq pos (or (next-single-property-change pos 'display row0 len) len)))
        (should has-align-to))
      ;; Graphical sticky header uses absolute `:align-to' specs (so it skips
      ;; left-fringe/left-margin/left-scroll-bar automatically), has no newline,
      ;; and styles truncation ellipsis with `header-face'.
      (should-not (string-search "\n" sticky))
      (let ((has-align-to nil)
            (pos 0)
            (len (length sticky)))
        (while (< pos len)
          (let ((disp (get-text-property pos 'display sticky)))
            (when (and (listp disp) (eq (car disp) 'space) (plist-get (cdr disp) :align-to))
              (setq has-align-to t)))
          (setq pos (or (next-single-property-change pos 'display sticky len) len)))
        (should has-align-to))
      (when-let* ((ell-pos (string-search "…" sticky)))
        (should (eq (get-text-property ell-pos 'face sticky)
                    'markdown-table-widget-header))))))

;;; ---------------------------------------------------------------------------
;;; 4. Minor mode lifecycle, navigation, editing, isearch, sticky header
;;; ---------------------------------------------------------------------------

(ert-deftest mtw-test-mode-lifecycle-and-non-destructive ()
  "Enabling and disabling `markdown-table-widget-mode' never alters buffer text."
  (let ((src "# Title\n\n| A | B |\n|---|---|\n| 1 | 2 |\n| 3 | 4 |\n\nFooter\n"))
    (dolist (mode (if mtw-test--has-markdown-ts
                      (list #'text-mode #'markdown-ts-mode)
                    (list #'text-mode)))
      (mtw-test--with-buffer src mode
        (set-buffer-modified-p nil)
        (markdown-table-widget-mode 1)
        (should markdown-table-widget-mode)
        (should (equal (buffer-string) src))
        (should-not (buffer-modified-p))
        (should (= (length markdown-table-widget--tables) 1))
        ;; 1 header + 1 separator + 2 data row overlays = 4 row overlays,
        ;; each owning a distinct (non-`eq') `display' string so Emacs never
        ;; merges adjacent rows.
        (let ((ovs (markdown-table-widget--table-row-ovs
                    (car markdown-table-widget--tables))))
          (should (= (length ovs) 4))
          (dotimes (i (1- (length ovs)))
            (should (equal (overlay-get (nth i ovs) 'display) "\n"))
            (should-not (eq (overlay-get (nth i ovs) 'display)
                            (overlay-get (nth (1+ i) ovs) 'display)))))
        ;; Disable mode: complete teardown.
        (markdown-table-widget-mode -1)
        (should-not markdown-table-widget-mode)
        (should (equal (buffer-string) src))
        (should (null markdown-table-widget--tables))
        (should (null (seq-filter (lambda (ov) (overlay-get ov 'markdown-table-widget))
                                  (overlays-in (point-min) (point-max)))))))))

(ert-deftest mtw-test-terminal-toggle ()
  "When `markdown-table-widget-enable-in-terminal' is nil, batch/terminal renders nothing."
  (with-temp-buffer
    (let ((markdown-table-widget-enable-in-terminal nil))
      (insert "| A | B |\n|---|---|\n| 1 | 2 |\n")
      (text-mode)
      (markdown-table-widget-mode 1)
      (should (null markdown-table-widget--tables))
      (markdown-table-widget-mode -1))))

(ert-deftest mtw-test-navigation-and-keymap-boundaries ()
  "Row-by-row `next-line' lands on separator row too, and `e' is bound only inside table."
  (mtw-test--with-buffer
      "Before\n| A | B |\n|---|---|\n| 1 | 2 |\n| 3 | 4 |\nAfter\n"
      #'text-mode
    (markdown-table-widget-mode 1)
    (setq line-move-visual nil)
    (goto-char (point-min))
    ;; Line 1: "Before" — `e' is normal self-insert.
    (should (eq (key-binding (kbd "e")) #'self-insert-command))
    ;; Step into Header (line 2).
    (call-interactively #'next-line)
    (should (= (line-number-at-pos) 2))
    (should (eq (key-binding (kbd "e")) #'markdown-table-widget-edit))
    ;; Step onto Separator line (line 3, matching `org-table-widget').
    (call-interactively #'next-line)
    (should (= (line-number-at-pos) 3))
    (should (eq (key-binding (kbd "e")) #'markdown-table-widget-edit))
    ;; Also check at eol of delimiter line.
    (save-excursion
      (end-of-line)
      (should (eq (key-binding (kbd "e")) #'markdown-table-widget-edit)))
    ;; Step to Data row 1 (line 4).
    (call-interactively #'next-line)
    (should (= (line-number-at-pos) 4))
    (should (eq (key-binding (kbd "e")) #'markdown-table-widget-edit))
    ;; Check at eol of Data row 1.
    (save-excursion
      (end-of-line)
      (should (eq (key-binding (kbd "e")) #'markdown-table-widget-edit)))
    ;; Step to Data row 2 (line 5).
    (call-interactively #'next-line)
    (should (= (line-number-at-pos) 5))
    (should (eq (key-binding (kbd "e")) #'markdown-table-widget-edit))
    ;; Step to "After" (line 6) — `e' must NOT trigger table edit!
    (call-interactively #'next-line)
    (should (= (line-number-at-pos) 6))
    (should (eq (key-binding (kbd "e")) #'self-insert-command))
    (markdown-table-widget-mode -1)))

(ert-deftest mtw-test-edit-modify-add-row-and-exit ()
  "Pressing `e' reveals source; editing and moving point out auto-re-renders."
  (mtw-test--with-buffer
      "Before\n| A | B |\n|---|---|\n| 1 | 2 |\nAfter\n"
      #'text-mode
    (markdown-table-widget-mode 1)
    ;; Move to header row and invoke `markdown-table-widget-edit'.
    (goto-char (point-min))
    (forward-line 1)
    (markdown-table-widget-edit)
    (should markdown-table-widget--revealed-table)
    (should (markdown-table-widget--table-revealed-p
             markdown-table-widget--revealed-table))
    ;; Overlays for this table are gone so raw text is editable.
    (should (null (seq-filter (lambda (ov) (overlay-get ov 'markdown-table-widget))
                              (overlays-in (point-min) (point-max)))))
    ;; Add a new row at the end of the table.
    (search-forward "| 1 | 2 |")
    (insert "\n| 3 | 4 |")
    ;; While point is still on the new row, post-command keeps it revealed.
    (markdown-table-widget--post-command)
    (should markdown-table-widget--revealed-table)
    ;; Move point out onto "After" line and trigger post-command.
    (search-forward "After")
    (markdown-table-widget--post-command)
    (should (null markdown-table-widget--revealed-table))
    (should (= (length markdown-table-widget--tables) 1))
    ;; Rendered widget now includes the newly added row `3` and `4`!
    (let ((rendered-text (string-join (mtw-test--all-overlay-lines) "\n")))
      (should (string-search "3" rendered-text))
      (should (string-search "4" rendered-text)))
    (markdown-table-widget-mode -1)))

(ert-deftest mtw-test-edit-split-and-invalidate-table ()
  "Editing a revealed table to split into two or break syntax reconciles cleanly."
  (mtw-test--with-buffer
      "Top\n| A | B |\n|---|---|\n| 1 | 2 |\nBottom\n"
      #'text-mode
    (markdown-table-widget-mode 1)
    (goto-char (point-min))
    (forward-line 1)
    (markdown-table-widget-edit)
    ;; Break the delimiter row so it is no longer a valid GFM table.
    (forward-line 1)
    (delete-region (line-beginning-position) (line-end-position))
    (insert "not a delimiter")
    (goto-char (point-min))
    (markdown-table-widget--post-command)
    (should (null markdown-table-widget--tables))
    (should (null (seq-filter (lambda (ov) (overlay-get ov 'markdown-table-widget))
                              (overlays-in (point-min) (point-max)))))
    (markdown-table-widget-mode -1)))

(ert-deftest mtw-test-reveal-on-point-and-manual-toggle ()
  "Verify `reveal-on-point' auto-reveal and `markdown-table-widget-toggle' override."
  (mtw-test--with-buffer
      "Top\n| A | B |\n|---|---|\n| 1 | 2 |\nBottom\n"
      #'text-mode
    (let ((markdown-table-widget-reveal-on-point t))
      (markdown-table-widget-mode 1)
      ;; Point is at "Top" -> table rendered.
      (should (null markdown-table-widget--revealed-table))
      (should (= (length (markdown-table-widget--table-row-ovs
                          (car markdown-table-widget--tables)))
                 3))
      ;; Move point into table -> auto-reveals!
      (forward-line 1)
      (markdown-table-widget--post-command)
      (should markdown-table-widget--revealed-table)
      ;; Manually toggle back to rendered widget -> stays rendered while inside!
      (markdown-table-widget-toggle)
      (should (null markdown-table-widget--revealed-table))
      (should markdown-table-widget--suppressed-table)
      (markdown-table-widget--post-command)
      (should (null markdown-table-widget--revealed-table))
      ;; Move out to "Top" -> suppression clears; moving back in auto-reveals again!
      (goto-char (point-min))
      (markdown-table-widget--post-command)
      (should (null markdown-table-widget--suppressed-table))
      (forward-line 1)
      (markdown-table-widget--post-command)
      (should markdown-table-widget--revealed-table)
      (markdown-table-widget-mode -1))))

(ert-deftest mtw-test-refresh-and-after-change-reconcile ()
  "Verify `markdown-table-widget-refresh' and deferred `after-change' flush."
  (mtw-test--with-buffer
      "Top\n| A | B |\n|---|---|\n| 1 | 2 |\n"
      #'text-mode
    (markdown-table-widget-mode 1)
    (should (string-prefix-p "┌" (car (mtw-test--all-overlay-lines))))
    ;; Switch to ASCII borders and refresh.
    (let ((markdown-table-widget-use-unicode-borders nil))
      (markdown-table-widget-refresh)
      (should (string-prefix-p "+" (car (mtw-test--all-overlay-lines)))))
    ;; Programmatic edit outside a revealed table schedules dirty reconciliation.
    (save-excursion
      (goto-char (point-max))
      (insert "\n| X | Y |\n|---|---|\n| 9 | 8 |\n"))
    (should markdown-table-widget--dirty-region)
    ;; Flush dirty timer synchronously to test reconciliation.
    (markdown-table-widget--flush-dirty-changes (current-buffer))
    (should (= (length markdown-table-widget--tables) 2))
    (markdown-table-widget-mode -1)))

(ert-deftest mtw-test-isearch-hooks ()
  "Verify `isearch' temporary reveal/restore and permanent reveal on match exit."
  (mtw-test--with-buffer
      "| A | B |\n|---|---|\n| needle | hay |\n"
      #'text-mode
    (markdown-table-widget-mode 1)
    (let* ((tbl (car markdown-table-widget--tables))
           (data-ov (nth 2 (markdown-table-widget--table-row-ovs tbl)))
           (orig-before (overlay-get data-ov 'before-string))
           (orig-disp (overlay-get data-ov 'display)))
      (should (equal orig-disp "\n"))
      ;; Temporary open via `isearch-update-post' exposes raw text.
      (goto-char (overlay-start data-ov))
      (search-forward "needle")
      (let ((isearch-other-end (match-beginning 0)))
        (markdown-table-widget--isearch-update-post))
      (should-not (overlay-get data-ov 'display))
      (should-not (overlay-get data-ov 'before-string))
      ;; Canceling `isearch' (`C-g') restores the row overlay cleanly.
      (let ((isearch-mode-end-hook-quit t))
        (markdown-table-widget--isearch-end))
      (should (equal (overlay-get data-ov 'display) orig-disp))
      (should (equal (overlay-get data-ov 'before-string) orig-before))
      ;; Accepting a match (`RET') permanently reveals the whole table.
      (let ((isearch-other-end (match-beginning 0)))
        (markdown-table-widget--isearch-update-post)
        (let ((isearch-mode-end-hook-quit nil))
          (markdown-table-widget--isearch-end)))
      (should (markdown-table-widget--table-revealed-p tbl))
      (should (eq markdown-table-widget--revealed-table tbl)))
    (markdown-table-widget-mode -1)))

(ert-deftest mtw-test-sticky-header-activation-and-restore ()
  "Sticky header activates when scrolled past table header and restores prior value."
  (let ((buf (generate-new-buffer " *mtw-sticky-test*")))
    (unwind-protect
        (with-current-buffer buf
          (let ((markdown-table-widget-enable-in-terminal t)
                (markdown-table-widget-sticky-header t))
            (insert "| Col1 | Col2 |\n| --- | --- |\n")
            (dotimes (i 40)
              (insert (format "| Row %d | Val %d |\n" i i)))
            (text-mode)
            (setq-local header-line-format "Original Header")
            (set-window-buffer (selected-window) buf)
            (set-window-start (selected-window) (point-min))
            (markdown-table-widget-mode 1)
            ;; At top of buffer: sticky header NOT active, original preserved!
            (should-not markdown-table-widget--header-line-active)
            (should (equal header-line-format "Original Header"))
            ;; Scroll window start onto data row 10 (past header).
            (goto-char (point-min))
            (forward-line 12)
            (set-window-start (selected-window) (line-beginning-position) t)
            (markdown-table-widget--update-sticky-header (selected-window))
            (should markdown-table-widget--header-line-active)
            (let ((evaluated (markdown-table-widget--eval-header-line)))
              (should (string-search "Col1" evaluated))
              (should (string-search "Col2" evaluated))
              (should-not (string-search "\n" evaluated)))
            ;; Scroll back to top: original `header-line-format' is restored!
            (set-window-start (selected-window) (point-min) t)
            (markdown-table-widget--update-sticky-header (selected-window))
            (should-not markdown-table-widget--header-line-active)
            (should (equal header-line-format "Original Header"))
            (markdown-table-widget-mode -1)))
      (kill-buffer buf))))

(ert-deftest mtw-test-performance-large-table ()
  "Rendering a 50-row, 5-column table finishes swiftly (< 1.0s)."
  (let ((rows (list "| ---: | :--- | :---: | :--- | :---: |"
                    "| ID | Name | Category | Description | Status |")))
    (dotimes (i 50)
      (push (format "| %d | Item-%d | 类型-%d | A detailed description with 中文 and `code_%d` text that wraps cleanly | OK |"
                    i i (mod i 5) i)
            rows))
    (let ((content (string-join (nreverse rows) "\n")))
      (mtw-test--with-buffer content (if mtw-test--has-markdown-ts
                                         #'markdown-ts-mode
                                       #'text-mode)
        (let ((t0 (float-time)))
          (markdown-table-widget-mode 1)
          (let ((elapsed (- (float-time) t0)))
            (should (= (length markdown-table-widget--tables) 1))
            (should (< elapsed 1.0)))
          (markdown-table-widget-mode -1))))))

(ert-deftest mtw-test-narrowed-buffer-safety ()
  "Narrowing inside or partially across a table does not error or leak."
  (dolist (mode (if mtw-test--has-markdown-ts
                    (list #'text-mode #'markdown-ts-mode)
                  (list #'text-mode)))
    (mtw-test--with-buffer
        "Intro\n\n| A | B |\n|---|---|\n| 1 | 2 |\n\n| C | D |\n|---|---|\n| 3 | 4 |\n"
        mode
      ;; Narrow strictly around the second table.
      (let* ((beg (save-excursion (search-forward "| C |") (line-beginning-position)))
             (end (point-max)))
        (narrow-to-region beg end)
        (markdown-table-widget-mode 1)
        (should (= (length markdown-table-widget--tables) 1))
        (markdown-table-widget-mode -1)
        (widen))
      ;; Narrow mid-table (straddling only row 1 of table 1): must not throw!
      (narrow-to-region 1 20)
      (markdown-table-widget-mode 1)
      (should (null markdown-table-widget--tables))
      (markdown-table-widget-mode -1)
      (widen))))

(ert-deftest mtw-test-tabs-crlf-and-row-separator ()
  "Cells with raw tabs and CRLF endings align evenly, and `row-separator' renders."
  (mtw-test--with-buffer
      "| A | B |\r\n|---|---|\r\n| foo\tbar | baz |\r\n| 1 | 2 |\r\n"
      #'text-mode
    (let ((markdown-table-widget-row-separator t))
      (markdown-table-widget-mode 1)
      (should (= (length markdown-table-widget--tables) 1))
      (let* ((lines (mtw-test--all-overlay-lines))
             (w (string-width (car lines))))
        ;; Expect: top + header + mid + row1 + row-sep + row2 + bottom = 7 lines!
        (should (= (length lines) 7))
        (dolist (ln lines)
          (should (= (string-width ln) w))
          (should-not (string-search "\t" ln))
          (should-not (string-search "\r" ln))))
      (markdown-table-widget-mode -1))))

(ert-deftest mtw-test-major-mode-switch-cleanup ()
  "Switching major modes cleans up all widget overlays and invisibility specs."
  (mtw-test--with-buffer
      "| A | B |\n|---|---|\n| 1 | 2 |\n"
      (if mtw-test--has-markdown-ts #'markdown-ts-mode #'text-mode)
    (markdown-table-widget-mode 1)
    (should (= (length markdown-table-widget--tables) 1))
    (should (seq-filter (lambda (ov) (overlay-get ov 'markdown-table-widget))
                        (overlays-in (point-min) (point-max))))
    ;; Switch to fundamental-mode -> `change-major-mode-hook' must clean up!
    (fundamental-mode)
    (should (null (seq-filter (lambda (ov) (overlay-get ov 'markdown-table-widget))
                              (overlays-in (point-min) (point-max)))))
    (should-not (and (listp buffer-invisibility-spec)
                     (memq 'markdown-table-widget buffer-invisibility-spec)))))

(ert-deftest mtw-test-split-revealed-table-into-two ()
  "Splitting one revealed table into two tables renders both on point exit."
  (mtw-test--with-buffer
      "Top\n| A | B |\n|---|---|\n| 1 | 2 |\n| 3 | 4 |\nBottom\n"
      #'text-mode
    (markdown-table-widget-mode 1)
    (should (= (length markdown-table-widget--tables) 1))
    (goto-char (point-min))
    (forward-line 1)
    (markdown-table-widget-edit)
    ;; Insert blank line + new header/delimiter before `| 3 | 4 |'.
    (search-forward "| 1 | 2 |")
    (insert "\n\n| X | Y |\n|---|---|")
    (goto-char (point-min))
    (markdown-table-widget--post-command)
    (should (null markdown-table-widget--revealed-table))
    (should (= (length markdown-table-widget--tables) 2))
    (markdown-table-widget-mode -1)))

(ert-deftest mtw-test-link-properties-survive-to-overlay ()
  "Clickable link properties survive all the way to rendered overlay `before-string'."
  (skip-unless (and mtw-test--has-markdown-ts
                    (treesit-language-available-p 'markdown-inline)))
  (mtw-test--with-buffer
      "| Site |\n|---|\n| [Emacs](https://www.gnu.org/software/emacs/) |\n"
      #'markdown-ts-mode
    (markdown-table-widget-mode 1)
    (let* ((tbl (car markdown-table-widget--tables))
           (data-ov (nth 2 (markdown-table-widget--table-row-ovs tbl)))
           (bstr (overlay-get data-ov 'before-string))
           (idx (string-search "Emacs" bstr)))
      (should idx)
      (should (equal (get-text-property idx 'help-echo bstr)
                     "https://www.gnu.org/software/emacs/"))
      (should (equal (get-text-property idx 'markdown-table-widget-url bstr)
                     "https://www.gnu.org/software/emacs/"))
      (should (get-text-property idx 'keymap bstr))
      (should (eq (get-text-property idx 'follow-link bstr) t)))
    (markdown-table-widget-mode -1)))

(ert-deftest mtw-test-header-only-table-rendering ()
  "A header-only GFM table (no data rows) renders with top and bottom borders."
  (mtw-test--with-buffer "| Only | Header |\n| --- | --- |\n" #'text-mode
    (markdown-table-widget-mode 1)
    (should (= (length markdown-table-widget--tables) 1))
    (let ((lines (mtw-test--all-overlay-lines)))
      (should (= (length lines) 3))
      (should (string-prefix-p "┌" (nth 0 lines)))
      (should (string-prefix-p "│" (nth 1 lines)))
      (should (string-prefix-p "└" (nth 2 lines))))
    (markdown-table-widget-mode -1)))

;;; ---------------------------------------------------------------------------
;;; 5. Regression tests for adversarial edge cases
;;; ---------------------------------------------------------------------------

(ert-deftest mtw-test-overlay-cons-priority-and-nesting ()
  "Cell overlays with cons-cell `(PRIMARY . SECONDARY)' priority sort without crashing."
  (mtw-test--with-buffer "| foo | bar |\n|---|---|\n| 1 | 2 |\n" #'text-mode
    (let ((ov-outer (make-overlay 3 6))
          (ov-inner (make-overlay 4 5))
          (ov-high (make-overlay 3 6)))
      ;; `(nil . 20)' mirrors `markdown-ts-table-mode' overlay priority format.
      (overlay-put ov-outer 'priority '(nil . 20))
      (overlay-put ov-outer 'face 'italic)
      (overlay-put ov-inner 'priority '(nil . 5))
      (overlay-put ov-inner 'face 'underline)
      (overlay-put ov-high 'priority 10)
      (overlay-put ov-high 'face 'bold)
      (markdown-table-widget-mode 1)
      (should (= (length markdown-table-widget--tables) 1))
      (let* ((ov (car (markdown-table-widget--table-row-ovs
                       (car markdown-table-widget--tables))))
             (s (overlay-get ov 'before-string))
             (idx (string-search "foo" s)))
        (should idx)
        ;; Primary 10 (`bold') has highest precedence on all chars of "foo".
        (should (eq (car (ensure-list (get-text-property idx 'face s))) 'bold)))
      (markdown-table-widget-mode -1))))

(ert-deftest mtw-test-narrowed-mid-table-reconcile ()
  "Reconciling inside a buffer narrowed mid-table does not throw `args-out-of-range'."
  (dolist (mode (if mtw-test--has-markdown-ts
                    (list #'text-mode #'markdown-ts-mode)
                  (list #'text-mode)))
    (mtw-test--with-buffer
        "Intro\n| A | B |\n|---|---|\n| 1 | 2 |\n| 3 | 4 |\n| 5 | 6 |\nEnd\n"
        mode
      (when (eq mode #'markdown-ts-mode)
        (font-lock-ensure))
      (markdown-table-widget-mode 1)
      (should (= (length markdown-table-widget--tables) 1))
      (narrow-to-region 28 (point-max))
      (markdown-table-widget--reconcile-region (point-min) (point-max) nil)
      ;; Original table spanning outside narrowing remains tracked without error.
      (should (= (length markdown-table-widget--tables) 1))
      (widen)
      (markdown-table-widget-mode -1))))

(ert-deftest mtw-test-dirty-region-marker-shift ()
  "Multi-edit inserting lines above a modified table still reconciles the table."
  (mtw-test--with-buffer
      (concat "Top\n"
              (apply #'concat (make-list 10 "filler line\n"))
              "| A | B |\n|---|---|\n| 1 | 2 |\n")
      #'text-mode
    (markdown-table-widget-mode 1)
    ;; Edit 1: modify cell inside table.
    (save-excursion
      (search-forward "| 1 ")
      (replace-match "| CHANGED "))
    ;; Edit 2: insert 20 lines at top of buffer BEFORE dirty timer fires.
    (save-excursion
      (goto-char (point-min))
      (dotimes (_ 20)
        (insert "inserted paragraph line here!\n")))
    (markdown-table-widget--flush-dirty-changes (current-buffer))
    (let ((rendered (string-join (mtw-test--all-overlay-lines) "\n")))
      (should (string-search "CHANGED" rendered)))
    (markdown-table-widget-mode -1)))

(ert-deftest mtw-test-revealed-edit-blockquote-borderless-and-adjacent-change ()
  "Typing new rows in blockquote/borderless tables or adjacent edits keeps reveal."
  (dolist (case (list
                 (cons "Top\n> | A | B |\n> |---|---|\n> | 1 | 2 |\nBottom\n" ">")
                 (cons "Top\nCol1 | Col2\n--- | ---\nFoo | Bar\nBottom\n" "B")))
    (mtw-test--with-buffer (car case) #'text-mode
      (markdown-table-widget-mode 1)
      (forward-line 1)
      (markdown-table-widget-edit)
      (forward-line 2)
      (end-of-line)
      ;; Single RET + first character of new row MUST keep table revealed!
      (insert "\n")
      (markdown-table-widget--post-command)
      (should markdown-table-widget--revealed-table)
      (insert (cdr case))
      (markdown-table-widget--post-command)
      (should markdown-table-widget--revealed-table)
      ;; Double RET (blank separating line) + prose exits cleanly and re-renders.
      (insert "\n\nNew paragraph")
      (markdown-table-widget--post-command)
      (should-not markdown-table-widget--revealed-table)
      (markdown-table-widget-mode -1)))
  ;; Adjacent edit above revealed table + dirty flush MUST NOT collapse it.
  (mtw-test--with-buffer "Top\n\n| A | B |\n|---|---|\n| 1 | 2 |\nBottom\n" #'text-mode
    (markdown-table-widget-mode 1)
    (forward-line 2)
    (markdown-table-widget-edit)
    (save-excursion
      (goto-char 5)
      (insert "x"))
    (markdown-table-widget--flush-dirty-changes (current-buffer))
    (should markdown-table-widget--revealed-table)
    (markdown-table-widget-mode -1)))

(ert-deftest mtw-test-markdown-ts-no-table-face-leak ()
  "Generic `markdown-ts-table*' faces do not leak over prose, zebra, or header."
  (skip-unless (and mtw-test--has-markdown-ts
                    (treesit-language-available-p 'markdown-inline)))
  (mtw-test--with-buffer
      "| Header | *Ital* |\n|---|---|\n| plain | **bold** |\n| zebra | [link](https://x.com) |\n"
      #'markdown-ts-mode
    ;; Explicitly run `font-lock-ensure' to match interactive `global-font-lock-mode'.
    (font-lock-ensure)
    (markdown-table-widget-mode 1)
    (let ((rendered (string-join (mtw-test--all-overlay-lines) "\n")))
      (dolist (word '("Header" "Ital" "plain" "bold" "zebra" "link"))
        (let* ((idx (string-search word rendered))
               (faces (ensure-list (get-text-property idx 'face rendered))))
          (should idx)
          (should-not (memq 'markdown-ts-table faces))
          (should-not (memq 'markdown-ts-table-cell faces))
          (should-not (memq 'markdown-ts-table-header faces))))
      (should (eq (get-text-property (string-search "plain" rendered) 'face rendered) nil))
      (should (eq (get-text-property (string-search "zebra" rendered) 'face rendered)
                  'markdown-table-widget-zebra))
      (should (memq 'markdown-ts-emphasis
                    (ensure-list (get-text-property (string-search "Ital" rendered)
                                                    'face rendered))))
      (should (memq 'markdown-ts-link
                    (ensure-list (get-text-property (string-search "link" rendered)
                                                    'face rendered)))))
    (markdown-table-widget-mode -1)))

(ert-deftest mtw-test-inline-images-refs-autolinks-and-cjk-offsets ()
  "Images, reference links, autolinks, and CJK/emoji inline offsets work cleanly."
  (skip-unless (and mtw-test--has-markdown-ts
                    (treesit-language-available-p 'markdown-inline)))
  (mtw-test--with-buffer
      "| 中文👨‍👩‍👧‍👦 **加粗** | ![alt](img.png) | [full][id] | [OK] |\n|---|---|---|---|\n| <https://gnu.org> | <a@b.com> | ~~删除线~~ | ok |\n\n[id]: https://example.com\n"
      #'markdown-ts-mode
    (markdown-ts-toggle-hide-markup)
    (font-lock-ensure)
    (markdown-table-widget-mode 1)
    (let ((rendered (string-join (mtw-test--all-overlay-lines) "\n")))
      (should-not (string-search "**" rendered))
      (should-not (string-search "~~" rendered))
      (should-not (string-search "![" rendered))
      (should-not (string-search "<https" rendered))
      ;; Unresolved shortcut `[OK]' is kept verbatim with brackets.
      (should (string-search "[OK]" rendered))
      ;; Resolved reference link and email autolink carry exact URLs.
      (let ((bold-i (string-search "加粗" rendered))
            (ref-i (string-search "full" rendered))
            (img-i (string-search "alt" rendered))
            (mail-i (string-search "a@b.com" rendered)))
        (should (memq 'markdown-ts-bold
                      (ensure-list (get-text-property bold-i 'face rendered))))
        (should (equal (get-text-property ref-i 'markdown-table-widget-url rendered)
                       "https://example.com"))
        (should (equal (get-text-property img-i 'markdown-table-widget-url rendered)
                       "img.png"))
        (should (equal (get-text-property mail-i 'markdown-table-widget-url rendered)
                       "mailto:a@b.com"))))
    (markdown-table-widget-mode -1)))

(ert-deftest mtw-test-auto-refresh-on-hide-markup-and-no-terminal-churn ()
  "Toggling `markdown-ts-toggle-hide-markup' auto-refreshes; disabled tty does not churn."
  (when (and mtw-test--has-markdown-ts
             (treesit-language-available-p 'markdown-inline))
    (mtw-test--with-buffer "| **Bold** |\n|---|\n| 1 |\n" #'markdown-ts-mode
      (markdown-table-widget-mode 1)
      (should (string-search "**Bold**" (string-join (mtw-test--all-overlay-lines) "\n")))
      (markdown-ts-toggle-hide-markup)
      (markdown-table-widget--post-command)
      (let ((after (string-join (mtw-test--all-overlay-lines) "\n")))
        (should-not (string-search "**Bold**" after))
        (should (string-search "Bold" after)))
      (markdown-table-widget-mode -1)))
  ;; When disabled on terminal, `post-command' must NOT repeatedly re-render.
  (with-temp-buffer
    (let ((markdown-table-widget-enable-in-terminal nil)
          (calls 0))
      (insert "| A | B |\n|---|---|\n| 1 | 2 |\n")
      (text-mode)
      (markdown-table-widget-mode 1)
      (cl-letf (((symbol-function 'markdown-table-widget--render-buffer)
                 (lambda (&rest _) (setq calls (1+ calls)))))
        (markdown-table-widget--post-command)
        (markdown-table-widget--post-command)
        (should (= calls 0)))
      (markdown-table-widget-mode -1))))

(ert-deftest mtw-test-sticky-header-edge-cases ()
  "Verify sticky header `%' escaping, table-end cutoff, `lnum'/`hscroll', and ellipsis face."
  (let ((buf (generate-new-buffer " *mtw-sticky-edge*")))
    (unwind-protect
        (with-current-buffer buf
          (let ((markdown-table-widget-enable-in-terminal t)
                (markdown-table-widget-sticky-header t))
            (insert "| CPU %b | Growth 100% |\n|---|---|\n")
            (dotimes (i 20)
              (insert (format "| %d | %d |\n" i i)))
            (insert "After\n")
            (text-mode)
            (setq-local header-line-format '(:eval "Dynamic Header"))
            (set-window-buffer (selected-window) buf)
            (markdown-table-widget-mode 1)
            (let* ((tbl (car markdown-table-widget--tables))
                   (bounds (markdown-table-widget--table-bounds tbl)))
              (goto-char (point-min))
              (forward-line 5)
              (set-window-start (selected-window) (line-beginning-position) t)
              (markdown-table-widget--update-sticky-header (selected-window))
              (let ((eval-str (markdown-table-widget--eval-header-line)))
                (should (string-search "CPU %%b" eval-str))
                (should (string-search "100%%" eval-str)))
              ;; When `wstart' equals `table-end' (0 rows visible), deactivate!
              (set-window-start (selected-window) (cdr bounds) t)
              (markdown-table-widget--update-sticky-header (selected-window))
              (should-not markdown-table-widget--header-line-active)
              ;; Original `header-line-format' preserved unflattened.
              (should (equal header-line-format '(:eval "Dynamic Header"))))
            (markdown-table-widget-mode -1)))
      (kill-buffer buf)))
  ;; Verify graphical `:align-to' shifts by exact `lnum' and `hscroll', and
  ;; truncated terminal ellipsis preserves `header-face'.
  (mtw-test--with-buffer "" #'text-mode
    (let* ((opts (markdown-table-widget-layout-opts-create
                  :graphic-p t :use-unicode-borders t :wrap-columns t
                  :max-width-fraction 0.5 :cell-padding 1
                  :header-face 'markdown-table-widget-header
                  :border-face 'markdown-table-widget-border))
           (res (markdown-table-widget-layout-render
                 ["CPU %b" "Long Header 100%"] (list ["1" "2"]) [left left] "" "" opts))
           (sdata (markdown-table-widget-rendered-sticky-data res))
           (s0 (markdown-table-widget-layout-render-sticky-from-data sdata 0 0 0))
           (s32 (markdown-table-widget-layout-render-sticky-from-data sdata 32 0 0))
           (collect-xs
            (lambda (str)
              (let ((pos 0) (len (length str)) out)
                (while (< pos len)
                  (let ((d (get-text-property pos 'display str)))
                    (when (and (listp d) (eq (car d) 'space)
                               (plist-get (cdr d) :align-to))
                      (push (car (plist-get (cdr d) :align-to)) out)))
                  (setq pos (or (next-single-property-change pos 'display str len) len)))
                (nreverse out)))))
      (should (equal (mapcar (lambda (x) (+ x 32)) (funcall collect-xs s0))
                     (funcall collect-xs s32))))
    (let* ((opts-t (markdown-table-widget-layout-opts-create
                    :graphic-p nil :use-unicode-borders t :wrap-columns t
                    :max-width-fraction 0.25 :cell-padding 1
                    :header-face 'markdown-table-widget-header
                    :border-face 'markdown-table-widget-border))
           (res-t (markdown-table-widget-layout-render
                   ["VeryLongHeaderNameHere" "SecondCol"] (list ["x" "y"])
                   [left left] "" "" opts-t))
           (sticky-t (markdown-table-widget-rendered-sticky-header res-t))
           (ell-pos (string-search "..." sticky-t)))
      (should ell-pos)
      (should (eq (get-text-property ell-pos 'face sticky-t)
                  'markdown-table-widget-header)))))

(ert-deftest mtw-test-parser-parity-lists-indented-code-and-interrupts ()
  "Fallback scanner matches tree-sitter on list tables, indented code, and interrupts."
  (dolist (case (list
                 (cons "- | A | B |\n  |---|---|\n  | 1 | 2 |\n" 1)
                 (cons "1. | A | B |\n   |---|---|\n   | 1 | 2 |\n" 1)
                 (cons "    | A | B |\n    |---|---|\n    | 1 | 2 |\n" 0)
                 (cons ">     | A | B |\n>     |---|---|\n>     | 1 | 2 |\n" 0)
                 (cons "Paragraph\n    | A | B |\n    |---|---|\n    | 1 | 2 |\n" 0)
                 (cons "- item\n\n    | A | B |\n    |---|---|\n    | 1 | 2 |\n" 1)
                 (cons "- item\n  - nested\n\n    | A | B |\n    |---|---|\n    | 1 | 2 |\n" 1)
                 (cons "| A | B |\n|---|---|\n| 1 | 2 |\n- list | with pipe\n" 1)))
    (let ((sample (car case))
          (expected-count (cdr case))
          (fb-bounds nil)
          (ts-bounds nil))
      (mtw-test--with-buffer sample #'text-mode
        (let ((tbls (markdown-table-widget-parse-tables)))
          (should (= (length tbls) expected-count))
          (setq fb-bounds
                (mapcar (lambda (tbl)
                          (list (markdown-table-widget-parsed-table-start tbl)
                                (markdown-table-widget-parsed-table-end tbl)
                                (length (markdown-table-widget-parsed-table-rows tbl))))
                        tbls))))
      (when mtw-test--has-markdown-ts
        (mtw-test--with-buffer sample #'markdown-ts-mode
          (let ((tbls (markdown-table-widget-parse-tables)))
            (should (= (length tbls) expected-count))
            (setq ts-bounds
                  (mapcar (lambda (tbl)
                            (list (markdown-table-widget-parsed-table-start tbl)
                                  (markdown-table-widget-parsed-table-end tbl)
                                  (length (markdown-table-widget-parsed-table-rows tbl))))
                          tbls))))
        (should (equal fb-bounds ts-bounds))))))

(ert-deftest mtw-test-uneven-prefixes-and-eob-keymap ()
  "Uneven prefixes align uniformly and `e' at `eobp' edits an EOF table."
  (mtw-test--with-buffer ">   | A | B |\n> |---|---|\n> | 1 | 2 |" #'text-mode
    (markdown-table-widget-mode 1)
    (let* ((lines (mtw-test--all-overlay-lines))
           (w (string-width (car lines))))
      (dolist (ln lines)
        (should (= (string-width ln) w))))
    ;; At `eobp' (no trailing newline), `e' invokes `markdown-table-widget-edit'!
    (goto-char (point-max))
    (should (eq (key-binding (kbd "e")) #'markdown-table-widget-edit))
    (call-interactively (key-binding (kbd "e")))
    (should markdown-table-widget--revealed-table)
    (should (equal (buffer-substring-no-properties
                    (line-beginning-position) (line-end-position))
                   "> | 1 | 2 |"))
    (markdown-table-widget-mode -1)))

(ert-deftest mtw-test-kinsoku-opening-brackets-and-cjk-zero-padding ()
  "Opening brackets never orphan at line ends, and 0-padding CJK stays aligned."
  (mtw-test--with-buffer "" #'text-mode
    (let* ((ctx (markdown-table-widget-layout--ctx-create
                 :graphic-p nil :char-px 1 :vbar-px 1 :hbar-px 1 :pad-px 1
                 :cache (make-hash-table :test 'markdown-table-widget-string-props)))
           (wlines (markdown-table-widget-layout--wrap-cell ctx "这是一个「测试」结束" 10)))
      (should-not (cl-some (lambda (l) (string-suffix-p "「" l)) wlines)))
    (let* ((opts (markdown-table-widget-layout-opts-create
                  :graphic-p nil :use-unicode-borders t :wrap-columns t
                  :max-width-fraction 0.1 :cell-padding 0
                  :header-face 'markdown-table-widget-header
                  :border-face 'markdown-table-widget-border))
           (res (markdown-table-widget-layout-render
                 ["A" "B" "C" "D"] (list ["1" "2" "这是一个「测试」" "4"])
                 [left left left left] "" "" opts))
           (lines (append (split-string (markdown-table-widget-rendered-header-string res) "\n")
                          (list (markdown-table-widget-rendered-separator-string res))
                          (cl-mapcan (lambda (r) (split-string r "\n"))
                                     (markdown-table-widget-rendered-row-strings res))))
           (w (string-width (car lines))))
      (dolist (ln lines)
        (should (= (string-width ln) w))))))

(ert-deftest mtw-test-isearch-mode-protection-and-deleted-overlay ()
  "Active `isearch-mode' does not trigger auto-reveal; deleted overlays stay safe."
  (mtw-test--with-buffer "Top\n| A | B |\n|---|---|\n| needle | hay |\n" #'text-mode
    (let ((markdown-table-widget-reveal-on-point t))
      (markdown-table-widget-mode 1)
      (let ((isearch-mode t))
        (search-forward "needle")
        (markdown-table-widget--post-command)
        (should-not markdown-table-widget--revealed-table))
      (let* ((tbl (car markdown-table-widget--tables))
             (ov1 (car (markdown-table-widget--table-row-ovs tbl)))
             (ov2 (cadr (markdown-table-widget--table-row-ovs tbl))))
        (markdown-table-widget--isearch-open-temporary ov1 nil)
        (markdown-table-widget--isearch-open ov2)
        (should (markdown-table-widget--table-revealed-p tbl))
        ;; Calling temporary close on an already-deleted overlay must not signal.
        (markdown-table-widget--isearch-open-temporary ov1 t))
      (markdown-table-widget-mode -1))))

(ert-deftest mtw-test-button-action-property-preserved ()
  "Existing Emacs button `action' and `button-data' properties survive to overlays."
  (mtw-test--with-buffer "| ClickMe |\n|---|\n| row |\n" #'text-mode
    (let ((fn (lambda (_btn) 'clicked)))
      (add-text-properties 3 10
                           (list 'button '(t)
                                 'category 'default-button
                                 'action fn
                                 'button-data "payload"))
      (markdown-table-widget-mode 1)
      (let* ((ov (car (markdown-table-widget--table-row-ovs
                       (car markdown-table-widget--tables))))
             (s (overlay-get ov 'before-string))
             (idx (string-search "ClickMe" s)))
        (should idx)
        (should (eq (get-text-property idx 'action s) fn))
        (should (equal (get-text-property idx 'button-data s) "payload")))
      (markdown-table-widget-mode -1))))

(ert-deftest mtw-test-markdown-ts-live-bare-uri-in-inline-link ()
  "In `markdown-ts-mode', bare-URI buttons on `[Docs](https://x.com)' do not block inline parsing."
  (skip-unless (and mtw-test--has-markdown-ts
                    (treesit-language-available-p 'markdown-inline)))
  (mtw-test--with-buffer
      "| [Docs](https://x.com) | https://bare.org |\n|---|---|\n| 1 | 2 |\n"
      #'markdown-ts-mode
    ;; Simulate `markdown-ts-mode' interactive font-lock slapping a bare-URI
    ;; button onto `https://x.com)' inside the raw `pipe_table_cell'.
    (font-lock-ensure)
    (let ((url-start (save-excursion (search-forward "https://x.com)") (match-beginning 0)))
          (url-end (save-excursion (search-forward "https://x.com)") (match-end 0)))
          (bare-start (save-excursion (search-forward "https://bare.org") (match-beginning 0)))
          (bare-end (save-excursion (search-forward "https://bare.org") (match-end 0))))
      (add-text-properties url-start url-end
                           (list 'button '(t) 'category 'default-button
                                 'help-echo "mailto:https://x.com)"
                                 'face 'markdown-ts-link))
      (add-text-properties bare-start bare-end
                           (list 'button '(t) 'category 'default-button
                                 'help-echo "https://bare.org"
                                 'face 'markdown-ts-link)))
    (markdown-table-widget-mode 1)
    (let* ((ov (car (markdown-table-widget--table-row-ovs
                     (car markdown-table-widget--tables))))
           (s (overlay-get ov 'before-string))
           (docs-i (string-search "Docs" s))
           (bare-i (string-search "https://bare.org" s)))
      ;; `[Docs](https://x.com)' MUST be parsed properly with `markdown-ts-link'
      ;; and clean URL `"https://x.com"' (no trailing `)' or `mailto:').
      (should docs-i)
      (should (memq 'markdown-ts-link (ensure-list (get-text-property docs-i 'face s))))
      (should (equal (get-text-property docs-i 'markdown-table-widget-url s)
                     "https://x.com"))
      (should (equal (get-text-property docs-i 'help-echo s)
                     "https://x.com"))
      ;; Standalone bare URI retains its existing button!
      (should bare-i)
      (should (equal (get-text-property bare-i 'help-echo s)
                     "https://bare.org")))
    ;; With `markdown-ts-hide-markup', `[Docs](https://x.com)' hides URL to `Docs'!
    (markdown-ts-toggle-hide-markup)
    (markdown-table-widget--post-command)
    (let* ((ov (car (markdown-table-widget--table-row-ovs
                     (car markdown-table-widget--tables))))
           (s (overlay-get ov 'before-string)))
      (should-not (string-search "https://x.com" s))
      (should (string-search "Docs" s)))
    (markdown-table-widget-mode -1)))

;;; ---------------------------------------------------------------------------
;;; 6. Regression tests for clean session, cache, typing, <br>, lnum, buttons
;;; ---------------------------------------------------------------------------

(ert-deftest mtw-test-clean-session-without-preloaded-treesit ()
  "Clean `emacs -Q' session without pre-loaded `treesit' renders without error."
  (let* ((pkg-dir (file-name-directory (locate-library "markdown-table-widget")))
         (emacs-bin (expand-file-name invocation-name invocation-directory))
         (code (concat
                "(with-temp-buffer "
                "(setq markdown-table-widget-enable-in-terminal t) "
                "(insert \"| A | B |\\n|---|---|\\n| `x` | **bold**<br>line2 |\\n\") "
                "(markdown-table-widget-mode 1) "
                "(unless (= (length markdown-table-widget--tables) 1) "
                "  (error \"Expected 1 table\")))"))
         (out-buf (generate-new-buffer " *mtw-clean-session*")))
    (unwind-protect
        (let ((rc (call-process emacs-bin nil out-buf nil
                                "-Q" "--batch"
                                "-L" pkg-dir
                                "-l" "markdown-table-widget"
                                "--eval" code)))
          (unless (zerop rc)
            (ert-fail (format "Clean session exited %s:\n%s"
                              rc (with-current-buffer out-buf (buffer-string)))))
          (should (zerop rc)))
      (kill-buffer out-buf))))

(ert-deftest mtw-test-persistent-measure-cache-and-invalidation ()
  "Measurement cache persists across renders and invalidates on display changes."
  (mtw-test--with-buffer "| Alpha | Beta |\n|---|---|\n| 1 | 2 |\n" #'text-mode
    (markdown-table-widget-mode 1)
    (let ((cache1 markdown-table-widget-layout--measure-cache)
          (key1 markdown-table-widget-layout--measure-cache-key))
      (should (hash-table-p cache1))
      (should (> (hash-table-count cache1) 0))
      ;; Put a sentinel value to prove relayout reuses the same cache.
      (puthash "__sentinel__" 999 cache1)
      (markdown-table-widget--render-buffer t t)
      (should (eq markdown-table-widget-layout--measure-cache cache1))
      (should (equal markdown-table-widget-layout--measure-cache-key key1))
      (should (eq (gethash "__sentinel__" cache1) 999))
      ;; Changing `face-remapping-alist' invalidates the cache cleanly.
      (setq-local face-remapping-alist '((default (:height 1.2))))
      (markdown-table-widget--render-buffer t t)
      (should-not (equal markdown-table-widget-layout--measure-cache-key key1))
      (should-not (gethash "__sentinel__"
                           markdown-table-widget-layout--measure-cache))
      ;; Changing `tab-width' also invalidates the cache.
      (let ((key2 markdown-table-widget-layout--measure-cache-key))
        (puthash "__sentinel2__" 777 markdown-table-widget-layout--measure-cache)
        (setq-local tab-width 4)
        (markdown-table-widget--render-buffer t t)
        (should-not (equal markdown-table-widget-layout--measure-cache-key key2))
        (should-not (gethash "__sentinel2__"
                             markdown-table-widget-layout--measure-cache)))
      ;; Explicit `markdown-table-widget-refresh' resets the cache cleanly.
      (puthash "__sentinel3__" 555 markdown-table-widget-layout--measure-cache)
      (markdown-table-widget-refresh)
      (should-not (gethash "__sentinel3__"
                           markdown-table-widget-layout--measure-cache)))
    ;; Turning off mode clears the cache completely.
    (markdown-table-widget-mode -1)
    (should (null markdown-table-widget-layout--measure-cache))
    (should (null markdown-table-widget-layout--measure-cache-key))))

(ert-deftest mtw-test-inline-cross-cell-delimiter-isolation ()
  "Unclosed inline delimiters in one cell never bleed into subsequent cells."
  (skip-unless (and mtw-test--has-markdown-ts
                    (treesit-language-available-p 'markdown-inline)))
  (mtw-test--with-buffer
      (concat "| Col1 | Col2 |\n|---|---|\n"
              "| **unclosed | closed** |\n"
              "| `open | close` |\n"
              "| [link | ](https://x.com) |\n"
              "| **real** | `ok` |\n")
      #'markdown-ts-mode
    (font-lock-ensure)
    (markdown-table-widget-mode 1)
    (let* ((tbl (car markdown-table-widget--tables))
           (ovs (markdown-table-widget--table-row-ovs tbl))
           (r1 (overlay-get (nth 2 ovs) 'before-string))
           (r2 (overlay-get (nth 3 ovs) 'before-string))
           (r3 (overlay-get (nth 4 ovs) 'before-string))
           (r4 (overlay-get (nth 5 ovs) 'before-string)))
      ;; Unclosed delimiters MUST NOT style across cell boundaries.
      (should-not (memq 'markdown-ts-bold
                        (ensure-list (get-text-property
                                      (string-search "unclosed" r1) 'face r1))))
      (should-not (memq 'markdown-ts-code-span
                        (ensure-list (get-text-property
                                      (string-search "open" r2) 'face r2))))
      (should-not (get-text-property (string-search "link" r3)
                                     'markdown-table-widget-url r3))
      ;; Balanced cells afterward still fontify normally.
      (should (memq 'markdown-ts-bold
                    (ensure-list (get-text-property
                                  (string-search "real" r4) 'face r4))))
      (should (memq 'markdown-ts-code-span
                    (ensure-list (get-text-property
                                  (string-search "ok" r4) 'face r4)))))
    (markdown-table-widget-mode -1)))

(ert-deftest mtw-test-performance-1000-row-table ()
  "Rendering a 1000-row mixed CJK/ASCII/code table stays well under 0.5s."
  (let ((rows (list "| :--- | :--- | :--- | ---: |"
                    "| ID | Name | Description | Value |")))
    (dotimes (i 1000)
      (push (format "| %d | 项目-%d | Text with **bold** and `code_%d` 中文测试 | %d |"
                    i i i (* i 10))
            rows))
    (let ((content (string-join (nreverse rows) "\n")))
      (mtw-test--with-buffer content (if mtw-test--has-markdown-ts
                                         #'markdown-ts-mode
                                       #'text-mode)
        (when mtw-test--has-markdown-ts
          (font-lock-ensure))
        (let ((t0 (float-time)))
          (markdown-table-widget-mode 1)
          (let ((elapsed (- (float-time) t0)))
            (should (= (length markdown-table-widget--tables) 1))
            (should (< elapsed 0.5)))
          (markdown-table-widget-mode -1))))))

(ert-deftest mtw-test-typing-new-table-from-scratch ()
  "Typing a new table with `reveal-on-point' nil does not collapse under point."
  ;; Case 1: typing header + delimiter with point at end of delimiter row.
  (mtw-test--with-buffer "Intro\n\n" #'text-mode
    (let ((markdown-table-widget-reveal-on-point nil))
      (markdown-table-widget-mode 1)
      (goto-char (point-max))
      (insert "| A | B |\n|---|---|")
      ;; Idle dirty flush fires while user is still at end of delimiter row.
      (markdown-table-widget--flush-dirty-changes (current-buffer))
      (should (= (length markdown-table-widget--tables) 1))
      (should markdown-table-widget--revealed-table)
      (should (null (mtw-test--all-overlay-lines)))
      ;; User continues typing body row.
      (insert "\n| 1 | 2 |")
      (markdown-table-widget--post-command)
      (should markdown-table-widget--revealed-table)
      ;; User exits table onto a new paragraph -> table renders cleanly!
      (insert "\n\nAfter")
      (markdown-table-widget--post-command)
      (should-not markdown-table-widget--revealed-table)
      (let ((rendered (string-join (mtw-test--all-overlay-lines) "\n")))
        (should (string-search "A" rendered))
        (should (string-search "1" rendered))
        (should (string-search "2" rendered)))
      ;; Edits elsewhere (not containing point) still render immediately.
      (goto-char (point-min))
      (save-excursion
        (goto-char (point-max))
        (insert "\n\n| X | Y |\n|---|---|\n| 9 | 8 |\n"))
      (markdown-table-widget--flush-dirty-changes (current-buffer))
      (should-not markdown-table-widget--revealed-table)
      (should (= (length markdown-table-widget--tables) 2))
      (markdown-table-widget-mode -1)))
  ;; Case 2: user presses RET right after delimiter before idle flush fires.
  (mtw-test--with-buffer "" #'text-mode
    (let ((markdown-table-widget-reveal-on-point nil))
      (markdown-table-widget-mode 1)
      (insert "| H1 | H2 |\n|---|---|\n")
      (markdown-table-widget--flush-dirty-changes (current-buffer))
      (should markdown-table-widget--revealed-table)
      (should (null (mtw-test--all-overlay-lines)))
      (insert "| v1 | v2 |")
      (markdown-table-widget--post-command)
      (should markdown-table-widget--revealed-table)
      ;; `markdown-table-widget-toggle' immediately renders the typed table.
      (markdown-table-widget-toggle)
      (should-not markdown-table-widget--revealed-table)
      (should (string-search "v1" (string-join (mtw-test--all-overlay-lines) "\n")))
      (markdown-table-widget-mode -1))))

(ert-deftest mtw-test-gfm-br-line-breaks ()
  "GFM `<br>' variants break lines outside code spans and flatten in sticky."
  (dolist (mode (if mtw-test--has-markdown-ts
                    (list #'text-mode #'markdown-ts-mode)
                  (list #'text-mode)))
    (mtw-test--with-buffer
        (concat "| Head1<br>Head2 | Code |\n"
                "| --- | --- |\n"
                "| Step 1<br>Step 2 | `<br>` |\n"
                "| Line A<br/>Line B | ``x <br> y`` |\n"
                "| Upper<BR />Case | \\<br> |\n"
                "| Gap<br><br>Here | **B1<br>B2** |\n")
        mode
      (when (eq mode #'markdown-ts-mode)
        (font-lock-ensure))
      (markdown-table-widget-mode 1)
      (let* ((tbl (car markdown-table-widget--tables))
             (ovs (markdown-table-widget--table-row-ovs tbl))
             (all-lines (mtw-test--all-overlay-lines))
             (expected-w (string-width (car all-lines)))
             (r0 (split-string (overlay-get (nth 2 ovs) 'before-string) "\n"))
             (r1 (split-string (overlay-get (nth 3 ovs) 'before-string) "\n"))
             (r2 (split-string (overlay-get (nth 4 ovs) 'before-string) "\n"))
             (r3 (split-string (overlay-get (nth 5 ovs) 'before-string) "\n"))
             (sticky (markdown-table-widget--table-sticky-header tbl)))
        ;; Every rendered line has exact uniform visual width.
        (dolist (ln all-lines)
          (should (= (string-width ln) expected-w)))
        ;; `<br>' breaks into 2 lines; `` `<br>` `` in code span stays literal.
        (should (= (length r0) 2))
        (should (string-search "Step 1" (nth 0 r0)))
        (should (string-search "Step 2" (nth 1 r0)))
        (should (string-search "<br>" (nth 0 r0)))
        ;; `<br/>' breaks into 2 lines; double-backtick code span stays literal.
        (should (= (length r1) 2))
        (should (string-search "Line A" (nth 0 r1)))
        (should (string-search "Line B" (nth 1 r1)))
        (should (string-search "<br>" (nth 0 r1)))
        ;; `<BR />' breaks into 2 lines; escaped `\<br>' stays literal.
        (should (= (length r2) 2))
        (should (string-search "Upper" (nth 0 r2)))
        (should (string-search "Case" (nth 1 r2)))
        (should (string-search "<br>" (nth 0 r2)))
        ;; Consecutive `<br><br>' creates 3 data lines (+ 1 bottom border = 4),
        ;; with a blank middle line in col 0 and bold preserved across lines.
        (should (= (length r3) 4))
        (should (string-search "Gap" (nth 0 r3)))
        (should-not (string-search "Gap" (nth 1 r3)))
        (should-not (string-search "Here" (nth 1 r3)))
        (should (string-search "Here" (nth 2 r3)))
        (should (string-search "B1" (nth 0 r3)))
        (should (string-search "B2" (nth 1 r3)))
        ;; Sticky header flattens `\n' to `" "' on a single line and matches width.
        (should-not (string-search "\n" sticky))
        (should (= (string-width sticky) expected-w))
        (should (string-search "Hea" sticky)))
      (markdown-table-widget-mode -1))
    ;; When column is wide enough for the flattened header, full `"H1 H2"' shows.
    (mtw-test--with-buffer
        "| Head1<br>Head2 | Val |\n|---|---|\n| Wider data cell | 1 |\n"
        mode
      (when (eq mode #'markdown-ts-mode)
        (font-lock-ensure))
      (markdown-table-widget-mode 1)
      (let ((sticky (markdown-table-widget--table-sticky-header
                     (car markdown-table-widget--tables))))
        (should-not (string-search "\n" sticky))
        (should (string-search "Head1 Head2" sticky)))
      (markdown-table-widget-mode -1))))

(ert-deftest mtw-test-gfm-br-natural-width-disabled-code-face-and-nowrap ()
  "Verify `<br>' max-line width (GUI & tty), code-face guard, toggle, and nowrap."
  ;; Natural column width must be max across `\n'-separated lines (not sum!).
  (mtw-test--with-buffer "" #'text-mode
    (dolist (graphic '(nil t))
      (let* ((opts (markdown-table-widget-layout-opts-create
                    :graphic-p graphic
                    :use-unicode-borders t
                    :wrap-columns t
                    :max-width-fraction 1.0
                    :cell-padding 1
                    :header-face 'markdown-table-widget-header
                    :border-face 'markdown-table-widget-border))
             (res-multi (markdown-table-widget-layout-render
                         ["H"] (list ["Short1\nShort2"]) [left] "" "" opts))
             (res-single (markdown-table-widget-layout-render
                          ["H"] (list ["Short1"]) [left] "" "" opts)))
        (should (= (aref (markdown-table-widget-rendered-col-widths res-multi) 0)
                   (aref (markdown-table-widget-rendered-col-widths res-single) 0))))))
  ;; `markdown-table-widget-render-br' nil keeps `<br>' literal.
  (mtw-test--with-buffer "| A |\n|---|\n| One<br>Two |\n" #'text-mode
    (let ((markdown-table-widget-render-br nil))
      (markdown-table-widget-mode 1)
      (let ((rendered (string-join (mtw-test--all-overlay-lines) "\n")))
        (should (string-search "One<br>Two" rendered)))
      (markdown-table-widget-mode -1)))
  ;; `wrap-columns' nil still breaks `<br>' cleanly without breaking borders.
  (mtw-test--with-buffer "| A | B |\n|---|---|\n| L1<br>L2 | ok |\n" #'text-mode
    (let ((markdown-table-widget-wrap-columns nil))
      (markdown-table-widget-mode 1)
      (let* ((lines (mtw-test--all-overlay-lines))
             (w (string-width (car lines))))
        (dolist (ln lines)
          (should (= (string-width ln) w)))
        (should (cl-some (lambda (l) (string-search "L1" l)) lines))
        (should (cl-some (lambda (l) (string-search "L2" l)) lines)))
      (markdown-table-widget-mode -1)))
  ;; Hidden-backtick code span (`markdown-code-face' without backticks) keeps `<br>'.
  (mtw-test--with-buffer "| <br> |\n|---|\n| plain |\n" #'text-mode
    (put-text-property 3 7 'face 'markdown-code-face)
    (markdown-table-widget-mode 1)
    (let ((rendered (string-join (mtw-test--all-overlay-lines) "\n")))
      (should (string-search "<br>" rendered)))
    (markdown-table-widget-mode -1)))

(ert-deftest mtw-test-display-line-numbers-width-and-relayout ()
  "`display-line-numbers-mode' reduces available width and triggers relayout."
  (let ((buf (generate-new-buffer " *mtw-lnum-test*")))
    (unwind-protect
        (with-current-buffer buf
          (let ((markdown-table-widget-enable-in-terminal t)
                (markdown-table-widget-relayout-delay 0))
            (insert "| Col1 | Description |\n|---|---|\n")
            (insert (format "| 1 | %s |\n" (make-string 100 ?x)))
            (dotimes (i 120)
              (insert (format "Line %d\n" i)))
            (goto-char (point-min))
            (text-mode)
            (set-window-buffer (selected-window) buf)
            (let* ((win (selected-window))
                   (avail-off (markdown-table-widget-layout-available-width
                               win nil 1.0))
                   (key-off (markdown-table-widget--layout-key win)))
              (markdown-table-widget-mode 1)
              (let ((w-off (string-width (car (mtw-test--all-overlay-lines)))))
                ;; Enable `display-line-numbers-mode' and verify width + key.
                (display-line-numbers-mode 1)
                (let* ((lnum-w (markdown-table-widget-layout-line-number-width
                                win nil))
                       (avail-on (markdown-table-widget-layout-available-width
                                  win nil 1.0))
                       (key-on (markdown-table-widget--layout-key win)))
                  (should (> lnum-w 0))
                  (should (= avail-on (- avail-off lnum-w)))
                  (should-not (equal key-off key-on))
                  ;; `post-command' detects display-state change and re-lays out.
                  (markdown-table-widget--post-command)
                  (let ((w-on (string-width (car (mtw-test--all-overlay-lines)))))
                    (should (< w-on w-off))
                    (should (<= w-on (- (window-body-width win) lnum-w))))))
              (markdown-table-widget-mode -1))))
      (kill-buffer buf))))

(ert-deftest mtw-test-native-button-click-in-before-string ()
  "Copied Emacs text buttons activate via `mouse-1' inside `before-string'."
  (let ((buf (generate-new-buffer " *mtw-btn-click*")))
    (unwind-protect
        (with-current-buffer buf
          (let ((markdown-table-widget-enable-in-terminal t)
                (results nil)
                (browsed nil)
                (opened-file nil))
            (insert "| DataBtn | LabelBtn | MouseBtn | UrlBtn | TipBtn |\n"
                    "|---|---|---|---|---|\n"
                    "| a | b | c | d | e |\n")
            (text-mode)
            (set-window-buffer (selected-window) buf)
            ;; 1. Button with `action' + `button-data'.
            (goto-char (point-min))
            (search-forward "DataBtn")
            (make-text-button (match-beginning 0) (match-end 0)
                              'action (lambda (d) (push (cons 'data d) results))
                              'button-data "payload-42")
            ;; 2. Button with `action' inspecting the live buffer button.
            (search-forward "LabelBtn")
            (make-text-button (match-beginning 0) (match-end 0)
                              'action (lambda (btn)
                                        (push (cons 'label (button-label btn))
                                              results)))
            ;; 3. Button with `mouse-action' overriding `action'.
            (search-forward "MouseBtn")
            (make-text-button (match-beginning 0) (match-end 0)
                              'action (lambda (_) (push 'wrong results))
                              'mouse-action (lambda (_) (push 'mouse-ok results)))
            ;; 4. Default button (`action' = `ignore') with URL `help-echo'.
            (search-forward "UrlBtn")
            (make-text-button (match-beginning 0) (match-end 0)
                              'help-echo "https://example.org/docs")
            ;; 5. Default button with non-URL tooltip `help-echo' (must not open file).
            (search-forward "TipBtn")
            (make-text-button (match-beginning 0) (match-end 0)
                              'help-echo "Just a plain tooltip")
            (markdown-table-widget-mode 1)
            (let* ((ov (car (markdown-table-widget--table-row-ovs
                             (car markdown-table-widget--tables))))
                   (bstr (overlay-get ov 'before-string))
                   (click-word
                    (lambda (word)
                      (let* ((idx (string-search word bstr))
                             (km (get-text-property idx 'keymap bstr))
                             (cmd (and km (lookup-key km [mouse-1])))
                             (ev (list 'mouse-1
                                       (list (selected-window) 1 '(0 . 0) 0
                                             (cons bstr idx) 1))))
                        (should idx)
                        (should (commandp cmd))
                        (funcall cmd ev)))))
              (cl-letf (((symbol-function 'browse-url)
                         (lambda (u &rest _) (push u browsed)))
                        ((symbol-function 'find-file)
                         (lambda (f &rest _) (push f opened-file))))
                (funcall click-word "DataBtn")
                (funcall click-word "LabelBtn")
                (funcall click-word "MouseBtn")
                (funcall click-word "UrlBtn")
                (funcall click-word "TipBtn"))
              (should (member '(data . "payload-42") results))
              (should (member '(label . "LabelBtn") results))
              (should (member 'mouse-ok results))
              (should-not (member 'wrong results))
              (should (equal browsed '("https://example.org/docs")))
              (should (null opened-file)))
            (markdown-table-widget-mode -1)))
      (kill-buffer buf)))
  ;; Also verify `markdown-ts-mode' bare-URI button created by `markdown-ts--make-link-button'.
  (when (and mtw-test--has-markdown-ts
             (fboundp 'markdown-ts--make-link-button))
    (let ((buf (generate-new-buffer " *mtw-ts-btn-click*")))
      (unwind-protect
          (with-current-buffer buf
            (let ((markdown-table-widget-enable-in-terminal t)
                  (browsed nil))
              (insert "| https://bare.example.org |\n|---|\n| 1 |\n")
              (markdown-ts-mode)
              (font-lock-ensure)
              (set-window-buffer (selected-window) buf)
              (goto-char (point-min))
              (search-forward "https://bare.example.org")
              (markdown-ts--make-link-button (match-beginning 0) (match-end 0)
                                             "https://bare.example.org")
              (markdown-table-widget-mode 1)
              (let* ((ov (car (markdown-table-widget--table-row-ovs
                               (car markdown-table-widget--tables))))
                     (bstr (overlay-get ov 'before-string))
                     (idx (string-search "https://bare.example.org" bstr))
                     (km (get-text-property idx 'keymap bstr))
                     (cmd (and km (lookup-key km [mouse-1])))
                     (ev (list 'mouse-1
                               (list (selected-window) 1 '(0 . 0) 0
                                     (cons bstr idx) 1))))
                (should idx)
                (should (eq cmd #'markdown-table-widget-parse--activate-button))
                (cl-letf (((symbol-function 'browse-url)
                           (lambda (u &rest _) (push u browsed))))
                  (funcall cmd ev))
                (should (equal browsed '("https://bare.example.org"))))
              (markdown-table-widget-mode -1)))
        (kill-buffer buf)))))

(ert-deftest mtw-test-button-click-after-edits-above-and-in-sticky-header ()
  "Button clicks stay accurate after edits above table, in sticky header, and via overlays."
  ;; 1. Text button + overlay button in row and sticky header after far-above edits.
  (let ((buf (generate-new-buffer " *mtw-btn-shift*")))
    (unwind-protect
        (with-current-buffer buf
          (let ((markdown-table-widget-enable-in-terminal t)
                (markdown-table-widget-sticky-header t)
                (got nil))
            (define-button-type 'mtw-test-custom-ov-btn
              'action (lambda (btn)
                        (push (list 'ov (button-get btn 'mtw-secret)) got)))
            (insert "Top\n"
                    (apply #'concat (make-list 10 "filler\n"))
                    "| StickyBtn | OvBtn |\n|---|---|\n")
            (dotimes (i 20)
              (insert (format "| row-%d | val-%d |\n" i i)))
            (text-mode)
            (set-window-buffer (selected-window) buf)
            (goto-char (point-min))
            (search-forward "StickyBtn")
            (make-text-button (match-beginning 0) (match-end 0)
                              'action (lambda (btn)
                                        (push (list 'txt (button-label btn)) got)))
            (search-forward "OvBtn")
            (make-button (match-beginning 0) (match-end 0)
                         :type 'mtw-test-custom-ov-btn
                         'mtw-secret "SECRET-PAYLOAD")
            (markdown-table-widget-mode 1)
            ;; Insert lines FAR above the table (table itself is NOT re-rendered).
            (save-excursion
              (goto-char (point-min))
              (insert "Inserted 1\nInserted 2\nInserted 3\nInserted 4\nInserted 5\n"))
            (markdown-table-widget--flush-dirty-changes buf)
            ;; Click both buttons in the shifted row overlay.
            (let* ((tbl (car markdown-table-widget--tables))
                   (ov (car (markdown-table-widget--table-row-ovs tbl)))
                   (bstr (overlay-get ov 'before-string)))
              (dolist (word '("StickyBtn" "OvBtn"))
                (let* ((idx (string-search word bstr))
                       (km (get-text-property idx 'keymap bstr))
                       (cmd (lookup-key km [mouse-1]))
                       (ev (list 'mouse-1
                                 (list (selected-window) (overlay-start ov)
                                       '(0 . 0) 0 (cons bstr idx)
                                       (overlay-start ov)))))
                  (funcall cmd ev)))
              (should (member '(txt "StickyBtn") got))
              (should (member '(ov "SECRET-PAYLOAD") got))
              ;; Activate sticky header by scrolling past the table header and
              ;; click StickyBtn inside `header-line' (where `posn-point' is nil).
              (setq got nil)
              (goto-char (marker-position (markdown-table-widget--table-start-marker tbl)))
              (forward-line 5)
              (set-window-start (selected-window) (line-beginning-position) t)
              (markdown-table-widget--update-sticky-header (selected-window))
              (let* ((sticky (window-parameter
                              (selected-window)
                              'markdown-table-widget-sticky-header))
                     (idx (string-search "StickyBtn" sticky))
                     (km (get-text-property idx 'keymap sticky))
                     (cmd (lookup-key km [header-line mouse-1]))
                     (ev (list 'mouse-1
                               (list (selected-window) 'header-line '(0 . 0) 0
                                     (cons sticky idx) nil))))
                (funcall cmd ev)
                (should (equal got '((txt "StickyBtn")))))
              ;; Area-button fallback when no live buffer button exists.
              (setq got nil)
              (set-window-parameter (selected-window)
                                    'markdown-table-widget-sticky-start nil)
              (let* ((sticky (window-parameter
                              (selected-window)
                              'markdown-table-widget-sticky-header))
                     (idx (string-search "StickyBtn" sticky))
                     (km (get-text-property idx 'keymap sticky))
                     (cmd (lookup-key km [header-line mouse-1]))
                     (ev (list 'mouse-1
                               (list (selected-window) 'header-line '(0 . 0) 0
                                     (cons sticky idx) nil))))
                (funcall cmd ev)
                (should (equal got '((txt "StickyBtn"))))))
            (markdown-table-widget-mode -1)))
      (kill-buffer buf))))

(ert-deftest mtw-test-gfm-br-html-attrs-comments-and-invisible-markup ()
  "Fallback `<br>' handling preserves HTML attrs/comments and invisible markup guards."
  ;; HTML tag attributes, comments, and non-HTML `<' comparisons.
  (should (equal (markdown-table-widget-parse--replace-br
                  "<a title=\"<br>\">L1<br>L2</a>")
                 "<a title=\"<br>\">L1\nL2</a>"))
  (should (equal (markdown-table-widget-parse--replace-br
                  "<span data-x='<br/>'>hi</span>")
                 "<span data-x='<br/>'>hi</span>"))
  (should (equal (markdown-table-widget-parse--replace-br
                  "<!-- <br> --> and a<br>b")
                 "<!-- <br> --> and a\nb"))
  (should (equal (markdown-table-widget-parse--replace-br
                  "a < b <br> c")
                 "a < b \n c"))
  (should (equal (markdown-table-widget-parse--replace-br
                  "a<b<br>c>d")
                 "a<b\nc>d"))
  ;; Hidden escape backslash in `\<br>' keeps `<br>' literal.
  (mtw-test--with-buffer "| \\<br> |\n|---|\n| 1 |\n" #'text-mode
    (add-to-invisibility-spec 'markdown-markup)
    (put-text-property 3 4 'invisible 'markdown-markup)
    (let* ((tbl (car (markdown-table-widget-parse-tables)))
           (ext (markdown-table-widget-parse-extract-table
                 tbl markdown-table-widget-cell-properties t t t)))
      (should (equal (substring-no-properties (aref (car ext) 0)) "<br>"))))
  ;; Hidden backticks in `` `<br>` `` (e.g. `markdown-ts-appear') keep `<br>' literal.
  (mtw-test--with-buffer "| `<br>` |\n|---|\n| 1 |\n" #'text-mode
    (add-to-invisibility-spec 'appear-hide)
    (overlay-put (make-overlay 3 4) 'invisible 'appear-hide)
    (overlay-put (make-overlay 8 9) 'invisible 'appear-hide)
    (overlay-put (make-overlay 4 8) 'face 'fixed-pitch)
    (let* ((tbl (car (markdown-table-widget-parse-tables)))
           (ext (markdown-table-widget-parse-extract-table
                 tbl markdown-table-widget-cell-properties t t t)))
      (should (equal (substring-no-properties (aref (car ext) 0)) "<br>"))))
  ;; Active-invisible `<br>' inside hidden link URL does not create a blank line.
  (mtw-test--with-buffer "| [docs](https://x.com/<br>) |\n|---|\n| 1 |\n" #'text-mode
    (add-to-invisibility-spec 'markdown-markup)
    (put-text-property 3 4 'invisible 'markdown-markup)
    (put-text-property 8 29 'invisible 'markdown-markup)
    (let* ((tbl (car (markdown-table-widget-parse-tables)))
           (ext (markdown-table-widget-parse-extract-table
                 tbl markdown-table-widget-cell-properties t t t)))
      (should (equal (substring-no-properties (aref (car ext) 0)) "docs"))))
  ;; Sticky header trims leading/trailing `<br>' and collapses consecutive `<br><br>'.
  (mtw-test--with-buffer "| <br>Title<br> | A<br><br>B |\n|---|---|\n| x | 123456 |\n"
      #'text-mode
    (markdown-table-widget-mode 1)
    (let ((sticky (markdown-table-widget--table-sticky-header
                   (car markdown-table-widget--tables))))
      (should-not (string-search "\n" sticky))
      (should (string-search "Title" sticky))
      (should-not (string-search "..." sticky))
      (should (string-search "A B" sticky))
      (should-not (string-search "A  B" sticky)))
    (markdown-table-widget-mode -1)))

(ert-deftest mtw-test-typing-new-table-blockquote-list-borderless-and-adjacent-blank ()
  "Blockquote/list/borderless typing stays revealed; adjacent blank line keeps existing rendered."
  (dolist (mode (if mtw-test--has-markdown-ts
                    (list #'text-mode #'markdown-ts-mode)
                  (list #'text-mode)))
    ;; Blockquote table with `\n> ' already typed before flush.
    (mtw-test--with-buffer "" mode
      (let ((markdown-table-widget-reveal-on-point nil))
        (markdown-table-widget-mode 1)
        (insert "> | A | B |\n> |---|---|\n> ")
        (markdown-table-widget--flush-dirty-changes (current-buffer))
        (should markdown-table-widget--revealed-table)
        (should (null (mtw-test--all-overlay-lines)))
        (markdown-table-widget-mode -1)))
    ;; Indented list table with `\n  ' (electric indent) before flush.
    (mtw-test--with-buffer "" mode
      (let ((markdown-table-widget-reveal-on-point nil))
        (markdown-table-widget-mode 1)
        (insert "- item\n\n  | A | B |\n  |---|---|\n  ")
        (markdown-table-widget--flush-dirty-changes (current-buffer))
        (should markdown-table-widget--revealed-table)
        (should (null (mtw-test--all-overlay-lines)))
        (markdown-table-widget-mode -1))))
  ;; Borderless table with partial first cell typed before flush.
  (mtw-test--with-buffer "" #'text-mode
    (let ((markdown-table-widget-reveal-on-point nil))
      (markdown-table-widget-mode 1)
      (insert "A | B\n---|---\nfoo")
      (markdown-table-widget--flush-dirty-changes (current-buffer))
      (should markdown-table-widget--revealed-table)
      (should (null (mtw-test--all-overlay-lines)))
      (markdown-table-widget-mode -1)))
  ;; Opening a blank line below an ALREADY-RENDERED table must NOT reveal it.
  (mtw-test--with-buffer "| A | B |\n|---|---|\n| 1 | 2 |\nAfter\n" #'text-mode
    (let ((markdown-table-widget-reveal-on-point nil))
      (markdown-table-widget-mode 1)
      (goto-char (point-max))
      (forward-line -1)
      (beginning-of-line)
      (insert "\n")
      (backward-char 1)
      (markdown-table-widget--flush-dirty-changes (current-buffer))
      (should-not markdown-table-widget--revealed-table)
      (should (mtw-test--all-overlay-lines))
      (markdown-table-widget-mode -1))))

(ert-deftest mtw-test-display-line-numbers-scroll-digit-growth-and-buffer-isolation ()
  "Scrolling across digit widths relayouts; undisplayed buffers do not inherit gutter."
  (let ((buf (generate-new-buffer " *mtw-lnum-scroll*")))
    (unwind-protect
        (with-current-buffer buf
          (let ((markdown-table-widget-enable-in-terminal t)
                (markdown-table-widget-relayout-delay 0))
            (dotimes (i 1050)
              (insert (format "Line %d\n" (1+ i))))
            (insert "| Col1 | Description |\n|---|---|\n")
            (insert (format "| 1 | %s |\n" (make-string 100 ?x)))
            (goto-char (point-min))
            (text-mode)
            (set-window-buffer (selected-window) buf)
            (display-line-numbers-mode 1)
            (markdown-table-widget-mode 1)
            (let* ((win (selected-window))
                   (w-top (markdown-table-widget-layout-line-number-width win nil buf)))
              ;; Scroll window down to line 1050 (gutter widens from 4 -> 6 cols).
              (goto-char (point-max))
              (forward-line -5)
              (set-window-start win (line-beginning-position) t)
              (let ((w-bot (markdown-table-widget-layout-line-number-width win nil buf)))
                (should (> w-bot w-top))
                (markdown-table-widget--window-scroll win (window-start win))
                (let ((tbl-w (string-width (car (mtw-test--all-overlay-lines)))))
                  (should (<= tbl-w (- (window-body-width win) w-bot)))))
              ;; An undisplayed temp buffer with `display-line-numbers' nil MUST
              ;; NOT borrow `buf''s line-number gutter from `(selected-window)'.
              (with-temp-buffer
                (should (= (markdown-table-widget-layout-line-number-width
                            win nil (current-buffer))
                           0))))
            (markdown-table-widget-mode -1)))
      (kill-buffer buf))))

(ert-deftest mtw-test-no-treesit-and-missing-inline-grammar-fallback ()
  "Rendering succeeds cleanly when tree-sitter or `markdown-inline' is absent."
  (let ((markdown-table-widget-parse--inline-ts-cache nil))
    (cl-letf (((symbol-function 'treesit-available-p) (lambda () nil)))
      (mtw-test--with-buffer "| A | B |\n|---|---|\n| **x**<br>y | `<br>` |\n"
          #'text-mode
        (markdown-table-widget-mode 1)
        (should (= (length markdown-table-widget--tables) 1))
        (let ((lines (mtw-test--all-overlay-lines)))
          (should (cl-some (lambda (l) (string-search "**x**" l)) lines))
          (should (cl-some (lambda (l) (string-search "`<br>`" l)) lines))
          (should (cl-some (lambda (l) (string-search "│ y" l)) lines)))
        (markdown-table-widget-mode -1))))
  (let ((markdown-table-widget-parse--inline-ts-cache nil))
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (lang &rest _) (eq lang 'markdown))))
      (mtw-test--with-buffer "| A | B |\n|---|---|\n| L1<br>L2 | `<br>` |\n"
          #'text-mode
        (markdown-table-widget-mode 1)
        (should (= (length markdown-table-widget--tables) 1))
        (let ((lines (mtw-test--all-overlay-lines)))
          (should (cl-some (lambda (l) (string-search "L1" l)) lines))
          (should (cl-some (lambda (l) (string-search "L2" l)) lines))
          (should (cl-some (lambda (l) (string-search "`<br>`" l)) lines)))
        (markdown-table-widget-mode -1)))))

(ert-deftest mtw-test-vertical-navigation-left-cursor-and-no-trapping ()
  "Vertical motion lands on separator, pins cursor left, and never gets trapped."
  (mtw-test--with-buffer
      (concat "Above\n"
              "| A | B |\n"
              "|---|---|\n"
              "| 1 | 2 |\n"
              "| 3 | 4 |\n"
              "Below\n")
      #'text-mode
    (markdown-table-widget-mode 1)
    (let* ((tbl (car markdown-table-widget--tables))
           (ovs (markdown-table-widget--table-row-ovs tbl))
           (h-beg (overlay-start (nth 0 ovs)))
           (sep-beg (overlay-start (nth 1 ovs)))
           (r1-beg (overlay-start (nth 2 ovs)))
           (r2-beg (overlay-start (nth 3 ovs)))
           (r2-end (overlay-end (nth 3 ovs)))
           (below-beg r2-end))
      (should (= (length ovs) 4))
      ;; Every rendered row overlay (including separator) pins cursor to col 0
      ;; and spans `[bol, next-bol)' with its own distinct `display' string.
      (dolist (ov ovs)
        (let ((bs (overlay-get ov 'before-string)))
          (should (stringp bs))
          (should (eq (get-text-property 0 'cursor bs) t))
          (should (equal (overlay-get ov 'display) "\n"))))
      ;; Keymap remaps `next-line' and `previous-line' on rendered rows.
      (goto-char r2-beg)
      (should (eq (key-binding [remap previous-line])
                  #'markdown-table-widget-previous-line))
      (should (eq (key-binding [remap next-line])
                  #'markdown-table-widget-next-line))
      ;; `Below' is strictly outside the table (`table-at-pos' must return nil).
      (should-not (markdown-table-widget--table-at-pos below-beg))
      ;; Stepping UP from row 2 -> row 1 -> separator -> header -> Above.
      (markdown-table-widget-previous-line 1)
      (should (= (point) r1-beg))
      (markdown-table-widget-previous-line 1)
      (should (= (point) sep-beg))
      (markdown-table-widget-previous-line 1)
      (should (= (point) h-beg))
      (markdown-table-widget-previous-line 1)
      (should (= (point) (point-min)))
      ;; Stepping DOWN with prefix arg from header -> row 2 -> Below.
      (goto-char h-beg)
      (markdown-table-widget-next-line 3)
      (should (= (point) r2-beg))
      (markdown-table-widget-next-line 1)
      (should (= (point) below-beg))
      ;; Pressing `e' while on the separator lands directly on `|---|---|'.
      (goto-char sep-beg)
      (markdown-table-widget-edit)
      (should (= (point) sep-beg))
      (should (= (line-number-at-pos) 3))
      ;; Leave table to re-render and continue motion checks.
      (goto-char below-beg)
      (markdown-table-widget--post-command)
      (setq tbl (car markdown-table-widget--tables)
            ovs (markdown-table-widget--table-row-ovs tbl))
      ;; Simulate entering from Above where `vertical-motion' skips header to `sep-beg':
      ;; `post-command' must land cleanly on `h-beg' (row 0 / header).
      (goto-char (point-min))
      (markdown-table-widget--pre-command)
      (goto-char sep-beg)
      (let ((this-command 'next-line)
            (last-prefix-arg nil))
        (markdown-table-widget--post-command))
      (should (= (point) h-beg))
      ;; Simulate entering from Below and landing inside row 2: snaps to `r2-beg'.
      (goto-char below-beg)
      (markdown-table-widget--pre-command)
      (goto-char (1- r2-end))
      (let ((this-command 'previous-line))
        (markdown-table-widget--post-command))
      (should (= (point) r2-beg))
      ;; Simulate non-remapped vertical motion (Evil `k'/`j') on rendered rows:
      ;; advances cleanly 1 row at a time.
      (goto-char r2-beg)
      (markdown-table-widget--pre-command)
      (let ((this-command 'evil-previous-line))
        (markdown-table-widget--post-command))
      (should (= (point) r1-beg))
      (goto-char h-beg)
      (markdown-table-widget--pre-command)
      (goto-char r1-beg)
      (let ((this-command 'evil-next-line))
        (markdown-table-widget--post-command))
      (should (= (point) sep-beg)))
    (markdown-table-widget-mode -1))
  ;; EOF table without trailing newline and table at `point-min'.
  (mtw-test--with-buffer "| A | B |\n|---|---|\n| 1 | 2 |" #'text-mode
    (markdown-table-widget-mode 1)
    (let* ((tbl (car markdown-table-widget--tables))
           (ovs (markdown-table-widget--table-row-ovs tbl))
           (h-beg (overlay-start (nth 0 ovs)))
           (sep-beg (overlay-start (nth 1 ovs)))
           (r1-beg (overlay-start (nth 2 ovs))))
      (should (equal (overlay-get (nth 2 ovs) 'display) " "))
      (goto-char h-beg)
      (should-error (markdown-table-widget-previous-line 1)
                    :type 'beginning-of-buffer)
      (should (= (point) h-beg))
      (markdown-table-widget-next-line 1)
      (should (= (point) sep-beg))
      (markdown-table-widget-next-line 1)
      (should (= (point) r1-beg))
      (should-error (markdown-table-widget-next-line 1)
                    :type 'end-of-buffer)
      (should (= (point) r1-beg)))
    (markdown-table-widget-mode -1)))

;;; ---------------------------------------------------------------------------
;;; 7. Row-level reveal, edit-scope, reveal-on-point, and overlay priority
;;; ---------------------------------------------------------------------------

(defun mtw-test--covered-row-indices (tbl)
  "Return indices of row overlays in TBL that are currently displaying widgets."
  (let ((ovs (markdown-table-widget--table-row-ovs tbl))
        (idx 0)
        (out nil))
    (dolist (ov ovs)
      (when (and (overlay-buffer ov)
                 (overlay-get ov 'display)
                 (overlay-get ov 'before-string))
        (push idx out))
      (setq idx (1+ idx)))
    (nreverse out)))

(ert-deftest mtw-test-edit-scope-and-prefix-arg ()
  "Verify `markdown-table-widget-edit-scope' (`table'/`row') and `C-u e'."
  (let ((src "Before\n| A | B |\n|---|---|\n| 1 | 2 |\n| 3 | 4 |\nAfter\n"))
    ;; 1. Default `edit-scope' is `table': `e' -> full table, `C-u e' -> row.
    (mtw-test--with-buffer src #'text-mode
      (should (eq markdown-table-widget-edit-scope 'table))
      (markdown-table-widget-mode 1)
      (goto-char (point-min))
      (forward-line 3) ; `| 1 | 2 |' (row index 2)
      ;; `C-u e' enters row-edit mode: only row 2 uncovered, others covered!
      (markdown-table-widget-edit '(4))
      (let ((tbl (car markdown-table-widget--tables)))
        (should-not markdown-table-widget--revealed-table)
        (should (eq markdown-table-widget--row-edit-table tbl))
        (should (markdown-table-widget--table-row-edit-p tbl))
        (should-not (markdown-table-widget--table-revealed-p tbl))
        (should (equal (mtw-test--covered-row-indices tbl) '(0 1 3)))
        ;; Keymap disabled so typing `e' inserts normally.
        (should (eq (key-binding (kbd "e")) #'self-insert-command))
        ;; Upgrading row-edit -> full table via `markdown-table-widget-edit' (no arg).
        (markdown-table-widget-edit)
        (should (eq markdown-table-widget--revealed-table tbl))
        (should-not markdown-table-widget--row-edit-table)
        (should (markdown-table-widget--table-revealed-p tbl))
        (should-not (markdown-table-widget--table-row-edit-p tbl))
        ;; Downgrading full table -> row-edit via `C-u'.
        (markdown-table-widget-edit '(4))
        (should-not markdown-table-widget--revealed-table)
        (should markdown-table-widget--row-edit-table)
        (should (equal (mtw-test--covered-row-indices
                        markdown-table-widget--row-edit-table)
                       '(0 1 3))))
      (markdown-table-widget-mode -1))
    ;; 2. `edit-scope' = `row': `e' -> row-edit, `C-u e' -> full table.
    (mtw-test--with-buffer src #'text-mode
      (let ((markdown-table-widget-edit-scope 'row))
        (markdown-table-widget-mode 1)
        (goto-char (point-min))
        (forward-line 2) ; delimiter row (index 1)
        (markdown-table-widget-edit)
        (let ((tbl (car markdown-table-widget--tables)))
          (should (eq markdown-table-widget--row-edit-table tbl))
          (should (equal (mtw-test--covered-row-indices tbl) '(0 2 3)))
          (should (eq (key-binding (kbd "e")) #'self-insert-command)))
        ;; Leave table -> exits row-edit and restores widget keymap.
        (goto-char (point-min))
        (markdown-table-widget--post-command)
        (should-not markdown-table-widget--row-edit-table)
        (let ((tbl (car markdown-table-widget--tables)))
          (should (equal (mtw-test--covered-row-indices tbl) '(0 1 2 3))))
        ;; Re-enter on row 3 and press `C-u e' -> full table!
        (goto-char (point-min))
        (forward-line 4)
        (should (eq (key-binding (kbd "e")) #'markdown-table-widget-edit))
        (markdown-table-widget-edit '(4))
        (should markdown-table-widget--revealed-table)
        (should-not markdown-table-widget--row-edit-table)
        (markdown-table-widget-mode -1))))
  ;; 3. EOF table without trailing newline: `e' in `row' mode at `eobp'.
  (mtw-test--with-buffer "| A | B |\n|---|---|\n| 1 | 2 |" #'text-mode
    (let ((markdown-table-widget-edit-scope 'row))
      (markdown-table-widget-mode 1)
      (goto-char (point-max))
      (should (eq (key-binding (kbd "e")) #'markdown-table-widget-edit))
      (call-interactively (key-binding (kbd "e")))
      (should markdown-table-widget--row-edit-table)
      (should (equal (mtw-test--covered-row-indices
                      markdown-table-widget--row-edit-table)
                     '(0 1)))
      ;; Snapped to row bol, and moving back to `eobp' lets `e' self-insert!
      (should (bolp))
      (goto-char (point-max))
      (should (eq (key-binding (kbd "e")) #'self-insert-command))
      (markdown-table-widget-mode -1))))

(ert-deftest mtw-test-row-edit-o1-switching-and-dirty-reconcile ()
  "Unmodified row switching is O(1) (0 parses/layouts); edits reconcile on leave."
  (mtw-test--with-buffer
      "Before\n| A | B |\n|---|---|\n| 1 | 2 |\n| 3 | 4 |\n| 5 | 6 |\nAfter\n"
      #'text-mode
    (let ((markdown-table-widget-edit-scope 'row)
          (parse-calls 0)
          (layout-calls 0))
      (markdown-table-widget-mode 1)
      (let* ((orig-parse (symbol-function 'markdown-table-widget-parse-tables))
             (orig-layout (symbol-function 'markdown-table-widget-layout-render))
             (tbl (car markdown-table-widget--tables))
             (ovs (markdown-table-widget--table-row-ovs tbl))
             (orig-befores (mapcar (lambda (ov) (overlay-get ov 'before-string)) ovs))
             (orig-disps (mapcar (lambda (ov) (overlay-get ov 'display)) ovs)))
        (cl-letf (((symbol-function 'markdown-table-widget-parse-tables)
                   (lambda (&rest args)
                     (setq parse-calls (1+ parse-calls))
                     (apply orig-parse args)))
                  ((symbol-function 'markdown-table-widget-layout-render)
                   (lambda (&rest args)
                     (setq layout-calls (1+ layout-calls))
                     (apply orig-layout args))))
          ;; Enter row-edit on row 2 (`| 1 | 2 |'): 0 parse/layout calls.
          (goto-char (overlay-start (nth 2 ovs)))
          (markdown-table-widget-edit)
          (should (= parse-calls 0))
          (should (= layout-calls 0))
          (should (equal (mtw-test--covered-row-indices tbl) '(0 1 3 4)))
          ;; Step across rows 3 -> 4 -> 1 -> 0 -> 2 without edits: O(1)!
          (dolist (row-idx '(3 4 1 0 2))
            (goto-char (overlay-start (nth row-idx ovs)))
            (markdown-table-widget--post-command)
            (should (eq markdown-table-widget--row-edit-table tbl))
            (should (equal (mtw-test--covered-row-indices tbl)
                           (remq row-idx (list 0 1 2 3 4)))))
          (should (= parse-calls 0))
          (should (= layout-calls 0))
          ;; Leave table without edits: O(1), original cached overlays intact!
          (goto-char (point-min))
          (markdown-table-widget--post-command)
          (should (= parse-calls 0))
          (should (= layout-calls 0))
          (should-not markdown-table-widget--row-edit-table)
          (should (equal (mtw-test--covered-row-indices tbl) '(0 1 2 3 4)))
          (dotimes (i (length ovs))
            (should (eq (overlay-get (nth i ovs) 'before-string)
                        (nth i orig-befores)))
            (should (eq (overlay-get (nth i ovs) 'display)
                        (nth i orig-disps))))
          (should-not (markdown-table-widget--table-active-row-start-marker tbl))
          (should-not (markdown-table-widget--table-active-row-end-marker tbl))
          ;; Re-enter on row 2, edit AT BOL and inside row: 0 parse while on row!
          (goto-char (overlay-start (nth 2 ovs)))
          (markdown-table-widget-edit)
          (insert " ")
          (beginning-of-line)
          (markdown-table-widget--post-command)
          (should (= parse-calls 0))
          (should (= layout-calls 0))
          (should (eq markdown-table-widget--row-edit-table tbl))
          (delete-char 1)
          (search-forward "1")
          (replace-match "WIDE_CELL_VALUE")
          (markdown-table-widget--post-command)
          (should (= parse-calls 0))
          (should (= layout-calls 0))
          ;; Move to row 3 -> triggers exactly 1 parse & 1 layout reconciliation!
          (forward-line 1)
          (markdown-table-widget--post-command)
          (should (= parse-calls 1))
          (should (= layout-calls 1))
          (let ((new-tbl markdown-table-widget--row-edit-table))
            (should new-tbl)
            (should (equal (mtw-test--covered-row-indices new-tbl) '(0 1 2 4)))
            (should (string-search
                     "WIDE_CELL_VALUE"
                     (overlay-get (nth 2 (markdown-table-widget--table-row-ovs new-tbl))
                                  'before-string)))
            ;; Moving to row 1 without editing row 3 is O(1) again!
            (goto-char (overlay-start
                        (nth 1 (markdown-table-widget--table-row-ovs new-tbl))))
            (markdown-table-widget--post-command)
            (should (= parse-calls 1))
            (should (= layout-calls 1))
            (should (equal (mtw-test--covered-row-indices new-tbl) '(0 2 3 4))))
          ;; Edit row 4 and leave table completely -> 1 reconcile, exits row-edit.
          (goto-char (overlay-start
                      (nth 4 (markdown-table-widget--table-row-ovs
                              markdown-table-widget--row-edit-table))))
          (markdown-table-widget--post-command)
          (search-forward "5")
          (replace-match "FIFTY")
          (goto-char (point-max))
          (markdown-table-widget--post-command)
          (should (= parse-calls 2))
          (should (= layout-calls 2))
          (should-not markdown-table-widget--row-edit-table)
          (let ((rendered (string-join (mtw-test--all-overlay-lines) "\n")))
            (should (string-search "WIDE_CELL_VALUE" rendered))
            (should (string-search "FIFTY" rendered)))))
      (markdown-table-widget-mode -1))))

(ert-deftest mtw-test-reveal-on-point-modes ()
  "Verify `reveal-on-point' for `table', legacy `t', and `row' modes."
  ;; 1. `table' symbol behaves like legacy `t'.
  (dolist (val '(table t))
    (mtw-test--with-buffer "Top\n| A | B |\n|---|---|\n| 1 | 2 |\nBottom\n" #'text-mode
      (let ((markdown-table-widget-reveal-on-point val))
        (markdown-table-widget-mode 1)
        (should-not markdown-table-widget--revealed-table)
        (forward-line 1)
        (markdown-table-widget--post-command)
        (should markdown-table-widget--revealed-table)
        (should-not markdown-table-widget--row-edit-table)
        (goto-char (point-min))
        (markdown-table-widget--post-command)
        (should-not markdown-table-widget--revealed-table)
        (markdown-table-widget-mode -1))))
  ;; 2. `row' mode: auto-reveals only active row, O(1) switching, toggle suppression.
  (mtw-test--with-buffer "Top\n| A | B |\n|---|---|\n| 1 | 2 |\n| 3 | 4 |\nBottom\n" #'text-mode
    (let ((markdown-table-widget-reveal-on-point 'row))
      ;; Start with point already inside row 2 before enabling mode.
      (goto-char (point-min))
      (forward-line 3)
      (markdown-table-widget-mode 1)
      (should-not markdown-table-widget--revealed-table)
      (should markdown-table-widget--row-edit-table)
      (should (equal (mtw-test--covered-row-indices
                      markdown-table-widget--row-edit-table)
                     '(0 1 3)))
      ;; Move out -> restores full widget.
      (goto-char (point-min))
      (markdown-table-widget--post-command)
      (should-not markdown-table-widget--row-edit-table)
      (should (equal (mtw-test--covered-row-indices
                      (car markdown-table-widget--tables))
                     '(0 1 2 3)))
      ;; Move into header row -> auto-opens header row without pressing `e'.
      (forward-line 1)
      (markdown-table-widget--post-command)
      (should markdown-table-widget--row-edit-table)
      (should (equal (mtw-test--covered-row-indices
                      markdown-table-widget--row-edit-table)
                     '(1 2 3)))
      ;; Edit header row and call `toggle' -> reconciles and suppresses auto-reveal!
      (search-forward "A")
      (replace-match "HEADER_X")
      (markdown-table-widget-toggle)
      (should-not markdown-table-widget--row-edit-table)
      (should markdown-table-widget--suppressed-table)
      (should (string-search "HEADER_X" (string-join (mtw-test--all-overlay-lines) "\n")))
      ;; Staying inside table keeps widget rendered (suppressed).
      (markdown-table-widget--post-command)
      (should-not markdown-table-widget--row-edit-table)
      ;; Calling `toggle' again re-opens row-edit mode.
      (markdown-table-widget-toggle)
      (should markdown-table-widget--row-edit-table)
      (should-not markdown-table-widget--suppressed-table)
      ;; Toggle back to widget, exit table -> suppression clears, re-entry opens row!
      (markdown-table-widget-toggle)
      (should markdown-table-widget--suppressed-table)
      (goto-char (point-min))
      (markdown-table-widget--post-command)
      (should-not markdown-table-widget--suppressed-table)
      (forward-line 3)
      (markdown-table-widget--post-command)
      (should markdown-table-widget--row-edit-table)
      (should (equal (mtw-test--covered-row-indices
                      markdown-table-widget--row-edit-table)
                     '(0 1 3)))
      (markdown-table-widget-mode -1)))
  ;; 3. Typing a brand-new table from scratch in `row' mode stays full-revealed.
  (mtw-test--with-buffer "" #'text-mode
    (let ((markdown-table-widget-reveal-on-point 'row))
      (markdown-table-widget-mode 1)
      (insert "| H1 | H2 |\n|---|---|")
      (markdown-table-widget--flush-dirty-changes (current-buffer))
      (should markdown-table-widget--revealed-table)
      (insert "\n| v1 | v2 |\n\nDone")
      (markdown-table-widget--post-command)
      (should-not markdown-table-widget--revealed-table)
      (should-not markdown-table-widget--row-edit-table)
      (should (= (length markdown-table-widget--tables) 1))
      (markdown-table-widget-mode -1))))

(ert-deftest mtw-test-row-edit-sticky-header-stays-visible ()
  "Sticky headers remain visible while editing deep rows in `row' mode."
  (let ((buf (generate-new-buffer " *mtw-row-sticky*")))
    (unwind-protect
        (with-current-buffer buf
          (let ((markdown-table-widget-enable-in-terminal t)
                (markdown-table-widget-sticky-header t)
                (markdown-table-widget-edit-scope 'row))
            (insert "| ColHeader | Details |\n| --- | --- |\n")
            (dotimes (i 40)
              (insert (format "| Row-%d | Val-%d |\n" i i)))
            (text-mode)
            (setq-local header-line-format "Prior Header")
            (set-window-buffer (selected-window) buf)
            (markdown-table-widget-mode 1)
            ;; Scroll down so row 15 is at window-start; sticky header activates.
            (goto-char (point-min))
            (forward-line 17)
            (set-window-start (selected-window) (line-beginning-position) t)
            (forward-line 5) ; row 20
            (markdown-table-widget--update-sticky-header (selected-window))
            (should markdown-table-widget--header-line-active)
            (should (string-search "ColHeader" (markdown-table-widget--eval-header-line)))
            ;; Enter row-edit mode on deep row 20: sticky header STAYS visible!
            (markdown-table-widget-edit)
            (should markdown-table-widget--row-edit-table)
            (should markdown-table-widget--header-line-active)
            (should (string-search "ColHeader" (markdown-table-widget--eval-header-line)))
            ;; Move to row 21 (O(1) swap): sticky header STAYS visible!
            (forward-line 1)
            (markdown-table-widget--post-command)
            (should markdown-table-widget--row-edit-table)
            (should markdown-table-widget--header-line-active)
            (should (string-search "ColHeader" (markdown-table-widget--eval-header-line)))
            ;; Edit row 21 with a wider cell and move to row 22: reconciles & stays visible!
            (let ((orig-sticky-w (string-width (markdown-table-widget--eval-header-line))))
              (search-forward "Row-21")
              (replace-match "MuchWiderRowValue-21")
              (forward-line 1)
              (markdown-table-widget--post-command)
              (should markdown-table-widget--row-edit-table)
              (should markdown-table-widget--header-line-active)
              (let ((new-sticky (markdown-table-widget--eval-header-line)))
                (should (string-search "ColHeader" new-sticky))
                (should (> (string-width new-sticky) orig-sticky-w))))
            ;; Upgrading to full-table reveal (`C-u e') hides sticky header & restores prior.
            (markdown-table-widget-edit '(4))
            (should markdown-table-widget--revealed-table)
            (should-not markdown-table-widget--header-line-active)
            (should (equal header-line-format "Prior Header"))
            (markdown-table-widget-mode -1)))
      (kill-buffer buf))))

(ert-deftest mtw-test-row-edit-structural-edits-and-edge-cases ()
  "Row-edit handles RET new rows, kill/clear, BACKSPACE/C-d merge, split, EOF, relayout, and skip guard."
  ;; 1. RET to add a new row at bottom + double RET to exit.
  (mtw-test--with-buffer "Top\n| A | B |\n|---|---|\n| 1 | 2 |\nAfter\n" #'text-mode
    (let ((markdown-table-widget-edit-scope 'row))
      (markdown-table-widget-mode 1)
      (goto-char (point-min))
      (forward-line 3) ; `| 1 | 2 |'
      (markdown-table-widget-edit)
      (end-of-line)
      (insert "\n")
      (markdown-table-widget--post-command)
      (should markdown-table-widget--row-edit-table)
      (insert "| 3 | 4 |")
      (markdown-table-widget--post-command)
      (should markdown-table-widget--row-edit-table)
      ;; Double RET creates a blank separating line at bottom -> exits & renders!
      (insert "\n\nNewPara")
      (markdown-table-widget--post-command)
      (should-not markdown-table-widget--row-edit-table)
      (let ((rendered (string-join (mtw-test--all-overlay-lines) "\n")))
        (should (string-search "3" rendered))
        (should (string-search "4" rendered)))
      (markdown-table-widget-mode -1)))
  ;; 2. `kill-whole-line' reconciles and opens next row; `C-k' keeps blank line open.
  (mtw-test--with-buffer "Top\n| A | B |\n|---|---|\n| 1 | 2 |\n| 3 | 4 |\nAfter\n" #'text-mode
    (let ((markdown-table-widget-edit-scope 'row))
      (markdown-table-widget-mode 1)
      (goto-char (point-min))
      (forward-line 3) ; `| 1 | 2 |'
      (markdown-table-widget-edit)
      ;; `C-k' clears content leaving `\n' -> stays open on blank line.
      (delete-region (line-beginning-position) (line-end-position))
      (markdown-table-widget--post-command)
      (should markdown-table-widget--row-edit-table)
      (insert "| 10 | 20 |")
      (markdown-table-widget--post-command)
      ;; Delete entire row including `\n' -> immediately reconciles and opens `| 3 | 4 |'!
      (delete-region (line-beginning-position) (1+ (line-end-position)))
      (markdown-table-widget--post-command)
      (should markdown-table-widget--row-edit-table)
      (should (= (length (markdown-table-widget--table-row-ovs
                          markdown-table-widget--row-edit-table))
                 3))
      (should (equal (buffer-substring-no-properties
                      (line-beginning-position) (line-end-position))
                     "| 3 | 4 |"))
      (should (equal (mtw-test--covered-row-indices
                      markdown-table-widget--row-edit-table)
                     '(0 1)))
      (markdown-table-widget-mode -1)))
  ;; 3. BACKSPACE at bol and C-d at eol merge across covered boundaries -> immediate reconcile.
  (mtw-test--with-buffer "Top\n| A | B |\n|---|---|\n| 1 | 2 |\n| 3 | 4 |\nAfter\n" #'text-mode
    (let ((markdown-table-widget-edit-scope 'row))
      (markdown-table-widget-mode 1)
      (goto-char (point-min))
      (forward-line 4) ; `| 3 | 4 |'
      (markdown-table-widget-edit)
      ;; BACKSPACE at bol deletes previous row's `\n' -> merges row 2 & 3 -> reconciles!
      (delete-char -1)
      (markdown-table-widget--post-command)
      (should markdown-table-widget--row-edit-table)
      (should (= (length (markdown-table-widget--table-row-ovs
                          markdown-table-widget--row-edit-table))
                 3))
      (markdown-table-widget-mode -1)))
  (mtw-test--with-buffer "Top\n| A | B |\n|---|---|\n| 1 | 2 |\n| 3 | 4 |\nAfter\n" #'text-mode
    (let ((markdown-table-widget-edit-scope 'row))
      (markdown-table-widget-mode 1)
      (goto-char (point-min))
      (forward-line 3) ; `| 1 | 2 |'
      (markdown-table-widget-edit)
      ;; C-d at eol deletes active row's `\n' -> merges with covered row below -> reconciles!
      (end-of-line)
      (delete-char 1)
      (markdown-table-widget--post-command)
      (should markdown-table-widget--row-edit-table)
      (should (= (length (markdown-table-widget--table-row-ovs
                          markdown-table-widget--row-edit-table))
                 3))
      (markdown-table-widget-mode -1)))
  ;; 4. Breaking delimiter in row-edit mode cleans up table on leave; splitting creates 2 tables.
  (mtw-test--with-buffer "Top\n| A | B |\n|---|---|\n| 1 | 2 |\n| 3 | 4 |\nAfter\n" #'text-mode
    (let ((markdown-table-widget-edit-scope 'row))
      (markdown-table-widget-mode 1)
      (goto-char (point-min))
      (forward-line 2) ; delimiter
      (markdown-table-widget-edit)
      (delete-region (line-beginning-position) (line-end-position))
      (insert "broken")
      (forward-line 1)
      (markdown-table-widget--post-command)
      (should-not markdown-table-widget--row-edit-table)
      (should (null markdown-table-widget--tables))
      (markdown-table-widget-mode -1)))
  (mtw-test--with-buffer "Top\n| A | B |\n|---|---|\n| 1 | 2 |\n| 3 | 4 |\nAfter\n" #'text-mode
    (let ((markdown-table-widget-edit-scope 'row))
      (markdown-table-widget-mode 1)
      (goto-char (point-min))
      (forward-line 3) ; `| 1 | 2 |'
      (markdown-table-widget-edit)
      (end-of-line)
      (insert "\n\n| X | Y |\n|---|---|")
      (goto-char (point-min))
      (markdown-table-widget--post-command)
      (should-not markdown-table-widget--row-edit-table)
      (should (= (length markdown-table-widget--tables) 2))
      (markdown-table-widget-mode -1)))
  ;; 5. EOF without trailing newline: extend at `eobp', add row, double RET exits.
  (mtw-test--with-buffer "| A | B |\n|---|---|\n| 1 | 2 |" #'text-mode
    (let ((markdown-table-widget-edit-scope 'row))
      (markdown-table-widget-mode 1)
      (goto-char (point-max))
      (markdown-table-widget-edit)
      (goto-char (point-max))
      (insert " ")
      (markdown-table-widget--post-command)
      (should markdown-table-widget--row-edit-table)
      (insert "\n| 3 | 4 |")
      (markdown-table-widget--post-command)
      (should markdown-table-widget--row-edit-table)
      (insert "\n\nTail")
      (markdown-table-widget--post-command)
      (should-not markdown-table-widget--row-edit-table)
      (should (string-search "3" (string-join (mtw-test--all-overlay-lines) "\n")))
      (markdown-table-widget-mode -1)))
  ;; 6. Adjacent edit flush & relayout (`--render-buffer t t`) preserve row-edit mode.
  (mtw-test--with-buffer "Top\n\n| A | B |\n|---|---|\n| 1 | 2 |\nBottom\n" #'text-mode
    (let ((markdown-table-widget-edit-scope 'row))
      (markdown-table-widget-mode 1)
      (goto-char (point-min))
      (forward-line 4) ; `| 1 | 2 |'
      (markdown-table-widget-edit)
      (save-excursion
        (goto-char 5)
        (insert "x"))
      (markdown-table-widget--flush-dirty-changes (current-buffer))
      (should markdown-table-widget--row-edit-table)
      (should (equal (mtw-test--covered-row-indices
                      markdown-table-widget--row-edit-table)
                     '(0 1)))
      (markdown-table-widget--render-buffer t t)
      (should markdown-table-widget--row-edit-table)
      (should (equal (mtw-test--covered-row-indices
                      markdown-table-widget--row-edit-table)
                     '(0 1)))
      (markdown-table-widget-mode -1)))
  ;; 7. Downward skip-guard from uncovered row across multi-line covered last row.
  (mtw-test--with-buffer "Top\n| A | B |\n|---|---|\n| 1 | 2 |\n| 3 | 4 |\nBelow\n" #'text-mode
    (let ((markdown-table-widget-edit-scope 'row))
      (markdown-table-widget-mode 1)
      (let* ((tbl (car markdown-table-widget--tables))
             (ovs (markdown-table-widget--table-row-ovs tbl))
             (r1-beg (overlay-start (nth 2 ovs)))
             (r2-beg (overlay-start (nth 3 ovs)))
             (below-beg (overlay-end (nth 3 ovs))))
        (goto-char r1-beg)
        (markdown-table-widget-edit)
        ;; Simulate `vertical-motion' jumping over multi-line covered row 3 onto Below.
        (markdown-table-widget--pre-command)
        (goto-char (+ below-beg 2))
        (let ((this-command 'next-line)
              (last-prefix-arg nil))
          (markdown-table-widget--post-command))
        ;; Must land on row 3 (`r2-beg') and uncover row 3 instead of exiting!
        (should (= (point) r2-beg))
        (should (eq markdown-table-widget--row-edit-table tbl))
        (should (equal (mtw-test--covered-row-indices tbl) '(0 1 2))))
      (markdown-table-widget-mode -1))))

(ert-deftest mtw-test-row-edit-isearch-and-multi-table ()
  "Verify `isearch' with `row' edit scope, active row-edit, and dirty table handoff."
  ;; 1. `isearch' with `edit-scope' = `row': C-g restores, RET opens matched row only.
  (mtw-test--with-buffer
      "| A | B |\n|---|---|\n| alpha | one |\n| needle | two |\n"
      #'text-mode
    (let ((markdown-table-widget-edit-scope 'row))
      (markdown-table-widget-mode 1)
      (let* ((tbl (car markdown-table-widget--tables))
             (ov3 (nth 3 (markdown-table-widget--table-row-ovs tbl))))
        (goto-char (overlay-start ov3))
        (search-forward "needle")
        (let ((isearch-other-end (match-beginning 0)))
          (markdown-table-widget--isearch-update-post))
        (should-not (overlay-get ov3 'display))
        ;; Quit restores row 3 cleanly.
        (let ((isearch-mode-end-hook-quit t))
          (markdown-table-widget--isearch-end))
        (should (overlay-get ov3 'display))
        (should-not markdown-table-widget--row-edit-table)
        ;; Accept enters row-edit on row 3 only and clears `isearch-hidden'.
        (let ((isearch-other-end (match-beginning 0)))
          (markdown-table-widget--isearch-update-post)
          (let ((isearch-mode-end-hook-quit nil))
            (markdown-table-widget--isearch-end)))
        (should (eq markdown-table-widget--row-edit-table tbl))
        (should-not (markdown-table-widget--table-revealed-p tbl))
        (should (equal (mtw-test--covered-row-indices tbl) '(0 1 2)))
        (should-not (overlay-get ov3 'markdown-table-widget-isearch-hidden))
        ;; Starting another `isearch' from row 3 into row 2 and quitting keeps row 3 open!
        (let ((ov2 (nth 2 (markdown-table-widget--table-row-ovs tbl))))
          (goto-char (overlay-start ov2))
          (search-forward "alpha")
          (let ((isearch-other-end (match-beginning 0)))
            (markdown-table-widget--isearch-update-post))
          (should-not (overlay-get ov2 'display))
          (let ((isearch-mode-end-hook-quit t))
            (markdown-table-widget--isearch-end))
          (should (overlay-get ov2 'display))
          (should-not (overlay-get ov3 'display))
          (should (equal (mtw-test--covered-row-indices tbl) '(0 1 2)))))
      (markdown-table-widget-mode -1)))
  ;; 2. Active `isearch-mode' does not trigger `reveal-on-point' = `row'.
  (mtw-test--with-buffer "Top\n| A | B |\n|---|---|\n| needle | hay |\n" #'text-mode
    (let ((markdown-table-widget-reveal-on-point 'row))
      (markdown-table-widget-mode 1)
      (let ((isearch-mode t))
        (search-forward "needle")
        (markdown-table-widget--post-command)
        (should-not markdown-table-widget--row-edit-table)
        (should-not markdown-table-widget--revealed-table))
      (markdown-table-widget-mode -1)))
  ;; 3. Jumping from dirty row-edit Table 1 directly to Table 2 via `isearch' reconciles Table 1.
  (mtw-test--with-buffer
      "| A | B |\n|---|---|\n| old | 2 |\n\n| X | Y |\n|---|---|\n| target | 9 |\n"
      #'text-mode
    (let ((markdown-table-widget-edit-scope 'row))
      (markdown-table-widget-mode 1)
      (let ((tbl1 (nth 0 markdown-table-widget--tables))
            (tbl2 (nth 1 markdown-table-widget--tables)))
        (goto-char (overlay-start (nth 2 (markdown-table-widget--table-row-ovs tbl1))))
        (markdown-table-widget-edit)
        (search-forward "old")
        (replace-match "UPDATED_T1")
        ;; Accept `isearch' match directly inside Table 2.
        (let ((ov-t2 (nth 2 (markdown-table-widget--table-row-ovs tbl2))))
          (goto-char (overlay-start ov-t2))
          (search-forward "target")
          (let ((isearch-other-end (match-beginning 0)))
            (markdown-table-widget--isearch-update-post)
            (let ((isearch-mode-end-hook-quit nil))
              (markdown-table-widget--isearch-end))))
        ;; Table 1 must be reconciled with UPDATED_T1; Table 2 is in row-edit!
        (should markdown-table-widget--row-edit-table)
        (should (string-search "UPDATED_T1"
                               (string-join (mtw-test--all-overlay-lines) "\n"))))
      (markdown-table-widget-mode -1))))

(ert-deftest mtw-test-overlay-priority-customization ()
  "Verify `markdown-table-widget-overlay-priority' default and customization."
  (should (= markdown-table-widget-overlay-priority 60))
  (let ((doc (substitute-command-keys
              (documentation-property 'markdown-table-widget-overlay-priority
                                      'variable-documentation))))
    (should (string-search "1000" doc))
    (should-not (string-search "’’" doc)))
  (mtw-test--with-buffer "| A | B |\n|---|---|\n| 1 | 2 |\n" #'text-mode
    (markdown-table-widget-mode 1)
    (let ((tbl (car markdown-table-widget--tables)))
      (should (= (overlay-get (markdown-table-widget--table-keymap-ov tbl) 'priority) 60))
      (dolist (ov (markdown-table-widget--table-row-ovs tbl))
        (should (= (overlay-get ov 'priority) 60))))
    (let ((markdown-table-widget-overlay-priority 125))
      (markdown-table-widget-refresh)
      (let ((tbl (car markdown-table-widget--tables)))
        (should (= (overlay-get (markdown-table-widget--table-keymap-ov tbl) 'priority) 125))
        (dolist (ov (markdown-table-widget--table-row-ovs tbl))
          (should (= (overlay-get ov 'priority) 125)))))
    (markdown-table-widget-mode -1)))

(ert-deftest mtw-test-row-edit-undo-clears-stale-dirty-timer ()
  "Reconciling after cross-row `undo' clears stale `dirty-region' and timer."
  (mtw-test--with-buffer
      "Top\n| A | B |\n|---|---|\n| 1 | 2 |\n| 3 | 4 |\n| 5 | 6 |\nBottom\n"
      #'text-mode
    (let ((markdown-table-widget-edit-scope 'row))
      (markdown-table-widget-mode 1)
      (buffer-enable-undo)
      (setq buffer-undo-list nil)
      ;; Edit row 2 (`| 1 | 2 |' -> `| ONE | 2 |') and move to row 3 to reconcile.
      (goto-char (point-min))
      (forward-line 3)
      (markdown-table-widget-edit)
      (undo-boundary)
      (search-forward "1")
      (replace-match "ONE")
      (undo-boundary)
      (forward-line 1)
      (markdown-table-widget--post-command)
      (should markdown-table-widget--row-edit-table)
      (should-not markdown-table-widget--dirty-region)
      ;; Undo from row 3 modifies covered row 2 and moves point back to row 2.
      (undo)
      (markdown-table-widget--post-command)
      ;; `post-command' reconciled the table and must have cleared dirty-region/timer!
      (should markdown-table-widget--row-edit-table)
      (should-not markdown-table-widget--dirty-region)
      (should-not markdown-table-widget--change-timer)
      ;; Move to delimiter row and temporarily break it mid-edit; no stale flush fires.
      (forward-line -1)
      (markdown-table-widget--post-command)
      (delete-region (line-beginning-position) (line-end-position))
      (insert "broken")
      (markdown-table-widget--post-command)
      (should-not markdown-table-widget--dirty-region)
      (should (= (length markdown-table-widget--tables) 1))
      (should markdown-table-widget--row-edit-table)
      (markdown-table-widget-mode -1))))

(ert-deftest mtw-test-row-edit-strict-o1-motion-lookup ()
  "Unmodified row-edit `next-line'/`previous-line' does zero linear scans."
  (mtw-test--with-buffer
      (concat "| H1 | H2 |\n|---|---|\n"
              (mapconcat (lambda (i) (format "| R%03d | V%03d |\n" i i))
                         (number-sequence 1 200) ""))
      #'text-mode
    (let ((markdown-table-widget-edit-scope 'row))
      (markdown-table-widget-mode 1)
      (let* ((tbl (car markdown-table-widget--tables))
             (ovs (markdown-table-widget--table-row-ovs tbl)))
        ;; Verify row indices are stored on every row overlay for O(1) lookup.
        (should (= (overlay-get (nth 0 ovs) 'markdown-table-widget-row-index) 0))
        (should (= (overlay-get (nth 150 ovs) 'markdown-table-widget-row-index) 150))
        (should (equal (markdown-table-widget--row-overlay-at
                        tbl (overlay-start (nth 150 ovs)))
                       (cons 150 (nth 150 ovs))))
        ;; Enter row-edit at row 150 and move across 20 rows via `next-line'/`previous-line'.
        (goto-char (overlay-start (nth 150 ovs)))
        (markdown-table-widget-edit)
        (let ((row-at-calls 0)
              (orig-row-at (symbol-function 'markdown-table-widget--row-overlay-at)))
          (cl-letf (((symbol-function 'markdown-table-widget--row-overlay-at)
                     (lambda (&rest args)
                       (setq row-at-calls (1+ row-at-calls))
                       (apply orig-row-at args))))
            (dotimes (_ 10)
              (markdown-table-widget--pre-command)
              (forward-line 1)
              (let ((this-command 'next-line))
                (markdown-table-widget--post-command)))
            (dotimes (_ 10)
              (markdown-table-widget--pre-command)
              (forward-line -1)
              (let ((this-command 'previous-line))
                (markdown-table-widget--post-command))))
          ;; Uncovered rows in row-edit mode must never call `--row-overlay-at'.
          (should (= row-at-calls 0))))
      (markdown-table-widget-mode -1))))

(ert-deftest mtw-test-row-edit-reconcile-and-relayout-preservation ()
  "Preserve row-edit, suppression, and trailing new-row line across reconcile/relayout."
  ;; 1. Adjacent edit must not clobber explicit row-edit when `reveal-on-point' is `table'.
  (mtw-test--with-buffer "Top\n\n| A | B |\n|---|---|\n| 1 | 2 |\nBottom\n" #'text-mode
    (let ((markdown-table-widget-reveal-on-point 'table)
          (markdown-table-widget-edit-scope 'table))
      (markdown-table-widget-mode 1)
      (goto-char (point-min))
      (forward-line 4) ; `| 1 | 2 |'
      (markdown-table-widget--post-command)
      (should markdown-table-widget--revealed-table)
      (markdown-table-widget-edit '(4)) ; downgrade to row-edit
      (should markdown-table-widget--row-edit-table)
      (should-not markdown-table-widget--revealed-table)
      (save-excursion (goto-char 5) (insert "x"))
      (markdown-table-widget--flush-dirty-changes (current-buffer))
      (should markdown-table-widget--row-edit-table)
      (should-not markdown-table-widget--revealed-table)
      (markdown-table-widget-mode -1)))
  ;; 2. Adjacent edit must not drop `suppressed-table' when `reveal-on-point' is `row'.
  (mtw-test--with-buffer "Top\n\n| A | B |\n|---|---|\n| 1 | 2 |\nBottom\n" #'text-mode
    (let ((markdown-table-widget-reveal-on-point 'row))
      (markdown-table-widget-mode 1)
      (goto-char (point-min))
      (forward-line 4)
      (markdown-table-widget--post-command)
      (should markdown-table-widget--row-edit-table)
      (markdown-table-widget-toggle) ; collapse and suppress auto-reveal
      (should-not markdown-table-widget--row-edit-table)
      (should markdown-table-widget--suppressed-table)
      (save-excursion (goto-char 5) (insert "y"))
      (markdown-table-widget--flush-dirty-changes (current-buffer))
      (should-not markdown-table-widget--row-edit-table)
      (should markdown-table-widget--suppressed-table)
      (markdown-table-widget-mode -1)))
  ;; 3. Relayout and adjacent reconcile preserve newly opened blank line below last row.
  (mtw-test--with-buffer "Top\n\n| A | B |\n|---|---|\n| 1 | 2 |\nAfter\n" #'text-mode
    (let ((markdown-table-widget-edit-scope 'row))
      (markdown-table-widget-mode 1)
      (goto-char (point-min))
      (forward-line 4) ; `| 1 | 2 |'
      (markdown-table-widget-edit)
      (end-of-line)
      (insert "\n")
      (markdown-table-widget--post-command)
      (should markdown-table-widget--row-edit-table)
      ;; Window relayout (`--render-buffer t t') keeps row-edit open on blank line!
      (markdown-table-widget--render-buffer t t)
      (should markdown-table-widget--row-edit-table)
      (should (markdown-table-widget--point-still-in-active-row-p
               markdown-table-widget--row-edit-table (point)))
      ;; Adjacent edit flush (`--reconcile-region') also keeps row-edit open!
      (save-excursion (goto-char 5) (insert "z"))
      (markdown-table-widget--flush-dirty-changes (current-buffer))
      (should markdown-table-widget--row-edit-table)
      (should-not markdown-table-widget--revealed-table)
      ;; Typing the new row and leaving renders it cleanly.
      (insert "| 3 | 4 |")
      (goto-char (point-min))
      (markdown-table-widget--post-command)
      (should-not markdown-table-widget--row-edit-table)
      (should (string-search "3" (string-join (mtw-test--all-overlay-lines) "\n")))
      (markdown-table-widget-mode -1)))
  ;; 4. `markdown-table-widget-edit' flushes pending dirty edits without spurious full-reveal.
  (mtw-test--with-buffer "Top\n| A | B |\n|---|---|\n| 1 | 2 |\nAfter\n" #'text-mode
    (let ((markdown-table-widget-edit-scope 'row))
      (markdown-table-widget-mode 1)
      (goto-char (point-min))
      (forward-line 3) ; `| 1 | 2 |'
      ;; Programmatic edit schedules dirty-region on the table before `e' runs.
      (save-excursion
        (search-forward "1")
        (replace-match "EXT"))
      (should markdown-table-widget--dirty-region)
      (markdown-table-widget-edit)
      (should-not markdown-table-widget--dirty-region)
      (should markdown-table-widget--row-edit-table)
      (should-not markdown-table-widget--revealed-table)
      (markdown-table-widget-mode -1))))

(ert-deftest mtw-test-row-edit-sticky-header-appended-rows ()
  "Sticky header stays visible when appending rows past original last row in row-edit."
  (let ((buf (generate-new-buffer " *mtw-row-sticky-append*")))
    (unwind-protect
        (with-current-buffer buf
          (let ((markdown-table-widget-enable-in-terminal t)
                (markdown-table-widget-sticky-header t)
                (markdown-table-widget-edit-scope 'row))
            (insert "| StickyH | Val |\n|---|---|\n")
            (dotimes (i 25)
              (insert (format "| R%02d | V%02d |\n" i i)))
            (text-mode)
            (set-window-buffer (selected-window) buf)
            (markdown-table-widget-mode 1)
            (goto-char (point-min))
            (forward-line 26) ; last row R24
            (markdown-table-widget-edit)
            (end-of-line)
            (dotimes (i 12)
              (insert (format "\n| NEW%02d | NV%02d |" i i)))
            ;; Scroll window-start onto NEW06 (past original last-row-bol-marker!).
            (save-excursion
              (forward-line -5)
              (set-window-start (selected-window) (line-beginning-position) t))
            (markdown-table-widget--update-sticky-header (selected-window))
            (should markdown-table-widget--header-line-active)
            (should (string-search "StickyH" (markdown-table-widget--eval-header-line)))
            ;; Scrolling completely past table end still deactivates sticky header.
            (let ((bounds (markdown-table-widget--table-bounds
                           markdown-table-widget--row-edit-table)))
              (set-window-start (selected-window) (cdr bounds) t)
              (markdown-table-widget--update-sticky-header (selected-window))
              (should-not markdown-table-widget--header-line-active))
            (markdown-table-widget-mode -1)))
      (kill-buffer buf))))

(provide 'markdown-table-widget-test)
;;; markdown-table-widget-test.el ends here
