# markdown-table-widget

Display GitHub Flavored Markdown (GFM) pipe tables as responsive, pixel-aligned widgets inside standard Emacs Markdown buffers (`markdown-ts-mode`, `markdown-mode`, `gfm-mode`, etc.) — with **zero external package dependencies**.

Modeled after [org-table-widget](https://github.com/yibie/org-table-widget) by Yibie, built specifically for Markdown with a self-contained layout engine and clean composability with [markdown-ts-appear](https://github.com/Thysrael/markdown-ts-appear).

## Features

- **Pixel-Aligned Columns**: Measures cell content in actual pixels (respecting `face-remapping-alist`, `text-scale-mode`, proportional fonts, CJK, emoji, inline code, and inline overlays/SVGs) and snaps every vertical border to exact pixel coordinates via `(space :align-to (PX))`.
- **Responsive Wrapping**: Water-filling column width allocation keeps short columns unwrapped while wrapping long descriptions at word, hyphen/slash, and CJK boundaries (with kinsoku punctuation handling). Automatically re-lays out on window resize and text scaling.
- **Non-Destructive Overlays**: Buffer text is never modified. Tables are projected via `before-string` + per-row `display` overlays (matching `org-table-widget`), keeping raw Markdown intact for editing, version control, and export while treating each row as a single atomic cursor stop.
- **Row-by-Row Navigation & Seamless Editing**: Move point 1-to-1 row-by-row across the widget (including the separator line, matching `org-table-widget`), pinned to the left edge of each row. Press `e` (`markdown-table-widget-edit`) on any row to reveal either the full table or only the current row (configurable via `markdown-table-widget-edit-scope`, with `C-u e` selecting the opposite scope), or set `markdown-table-widget-reveal-on-point` to `'row` or `'table` to auto-reveal on cursor entry. Moving point out of the table restores the widget automatically, with O(1) row switching when unmodified.
- **Sticky Headers**: Keeps a scrolled-off table's header aligned in `header-line-format` while scrolling through tall tables, cleanly preserving and restoring any pre-existing `header-line-format`.
- **Tree-sitter + Fallback Parser**: Uses Emacs's `markdown` tree-sitter parser (`pipe_table`) when available in `markdown-ts-mode`, with a linear-time GFM line scanner fallback for `markdown-mode` and non-tree-sitter buffers (zero regex backtracking).
- **Composable with `markdown-ts-appear`**: Preserves cell-scoped overlays and text properties (inline delimiter hiding, math SVG previews, links), while optionally fontifying inline Markdown inside unfontified `markdown-ts-mode` table cells using `markdown-inline`.
- **`isearch` Support**: Incrementally reveals matching rows during `C-s`/`C-r` searches and restores overlays when moving past.

## Requirements

- Emacs 29.1 or higher (Emacs 31.1+ for built-in `markdown-ts-mode`).
- No external Lisp dependencies.

## Installation

### Local / Manual

```elisp
(add-to-list 'load-path "/path/to/markdown-table-widget")
(require 'markdown-table-widget)

(add-hook 'markdown-ts-mode-hook #'markdown-table-widget-mode)
;; Or for `markdown-mode' / `gfm-mode':
;; (add-hook 'markdown-mode-hook #'markdown-table-widget-mode)
```

### `use-package`

```elisp
(use-package markdown-table-widget
  :load-path "/path/to/markdown-table-widget"
  :hook ((markdown-ts-mode . markdown-table-widget-mode)
         ;; (markdown-mode . markdown-table-widget-mode)
         ))
```

### Composing with `markdown-ts-appear`

`markdown-ts-appear` includes its own wrapped table view based on character-column (`string-width`) alignment, which works best when table faces use a strict 1:2 monospaced CJK/Latin font. If you prefer **pixel-accurate alignment** (for `variable-pitch-mode`/proportional fonts, arbitrary CJK fonts, emoji, mixed inline faces, or inline math SVGs) as well as **sticky headers** and `org-table-widget`-style `e`-to-edit row navigation, the recommended setup is to disable `markdown-ts-appear`'s table rendering so `markdown-table-widget` handles tables while `markdown-ts-appear` continues handling inline markup, headings, callouts, math, and diagrams:

```elisp
(setq markdown-ts-appear-table-style 'raw)
(add-hook 'markdown-ts-mode-hook #'markdown-ts-appear-mode)
(add-hook 'markdown-ts-mode-hook #'markdown-table-widget-mode)
```

If you also want live single-row editing (where only the row under point opens as raw Markdown while surrounding rows and sticky headers stay rendered, with O(1) row switching when unmodified), enable `markdown-table-widget`'s native row-level reveal instead of running two table renderers:

```elisp
;; Press `e' for live single-row editing (`C-u e' for full table):
(setq markdown-table-widget-edit-scope 'row)
;; Or auto-reveal only the active row whenever point enters a table:
;; (setq markdown-table-widget-reveal-on-point 'row)
```

> **Optional two-tier layering**: If you omit `(setq markdown-ts-appear-table-style 'raw)` so `markdown-ts-appear` formats revealed tables underneath `markdown-table-widget`'s outer widget, note three caveats: (1) both packages perform layout work on very large tables, (2) some `markdown-ts-appear` table styles can introduce boundary `before-string`/`after-string` overlap when layered, and (3) `markdown-table-widget` stays on top via `markdown-table-widget-overlay-priority` (default `60`; adjust if needed while keeping it above decoration overlays and below `isearch`'s `1000`).

## Usage & Keybindings

When point is on any rendered table row:

| Key | Command | Description |
| --- | --- | --- |
| `e` | `markdown-table-widget-edit` | Reveal raw Markdown source according to `markdown-table-widget-edit-scope` (`'table` reveals the full table; `'row` opens only the row under point as you move through the table). Moving point out restores the widget. |
| `C-u e` | `markdown-table-widget-edit` | Reveal with the opposite scope (`'row` when `markdown-table-widget-edit-scope` is `'table`, or full `'table` when it is `'row`). |

Additional interactive commands:

- `M-x markdown-table-widget-mode` — Toggle the minor mode in the current buffer.
- `M-x markdown-table-widget-toggle` — Toggle the table at point between widget and raw source.
- `M-x markdown-table-widget-refresh` — Clear and re-lay out all table widgets in the current buffer.

## Customization

Run `M-x customize-group RET markdown-table-widget RET` to configure:

| Option | Default | Description |
| --- | --- | --- |
| `markdown-table-widget-use-unicode-borders` | `t` | Use Unicode box-drawing borders (`┌─┬─┐`); `nil` uses ASCII (`+-+`). |
| `markdown-table-widget-enable-in-terminal` | `nil` | Enable widget rendering on non-graphical (terminal) frames. |
| `markdown-table-widget-zebra-stripe` | `t` | Alternate data-row backgrounds with `markdown-table-widget-zebra`. |
| `markdown-table-widget-row-separator` | `nil` | Draw a horizontal border line between every data row. |
| `markdown-table-widget-wrap-columns` | `t` | Wrap cell content to fit the available window width. |
| `markdown-table-widget-max-width-fraction` | `1.0` | Fraction of window body width available to each table. |
| `markdown-table-widget-cell-padding` | `1` | Horizontal padding (in space widths) on each side of a cell. |
| `markdown-table-widget-relayout-delay` | `0.15` | Idle seconds before re-laying out after resize (`<= 0` for immediate). |
| `markdown-table-widget-edit-scope` | `'table` | Default scope revealed by `e`: `'table` (full table) or `'row` (current row only; `C-u e` selects the opposite). |
| `markdown-table-widget-reveal-on-point` | `nil` | Auto-reveal mode on point entry: `nil`, `'row` (active row only), or `'table` (`t` accepted as an alias for `'table`). |
| `markdown-table-widget-overlay-priority` | `60` | Priority for widget overlays (keep above typical decoration overlays and below `isearch`'s `1000`). |
| `markdown-table-widget-sticky-header` | `t` | Show scrolled-off table headers in `header-line-format`. |
| `markdown-table-widget-unescape-pipes` | `t` | Display GFM escaped pipes (`\|`) as literal `\|` in widgets. |
| `markdown-table-widget-render-br` | `t` | Break GFM `<br>` / `<br/>` / `<br />` tags outside code spans into multi-line cells. |
| `markdown-table-widget-fontify-inline` | `t` | Fontify inline Markdown in unfontified cells via `markdown-inline`. |
| `markdown-table-widget-cell-properties` | `'(face ...)` | Text/overlay properties copied from buffer cells into widgets. |

### Faces

- `markdown-table-widget-header` — Header row styling (inherits from `bold`).
- `markdown-table-widget-border` — Borders and horizontal rules (inherits from `shadow` and `fixed-pitch`).
- `markdown-table-widget-zebra` — Alternating data-row background shading.

## Acknowledgments & Related Projects

This package was deeply inspired by [Yibie](https://github.com/yibie)'s Emacs work—in particular **[org-table-widget](https://github.com/yibie/org-table-widget)**, from which `markdown-table-widget` draws its core UX model (non-destructive pixel-aligned table overlays, `e`-to-edit raw source, sticky headers, and 1-to-1 row navigation) as well as the per-row overlay technique of combining `before-string` (with `'cursor t`) and a freshly allocated single-character `display` replacement (`"\n"` / `" "`) spanning each source row and its trailing newline.

Whereas `org-table-widget` builds on Yibie's general-purpose [textui](https://github.com/yibie/textui) UI runtime, `markdown-table-widget` uses a small dedicated table layout module solely to keep this minor mode self-contained with zero external package dependencies for `markdown-ts-mode` and `markdown-mode` users.

If you want more than a table-only minor mode:

- **[yibie/md-mode](https://github.com/yibie/md-mode)** — Use `md-mode` if you want a full, Org-inspired Markdown major mode with same-buffer rendering for whole documents (headings, callouts, code blocks, math, and tables built on `textui`).
- **[yibie/org-table-widget](https://github.com/yibie/org-table-widget)** — The original package that inspired this one, providing responsive pixel-aligned table widgets in Org mode.
- **[Thysrael/markdown-ts-appear](https://github.com/Thysrael/markdown-ts-appear)** — Pairs cleanly with `markdown-table-widget` in Emacs 31+'s `markdown-ts-mode` to handle inline markup hiding, callouts, LaTeX math, and Mermaid diagrams (set `markdown-ts-appear-table-style` to `'raw`).

## Development & Testing

```sh
make compile   # Strict byte-compilation (warnings as errors)
make test      # Run the ERT test suite
make checkdoc  # Check Emacs Lisp docstring style
make clean     # Remove compiled .elc files
```
