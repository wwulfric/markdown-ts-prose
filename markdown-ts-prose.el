;;; markdown-ts-prose.el --- Reading and editing native Markdown -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; URL: https://github.com/wwulfric/markdown-ts-prose
;; Package-Requires: ((emacs "31.1"))
;; Keywords: text, convenience

;;; Commentary:

;; Enable markdown-ts-prose-mode in a direct markdown-ts-mode buffer to
;; typeset Markdown in place.  Requires the markdown and markdown-inline
;; tree-sitter grammars.  See README.md for setup and editing commands.

;;; Code:

(require 'cl-lib)
(require 'seq)

(require 'markdown-ts-mode)
(require 'face-remap)
(require 'outline)
(require 'kinsoku)

(defgroup markdown-ts-prose nil "Typography for Markdown documents." :group 'text)

(require 'markdown-ts-prose-table)

(defcustom markdown-ts-prose-width nil
  "Fixed text width in pixels, or nil for responsive document widths."
  :type '(choice (const :tag "Responsive" nil) natnum))
(defface markdown-ts-prose-default '((t :inherit variable-pitch))
  "Body text while Markdown prose mode is enabled.")
(defface markdown-ts-prose-fence '((t :inherit (fixed-pitch shadow)))
  "Language label on the opening fence.")
(defface markdown-ts-prose-quote-bar
  '((((background dark)) :background "gray40")
    (t :background "gray80"))
  "Background of a quote's left rule.")

(defvar-local markdown-ts-prose--saved nil)
(defvar-local markdown-ts-prose--dirty nil)
(defvar-local markdown-ts-prose--reveal nil)
(defvar-local markdown-ts-prose--link nil)
(defvar-local markdown-ts-prose--last-point nil)
(defvar-local markdown-ts-prose--tty-indents nil)
(defvar markdown-ts-prose-mode)

;;; Window ownership

;; Emacs copies this exact cons to a split, even before it has our layout
;; state.  Only remove our own override, never another mode's min-margins.
(defvar markdown-ts-prose--min-margins (cons 0 0))

(defun markdown-ts-prose--text-width (viewport)
  "Target text width for a VIEWPORT in pixels, including its fringes.
Typora's GitHub theme uses border-box widths with 30px padding per side.
In a very narrow split, leave just the editor's normal fringes."
  (or markdown-ts-prose-width
      (cond ((>= viewport 1800) 1140)
            ((>= viewport 1400) 964)
            ((>= viewport 860) 800)
            ((>= viewport 480) (- viewport 60))
            (t (min viewport 420)))))

(defun markdown-ts-prose--layout (win &optional enabling)
  "Center the document in WIN when its geometry changes.
The state holds the owner, original margins, last request and actual result."
  (let* ((buffer (window-buffer win))
         (state (window-parameter win 'markdown-ts-prose))
         (current (window-margins win))
         (minimum (window-parameter win 'min-margins)))
    (with-current-buffer buffer
      (if (and markdown-ts-prose-mode (not (window-parameter win 'window-side)))
          ;; Never derive breakpoints from the styled body.  A split can
          ;; inherit margins wider than the new window, clamping its body
          ;; to zero.  Measure the outside geometry even in that case.
          (let* ((unit (frame-char-width (window-frame win)))
                 (viewport (- (window-pixel-width win) (window-right-divider-width win)
                              (window-scroll-bar-width win)))
                 (fringes (window-fringes win))
                 (available (- viewport (car fringes) (cadr fringes)))
                 (saved (cond ((eq (car state) buffer) (cadr state))
                              ((and (eq enabling buffer) (not state)
                                    (not (eq minimum markdown-ts-prose--min-margins))) current)
                              (t (markdown-ts-prose--base-margins))))
                 (size (round (- available (markdown-ts-prose--text-width viewport)) (* 2 unit)))
                 (target (if (> size 0) (cons size size) saved))
                 (key (list viewport available unit target)))
            ;; Decorative margins must not count toward the minimum split
            ;; width.  Emacs consults this parameter in window-min-size.
            (unless minimum
              (set-window-parameter win 'min-margins markdown-ts-prose--min-margins))
            (unless (and (eq (car state) buffer) (equal key (nth 2 state))
                         (equal current (nth 3 state)))
              (unless (equal target current)
                (set-window-margins win (car target) (cdr target)))
              (set-window-parameter win 'markdown-ts-prose
                                    (list buffer saved key (window-margins win)))))
        (when (eq minimum markdown-ts-prose--min-margins)
          (set-window-parameter win 'min-margins nil))
        ;; A split inherits our margins before it gets its own state.
        (when (or state (eq minimum markdown-ts-prose--min-margins))
          (when state (set-window-parameter win 'markdown-ts-prose nil))
          ;; A buffer switch normally installs the incoming buffer's own
          ;; margins.  Leave them alone unless ours are still in effect.
          (when (if state (equal current (nth 3 state))
                  (equal (car current) (cdr current)))
            (let ((base (if (eq (car state) buffer) (cadr state)
                          (markdown-ts-prose--base-margins))))
              (unless (equal current base)
                (set-window-margins win (car base) (cdr base))))))))))

(defun markdown-ts-prose--base-margins ()
  (cons (and (> (or left-margin-width 0) 0) left-margin-width)
        (and (> (or right-margin-width 0) 0) right-margin-width)))

(defun markdown-ts-prose--frame (frame &optional enabling)
  "Settle margins before measuring tables, once per affected buffer."
  (when (and (display-graphic-p frame) (not (frame-parent frame)))
    (let (buffers)
      (dolist (win (window-list frame 'never))
        (let ((old (car (window-parameter win 'markdown-ts-prose))))
          (when (buffer-live-p old) (cl-pushnew old buffers)))
        (markdown-ts-prose--layout win enabling)
        (when (buffer-local-value 'markdown-ts-prose-mode (window-buffer win))
          (when (buffer-local-value 'markdown-ts-prose--tty-indents (window-buffer win))
            (with-selected-window win (markdown-ts-prose--measure-indents)))
          (cl-pushnew (window-buffer win) buffers)))
      (dolist (buffer buffers)
        (with-current-buffer buffer
          (when markdown-ts-prose-mode (markdown-ts-prose-table-refresh)))))))

;;; Block decorations

(defun markdown-ts-prose--overlay (beg end &rest props)
  (let ((ov (make-overlay beg end)))
    (overlay-put ov 'markdown-ts-prose t)
    (while props (overlay-put ov (pop props) (pop props)))
    ov))

(defun markdown-ts-prose--clear (beg end)
  (dolist (ov (overlays-in beg end))
    (pcase (overlay-get ov 'markdown-ts-prose)
      ('table (markdown-ts-prose-table-remove ov))
      ('t (delete-overlay ov)))))

(defun markdown-ts-prose--space (width &optional face)
  (propertize " " 'display (list 'space :width (list width)) 'face face))

(defun markdown-ts-prose--code (node)
  (let* ((beg (treesit-node-start node))
         (end (treesit-node-end node))
         (padding (markdown-ts-prose--space 16 'markdown-ts-code-block))
         (children (treesit-node-children node t))
         (info (seq-find (lambda (child) (equal (treesit-node-type child) "info_string"))
                         children)))
    (markdown-ts-prose--overlay (save-excursion (goto-char beg) (pos-bol)) end
                             'line-prefix padding 'wrap-prefix padding)
    (dolist (child children)
      (when (equal (treesit-node-type child) "fenced_code_block_delimiter")
        (let* ((start (treesit-node-start child))
               (finish (save-excursion (goto-char start) (pos-eol))))
          (markdown-ts-prose--overlay (save-excursion (goto-char start) (pos-bol))
                                   (min (point-max) (1+ finish))
                                   'markdown-ts-prose-fence t 'face 'markdown-ts-code-block)
          (when (and (= start beg) info)
            (markdown-ts-prose--overlay
             start finish 'markdown-ts-prose-label t
             'before-string (propertize (treesit-node-text info t)
                                        'face 'markdown-ts-prose-fence))))))))

(defun markdown-ts-prose--heading (node beg end)
  "Style only the spacing of NODE that was cleared in [BEG, END)."
  (goto-char (treesit-node-start node))
  (when (and (bobp) (= beg (point-min)))
    ;; Raise the ascent of the first row without inserting a display line.
    (markdown-ts-prose--overlay
     (point) (1+ (point)) 'before-string
     (propertize " " 'display '(space :width (0) :height 1.8 :ascent 95))))
  (when (and (< beg (pos-bol)) (<= (pos-bol) end)
             (eq (char-before (1- (pos-bol))) ?\n))
    ;; The query visits headings in source order.  Give this heading's
    ;; top spacing precedence, regardless of list or quote prefixes.
    (dolist (ov (overlays-at (1- (pos-bol))))
      (when (overlay-get ov 'markdown-ts-prose-heading-bottom)
        (delete-overlay ov)))
    (let ((previous (treesit-node-at (- (pos-bol) 2) 'markdown t)))
      (markdown-ts-prose--overlay
       (1- (pos-bol)) (pos-bol) 'face
       (if (and (= (treesit-node-end previous) (1- (pos-bol)))
                (member (treesit-node-type previous) '("atx_heading" "setext_heading")))
           '(:height 0.60) '(:height 0.85)))))
  (goto-char (treesit-node-end node))
  (when (and (<= beg (point)) (< (point) end) (bolp) (eolp))
    (markdown-ts-prose--overlay (point) (1+ (point))
                                'markdown-ts-prose-heading-bottom t 'face '(:height 0.48))))

(defun markdown-ts-prose--paragraph-gaps (beg end)
  "Compact single blank lines between top-level blocks in [BEG, END).
Leave heading spacing, deliberate blank runs and block contents alone."
  (goto-char beg)
  (while (re-search-forward "^\n" end t)
    (let ((pos (1- (point))))
      (when (and (> pos (1+ (point-min))) (not (eobp))
                 (not (eq (char-before (1- pos)) ?\n))
                 (not (eq (char-after) ?\n))
                 (not (get-char-property pos 'markdown-ts-prose))
                 (member (treesit-node-type (treesit-node-on pos (point) 'markdown t))
                         '("section" "document")))
        (markdown-ts-prose--overlay pos (point) 'face '(:height 0.60))))))

(defun markdown-ts-prose--set-indent (overlay text)
  (overlay-put overlay 'wrap-prefix
               (concat (overlay-get overlay 'line-prefix)
                       (markdown-ts-prose--space (string-pixel-width text (current-buffer))))))

(defun markdown-ts-prose--measure-indents ()
  "Replace terminal column measurements once a GUI window is available."
  (save-restriction
    (widen)
    (dolist (ov (overlays-in (point-min) (point-max)))
      (when-let* ((indent (overlay-get ov 'markdown-ts-prose-indent)))
        (markdown-ts-prose--set-indent ov indent)
        (overlay-put ov 'markdown-ts-prose-indent nil))))
  (setq markdown-ts-prose--tty-indents nil))

(defun markdown-ts-prose--prefixes (beg end)
  "Compose hanging indents and quote rules on each affected source line."
  (goto-char beg)
  (while (< (point) end)
    (let ((start (pos-bol)) (finish (pos-eol)))
      (beginning-of-line)
      (when (and (looking-at "\\([ \t]*\\(?:>[ \t]*\\)*\\)\\(?:\\([-+*]\\|[0-9]+[.)]\\)[ \t]+\\)?")
                 (not (save-match-data
                        (treesit-parent-until (treesit-node-at finish 'markdown)
                                              "^fenced_code_block$" t))))
        (let* ((prefix (match-string-no-properties 1))
               (marker (match-string-no-properties 2))
               (quotes (cl-count ?> prefix))
               (bar (concat (markdown-ts-prose--space 3 'markdown-ts-prose-quote-bar)
                            (markdown-ts-prose--space 12)))
               (bars (apply #'concat (make-list quotes bar)))
               (indent (when marker
                         (concat (if (zerop quotes) prefix "")
                                 (if (= (length marker) 1) "• " (concat marker " "))))))
          (when (and (< start finish) (or marker (> quotes 0)))
            (let ((ov (markdown-ts-prose--overlay start (min (point-max) (1+ finish))
                                                  'line-prefix bars 'wrap-prefix bars)))
              (when indent
                (markdown-ts-prose--set-indent ov indent)
                (unless (display-graphic-p)
                  (setq markdown-ts-prose--tty-indents t)
                  (overlay-put ov 'markdown-ts-prose-indent indent)))))))
      (forward-line))))

(defconst markdown-ts-prose--blocks
  '([(atx_heading) (setext_heading) (list) (block_quote) (pipe_table)
     (fenced_code_block)] @block))

(defun markdown-ts-prose--mark (beg end &rest _)
  (setq markdown-ts-prose--dirty
        (if markdown-ts-prose--dirty
            (cons (min beg (car markdown-ts-prose--dirty))
                  (max end (cdr markdown-ts-prose--dirty)))
          (cons beg end))))

(defun markdown-ts-prose--parsed (ranges parser)
  (when-let* ((buffer (treesit-parser-buffer parser)))
    (with-current-buffer buffer
      (when markdown-ts-prose-mode
        (dolist (range ranges) (markdown-ts-prose--mark (car range) (cdr range)))))))

(defun markdown-ts-prose--refresh ()
  "Reconcile changed blocks after the parser has reported structural edits."
  (save-excursion
    (save-match-data
      (save-restriction
        (widen)
        (let* ((pos (point))
               (root (treesit-buffer-root-node 'markdown))
               (beg (progn (goto-char (min (point-max) (car markdown-ts-prose--dirty)))
                           (pos-bol 0)))
               (end (progn (goto-char (min (point-max) (cdr markdown-ts-prose--dirty)))
                           (pos-bol 3))))
          (setq markdown-ts-prose--dirty nil markdown-ts-prose--last-point nil)
          (dolist (ov (overlays-in beg end))
            (when (overlay-get ov 'markdown-ts-prose)
              (setq beg (min beg (overlay-start ov)) end (max end (overlay-end ov)))))
          (let ((nodes (treesit-query-capture root markdown-ts-prose--blocks beg end t)))
            (dolist (node nodes)
              (setq beg (min beg (treesit-node-start node))
                    end (max end (treesit-node-end node))))
            (markdown-ts-prose--clear beg end)
            ;; Blank lines at either boundary can belong to adjacent headings.
            (dolist (node (treesit-query-capture root markdown-ts-prose--blocks
                                                 (max (point-min) (1- beg))
                                                 (min (point-max) (1+ end)) t))
              (pcase (treesit-node-type node)
                ((or "atx_heading" "setext_heading") (markdown-ts-prose--heading node beg end))
                ((guard (or (>= (treesit-node-start node) end)
                            (<= (treesit-node-end node) beg))) nil)
                ("pipe_table" (markdown-ts-prose-table-add node))
                ("fenced_code_block" (markdown-ts-prose--code node))
                ((or "list" "block_quote")
                 (unless (treesit-parent-until node "^\\(block_quote\\|list\\)$")
                   (markdown-ts-prose--prefixes (treesit-node-start node)
                                             (treesit-node-end node)))))))
          (markdown-ts-prose--paragraph-gaps beg end)
          (goto-char pos)
          (markdown-ts-prose-table-reconcile)
          (markdown-ts-prose-table-refresh))))))

;;; Reveal only the markup being edited

(defun markdown-ts-prose--inline (regexp &optional cell-parser)
  ;; In plain text treesit-node-at may return the nearest *other* token.
  (cl-loop for pos in (list (point) (1- (point)))
           when (>= pos (point-min))
           thereis (when-let* ((parser (or cell-parser
                                           (car (treesit-local-parsers-at pos 'markdown-inline))))
                               (node (treesit-parent-until (treesit-node-at pos parser) regexp t))
                               ((<= (treesit-node-start node) (point) (treesit-node-end node))))
                     (while (and (treesit-node-parent node)
                                 (string-match-p regexp (treesit-node-type (treesit-node-parent node))))
                       (setq node (treesit-node-parent node)))
                     node)))

(defun markdown-ts-prose--hide ()
  (when markdown-ts-prose--reveal
    (when-let* ((label (overlay-get markdown-ts-prose--reveal 'label))
                ((overlay-buffer label)))
      (overlay-put label 'before-string (overlay-get label 'saved-label)))
    (delete-overlay markdown-ts-prose--reveal)
    (setq markdown-ts-prose--reveal nil)))

(defun markdown-ts-prose-heading-text ()
  "Return plain heading text for the sticky line at point."
  (let* ((heading (treesit-parent-until (treesit-node-at (point) 'markdown)
                                        "^\\(atx_heading\\|setext_heading\\)$" t))
         (content (and heading (treesit-search-subtree heading "^inline$")))
         (parser (and content (car (treesit-local-parsers-at
                                    (treesit-node-start content) 'markdown-inline))))
         (text (cond (parser (substring-no-properties
                              (markdown-ts-prose-inline-text (treesit-parser-root-node parser))))
                     (content (treesit-node-text content t))
                     (heading "")
                     (t (buffer-substring-no-properties (pos-bol) (pos-eol)))))
         (line (car (split-string text "\n"))))
    ;; Closing hashes must occur in the source, not just in a rendered
    ;; code span, link label or escaped character.
    (if (and content (equal (treesit-node-type heading) "atx_heading")
             (string-match-p "\\(?:\\`\\|[ \t]\\)#+[ \t]*\\'" (treesit-node-text content t)))
        (string-trim-right line "\\(?:\\`\\|[ \t]+\\)#+[ \t]*")
      line)))

(defun markdown-ts-prose--show (beg end)
  ;; Font lock owns the native markup properties.  Override their invisibility
  ;; only for the token at point instead of rewriting fontified text.
  (let ((ov (make-overlay beg end)))
    (overlay-put ov 'invisible 'markdown-ts-prose-visible)
    (overlay-put ov 'priority 50)
    (dolist (label (overlays-in beg end))
      (when (overlay-get label 'markdown-ts-prose-label)
        (overlay-put label 'saved-label (overlay-get label 'before-string))
        (overlay-put label 'before-string nil)
        (overlay-put ov 'label label)))
    (setq markdown-ts-prose--reveal ov)))

(defconst markdown-ts-prose--links
  "^\\(inline_link\\|image\\|full_reference_link\\|collapsed_reference_link\\)$")

(defun markdown-ts-prose--track-link (node)
  (setq markdown-ts-prose--link
        (set-marker (or markdown-ts-prose--link (make-marker)) (treesit-node-start node))))

(defun markdown-ts-prose-edit-link ()
  "Reveal the destination of the link at point for editing."
  (interactive)
  (unless markdown-ts-prose-mode
    (user-error "Enable markdown-ts-prose-mode before editing a link"))
  ;; Native Markdown doesn't create inline parsers for table cells.
  ;; Parse only the cell under point and keep its original buffer offsets.
  (let* ((cell (treesit-parent-until (treesit-node-at (point) 'markdown)
                                     "^pipe_table_cell$" t))
         (parser (and cell (treesit-parser-create 'markdown-inline nil t))))
    (unwind-protect
        (progn
          (when parser
            (treesit-parser-set-included-ranges
             parser (list (cons (treesit-node-start cell) (treesit-node-end cell)))))
          (let ((node (markdown-ts-prose--inline markdown-ts-prose--links parser)))
            (unless node (user-error "No Markdown link at point"))
            (if cell
                (markdown-ts-prose-table-edit)
              (markdown-ts-prose--track-link node))
            (when-let* ((dest (treesit-search-subtree node "link_destination")))
              (goto-char (treesit-node-start dest)))))
      (when parser (treesit-parser-delete parser))))
  (setq markdown-ts-prose--last-point nil)
  (markdown-ts-prose--update))

(defun markdown-ts-prose--focus ()
  (markdown-ts-prose--hide)
  (let* ((block (treesit-node-at (point) 'markdown))
         (fence (treesit-parent-until block "fenced_code_block" t))
         (inline (unless fence
                   (markdown-ts-prose--inline
                    (if markdown-ts-prose--link markdown-ts-prose--links
                      "^\\(strong_emphasis\\|emphasis\\|code_span\\|strikethrough\\)$")))))
    (when (and markdown-ts-prose--link
               (not (and inline (= markdown-ts-prose--link (treesit-node-start inline)))))
      (set-marker markdown-ts-prose--link nil)
      (setq inline nil markdown-ts-prose--link nil))
    (cond
     (inline
      (markdown-ts-prose--show (treesit-node-start inline) (treesit-node-end inline)))
     ((get-char-property (pos-bol) 'markdown-ts-prose-fence)
      (markdown-ts-prose--show (pos-bol) (pos-eol)))
     ((treesit-parent-until block "atx_heading" t)
      (let ((end (save-excursion (beginning-of-line) (skip-chars-forward "# \t") (point))))
        (when (< (point) end)
          (markdown-ts-prose--show (pos-bol) end)))))))

(defun markdown-ts-prose--redisplay (window)
  "Reconcile programmatic edits which ran outside the command loop."
  (when markdown-ts-prose--dirty
    (if (eq window (selected-window))
        (markdown-ts-prose--update)
      (markdown-ts-prose--refresh)))
  ;; A terminal edit can update a visible GUI buffer without resizing it.
  (when (and markdown-ts-prose--tty-indents (display-graphic-p (window-frame window)))
    (with-selected-window window (markdown-ts-prose--measure-indents))))

(defun markdown-ts-prose--filter-search (filter beg end)
  "Let Isearch reach hidden URLs before the update hook reveals them."
  (let ((search-invisible
         (if (and isearch-mode (eq search-invisible 'open)
                  (eq (get-char-property beg 'invisible) 'markdown-ts--markup)
                  (save-excursion
                    (save-match-data
                      (goto-char beg)
                      (markdown-ts-prose--inline markdown-ts-prose--links))))
             t search-invisible)))
    (funcall filter beg end)))

(defun markdown-ts-prose--search ()
  "Reveal search hits inside rendered tables and hidden destinations."
  (markdown-ts-prose-table-leave)
  (when (markdown-ts-prose-table--rendered (point))
    (markdown-ts-prose-table-edit))
  (when-let* ((node (markdown-ts-prose--inline markdown-ts-prose--links))
              (dest (treesit-search-subtree node "link_destination"))
              ((<= (treesit-node-start dest) (point) (treesit-node-end dest))))
    (markdown-ts-prose--track-link node))
  (setq markdown-ts-prose--last-point (point))
  (markdown-ts-prose--focus))

(defun markdown-ts-prose--update (&rest _)
  (when markdown-ts-prose-mode
    (when markdown-ts-prose--dirty (markdown-ts-prose--refresh))
    ;; Pixel scrolling moves point to keep it visible.  Revealing markup
    ;; or closing an edited table then can reflow the row under the wheel.
    ;; The next editing or navigation command will update the focus.
    (unless (or (memq this-command '(pixel-scroll-precision mwheel-scroll))
                (equal (point) markdown-ts-prose--last-point))
      (when (and markdown-ts-prose--last-point (not isearch-mode))
        (markdown-ts-prose-table-skip-delimiter markdown-ts-prose--last-point))
      (setq markdown-ts-prose--last-point (point))
      (markdown-ts-prose-table-leave)
      (markdown-ts-prose--focus))))

(defun markdown-ts-prose--open-binding (command)
  (and (markdown-ts-prose-table--rendered (point)) command))

(defvar markdown-ts-prose-mode-map
  (let ((map (make-sparse-keymap)))
    (dolist (key '("RET" "<return>" "TAB" "<tab>" "<backtab>"))
      (define-key map (kbd key)
                  '(menu-item "Edit table" markdown-ts-prose-table-edit
                              :filter markdown-ts-prose--open-binding)))
    (define-key map [remap next-line]
                '(menu-item "Next row" markdown-ts-prose-table-move
                            :filter markdown-ts-prose--open-binding))
    (define-key map [remap previous-line]
                '(menu-item "Previous row" markdown-ts-prose-table-previous
                            :filter markdown-ts-prose--open-binding))
    map))

(defun markdown-ts-prose--reset ()
  (markdown-ts-prose--hide)
  (setq markdown-ts-prose--tty-indents nil)
  (save-restriction
    (widen)
    (markdown-ts-prose--clear (point-min) (point-max))
    (when markdown-ts-prose-mode
      (markdown-ts-prose--mark (point-min) (point-max))))
  (unless markdown-ts-prose-mode
    (when markdown-ts-prose--link (set-marker markdown-ts-prose--link nil))
    (when markdown-ts-prose-table--editing (set-marker markdown-ts-prose-table--editing nil))
    (setq markdown-ts-prose--link nil markdown-ts-prose-table--editing nil
          markdown-ts-prose-table--changes nil markdown-ts-prose-table--tail-edit nil))
  (markdown-ts-prose--update))

(defun markdown-ts-prose--leave ()
  (markdown-ts-prose-mode -1))

(defun markdown-ts-prose--indirect-change (beg end &rest _)
  "Invalidate changed text in the direct buffer, where the parser lives."
  (when-let* ((base (buffer-base-buffer)))
    (with-current-buffer base
      (when markdown-ts-prose-mode (markdown-ts-prose--mark beg end)))))

(defun markdown-ts-prose--fontify-clone (beg end &optional loudly)
  "Fontify shared text in its base buffer, which owns the Markdown parser."
  (with-current-buffer (buffer-base-buffer)
    (save-excursion
      (save-restriction
        (widen)
        (font-lock-fontify-region beg end loudly)))))

(defun markdown-ts-prose--detach-clone ()
  "Drop cloned display state without touching the original buffer's objects."
  ;; Overlay copies still point to the original table's views and label.
  ;; Discard the copies directly before normal mode cleanup follows them.
  (save-restriction
    (widen)
    (dolist (ov (overlays-in (point-min) (point-max)))
      (when (or (overlay-get ov 'markdown-ts-prose)
                (overlay-get ov 'markdown-ts-prose-row)
                (eq (overlay-get ov 'invisible) 'markdown-ts-prose-visible))
        (delete-overlay ov))))
  ;; The clone also inherits marker objects and mutable list spines.
  (setq markdown-ts-prose--reveal nil markdown-ts-prose-table--tables nil
        markdown-ts-prose--link nil markdown-ts-prose-table--editing nil
        face-remapping-alist (mapcar #'copy-sequence face-remapping-alist))
  (when (listp buffer-invisibility-spec)
    (setq buffer-invisibility-spec (copy-sequence buffer-invisibility-spec)))
  (setq-local font-lock-fontify-region-function #'markdown-ts-prose--fontify-clone)
  (markdown-ts-prose-mode -1)
  (add-hook 'after-change-functions #'markdown-ts-prose--indirect-change nil t))

(defconst markdown-ts-prose--hooks
  '((clone-indirect-buffer-hook markdown-ts-prose--detach-clone)
    (display-line-numbers-mode-hook markdown-ts-prose-table-refresh)
    (post-command-hook markdown-ts-prose--update)
    (pre-redisplay-functions markdown-ts-prose--redisplay)
    (isearch-update-post-hook markdown-ts-prose--search)
    (after-change-functions markdown-ts-prose--mark)
    (after-change-functions markdown-ts-prose-table-after-change)
    (outline-view-change-hook markdown-ts-prose-table-refresh)
    (text-scale-mode-hook markdown-ts-prose--reset)
    (change-major-mode-hook markdown-ts-prose--leave)
    (kill-buffer-hook markdown-ts-prose--leave)))

;;;###autoload
(define-minor-mode markdown-ts-prose-mode
  "Toggle in-place typography in a direct `markdown-ts-mode' buffer.
Move point into emphasis or inline code to reveal its markup.
Use `markdown-ts-prose-edit-link' to reveal a link destination.
Press RET or TAB on a rendered table to edit its Markdown source."
  :group 'markdown-ts-prose
  :lighter nil
  (cond
   ((and markdown-ts-prose-mode (not markdown-ts-prose--saved))
    (unless (and (eq major-mode 'markdown-ts-mode) (not (buffer-base-buffer))
                 (treesit-parser-list nil 'markdown))
      (setq markdown-ts-prose-mode nil)
      (user-error "Requires a direct markdown-ts-mode buffer"))
    (setq markdown-ts-prose--saved
          (list (face-remap-add-relative 'default 'markdown-ts-prose-default)
                visual-line-mode
                (mapcar (lambda (var) (list var (local-variable-p var) (symbol-value var)))
                        '(line-spacing word-wrap-by-category markdown-ts-hide-markup
                          markdown-ts-unordered-list-marker markdown-ts-table-auto-align))))
    (visual-line-mode 1)
    (setq-local line-spacing '(0.16 . 0.16)
                word-wrap-by-category t
                markdown-ts-table-auto-align (when (or (eq markdown-ts-table-auto-align t)
                                                       (memq 'transpose markdown-ts-table-auto-align))
                                               '(transpose))
                markdown-ts-unordered-list-marker '(("• " . "- ") ("◦ " . "- ")))
    (if markdown-ts-hide-markup (font-lock-flush) (markdown-ts-toggle-hide-markup))
    (add-function :around (local 'isearch-filter-predicate) #'markdown-ts-prose--filter-search)
    (dolist (hook markdown-ts-prose--hooks)
      (add-hook (car hook) (cadr hook) 80 t))
    (treesit-parser-add-notifier (car (treesit-parser-list nil 'markdown)) #'markdown-ts-prose--parsed)
    ;; Measure after other window hooks have applied the editor's fringes.
    (add-hook 'window-state-change-functions #'markdown-ts-prose--frame 10)
    (dolist (frame (delete-dups (mapcar #'window-frame (get-buffer-window-list nil nil t))))
      (markdown-ts-prose--frame frame (current-buffer)))
    (markdown-ts-prose--reset))
   ((and (not markdown-ts-prose-mode) markdown-ts-prose--saved)
    (remove-function (local 'isearch-filter-predicate) #'markdown-ts-prose--filter-search)
    (dolist (hook markdown-ts-prose--hooks)
      (remove-hook (car hook) (cadr hook) t))
    (when-let* (((not (buffer-base-buffer)))
                (parser (car (treesit-parser-list nil 'markdown))))
      (treesit-parser-remove-notifier parser #'markdown-ts-prose--parsed))
    (markdown-ts-prose--reset)
    (face-remap-remove-relative (car markdown-ts-prose--saved))
    (unless (cadr markdown-ts-prose--saved) (visual-line-mode -1))
    (let ((hidden markdown-ts-hide-markup))
      (dolist (entry (nth 2 markdown-ts-prose--saved))
        (if (cadr entry) (set (make-local-variable (car entry)) (nth 2 entry))
          (kill-local-variable (car entry))))
      (cond
       ;; Shared text properties belong to the base.  Only change how
       ;; the clone interprets them, without flushing its fontification.
       ((buffer-base-buffer)
        (unless markdown-ts-hide-markup
          (remove-from-invisibility-spec 'markdown-ts--markup)))
       ;; The native setter pushes a new invisibility entry on every enable.
       ((eq hidden markdown-ts-hide-markup) (font-lock-flush))
       (t (markdown-ts--set-hide-markup markdown-ts-hide-markup))))
    (setq markdown-ts-prose--saved nil markdown-ts-prose--dirty nil)
    (if (seq-some (lambda (buf) (buffer-local-value 'markdown-ts-prose-mode buf))
                  (buffer-list))
        (dolist (win (get-buffer-window-list nil nil t))
          (markdown-ts-prose--layout win))
      (remove-hook 'window-state-change-functions #'markdown-ts-prose--frame)
      ;; The last document may have been replaced before redisplay ran.
      ;; Release its window parameters, including any inherited by splits.
      (walk-windows
       (lambda (win)
         (when (and (not (frame-parent (window-frame win)))
                    (or (window-parameter win 'markdown-ts-prose)
                        (eq (window-parameter win 'min-margins) markdown-ts-prose--min-margins)))
           (markdown-ts-prose--layout win)))
       'no-minibuf t)))))

(provide 'markdown-ts-prose)
;;; markdown-ts-prose.el ends here
