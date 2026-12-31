;;; markdown-ts-prose-table.el --- Pixel-aligned Markdown tables -*- lexical-binding: t; -*-

;;; Commentary:

;; Render regular pipe tables for markdown-ts-prose-mode.  Each window gets
;; its own measurements.  Editing uses the underlying Markdown source.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'treesit)
(require 'outline)
(require 'subr-x)
(require 'markdown-ts-mode)

(defface markdown-ts-prose-table-header '((t :weight semi-bold))
  "Heading of a rendered table." :group 'markdown-ts-prose)
(defface markdown-ts-prose-table-rule '((t :underline t))
  "Rule under a logical table row." :group 'markdown-ts-prose)
(defface markdown-ts-prose-table-code '((t :inherit fixed-pitch))
  "Inline code in a rendered cell." :group 'markdown-ts-prose)

(defvar-local markdown-ts-prose-table--tables nil)
(defvar-local markdown-ts-prose-table--editing nil)
(defvar-local markdown-ts-prose-table--changes nil)
(defvar-local markdown-ts-prose-table--tail-edit nil)

(defun markdown-ts-prose-inline-text (node)
  "Render inline NODE for table cells and sticky headings."
  (let ((type (treesit-node-type node)))
    (pcase type
      ("emphasis_delimiter" "")
      ("backslash_escape" (substring (treesit-node-text node t) 1))
      ((or "entity_reference" "numeric_character_reference")
       (let* ((text (treesit-node-text node t))
              (decoded (ignore-errors (markdown-ts--decode-entity text))))
         (if (and decoded (not (string-match-p "[\n\r\t]" decoded))) decoded text)))
      ((or "uri_autolink" "email_autolink")
       (propertize (substring (treesit-node-text node t) 1 -1) 'face 'link))
      ("code_span"
       (propertize (buffer-substring-no-properties
                    (treesit-node-end (treesit-node-child node 0))
                    (treesit-node-start (treesit-node-child node -1)))
                   'face 'markdown-ts-prose-table-code))
      ((or "inline_link" "image" "full_reference_link" "collapsed_reference_link")
       (if-let* ((label (seq-find (lambda (child)
                                    (member (treesit-node-type child)
                                            '("link_text" "image_description")))
                                  (treesit-node-children node t))))
           (let ((text (markdown-ts-prose-inline-text label)))
             (add-face-text-property 0 (length text) 'link t text)
             text)
         (treesit-node-text node t)))
      ((or "inline" "link_text" "image_description" "strong_emphasis" "emphasis" "strikethrough")
       (let ((pos (treesit-node-start node)) parts)
         (dolist (child (treesit-node-children node t))
           (push (buffer-substring-no-properties pos (treesit-node-start child)) parts)
           (push (markdown-ts-prose-inline-text child) parts)
           (setq pos (treesit-node-end child)))
         (push (buffer-substring-no-properties pos (treesit-node-end node)) parts)
         (let ((text (apply #'concat (nreverse parts))))
           (when-let* ((face (pcase type
                               ("emphasis" 'italic) ("strong_emphasis" 'bold)
                               ("strikethrough" 'markdown-ts-strikethrough))))
             (add-face-text-property 0 (length text) face t text))
           text)))
      (_ (treesit-node-text node t)))))

(defun markdown-ts-prose-table--cell (node parser header)
  "Format NODE using PARSER, with the HEADER face if applicable."
  (let ((text (string-trim (treesit-node-text node t))))
    (when (string-match-p "[`*_~<&\\[\\\\]" text)
      (with-current-buffer (treesit-parser-buffer parser)
        (erase-buffer)
        (insert (string-replace "\\|" "|" text))
        (setq text (markdown-ts-prose-inline-text (treesit-parser-root-node parser)))))
    (add-face-text-property 0 (length text)
                            (if header 'markdown-ts-prose-table-header 'variable-pitch) t text)
    text))

(defun markdown-ts-prose-table--read (node)
  "Return row offsets and styled strings for NODE, or nil for irregular tables.
Keep offsets relative to the table so edits before it need no remeasurement."
  (let* ((origin (treesit-node-start node))
         (rows (treesit-node-children node t))
         (delimiter (cadr rows))
         (columns (and delimiter (not (treesit-node-check node 'has-error))
                       (treesit-node-children delimiter t)))
         (aligns (mapcar
                  (lambda (cell)
                    (let ((s (string-trim (treesit-node-text cell t))))
                      (when (string-suffix-p ":" s)
                        (if (string-prefix-p ":" s) 'center 'right))))
                  columns)))
    (when (and columns
               (member (treesit-node-type (treesit-node-parent node)) '("section" "document"))
               (cl-every (lambda (row) (= (length columns) (treesit-node-child-count row t)))
                         rows))
      (with-temp-buffer
        (let ((parser (treesit-parser-create 'markdown-inline)))
          (cons aligns
                (mapcar
                 (lambda (row)
                   ;; The grammar excludes indentation only from the header.
                   (list (if (eq row (car rows)) 0 (- (treesit-node-start row) origin))
                         (- (treesit-node-end row) origin)
                         (unless (eq row delimiter)
                           (mapcar (lambda (cell)
                                     (markdown-ts-prose-table--cell cell parser (eq row (car rows))))
                                   (treesit-node-children row t)))))
                 rows)))))))

(defun markdown-ts-prose-table--width (text)
  (string-pixel-width text (current-buffer)))

(defconst markdown-ts-prose-table--gap 24
  "Pixels between columns.  The outer edges align with the body text.")

(defun markdown-ts-prose-table--widths (data width)
  "Share WIDTH among the columns of DATA, capping short columns first."
  (let* ((count (length (car data)))
         (natural (make-vector count 0))
         (content (- width (* markdown-ts-prose-table--gap (1- count))))
         (available content)
         (remaining count))
    (dolist (row (cdr data))
      (cl-loop for cell in (nth 2 row) for i from 0 do
               (aset natural i (max (aref natural i) (markdown-ts-prose-table--width cell)))))
    (when (>= available (* (max 42 (* 3 (window-font-width))
                                  (markdown-ts-prose-table--width "中")) count))
      (dolist (size (sort (append natural nil) #'<))
        (when (and (> remaining 1) (< size (/ available remaining)))
          (cl-decf available size)
          (cl-decf remaining)))
      ;; Spread spare room across short tables too.  Distribute the pixel
      ;; remainder so the last column always ends at the document edge.
      (let* ((cap (/ available remaining))
             (widths (mapcar (lambda (size) (min cap size)) natural))
             (spare (- content (apply #'+ widths))))
        (cl-loop for size in widths for left downfrom count
                 for extra = (/ spare left)
                 do (cl-decf spare extra)
                 collect (+ size extra))))))

(defun markdown-ts-prose-table--fit (text start width)
  "Find the end of a WIDTH-pixel line in TEXT, advancing at least one character."
  ;; Bound the search to one line.  Measuring the whole remaining suffix
  ;; per line makes long URLs and other unbroken cells quadratic.
  (let* ((limit (length text))
         (lo start)
         (hi (min limit (+ start 16))))
    (while (and (< lo limit)
                (<= (markdown-ts-prose-table--width (substring text start hi)) width))
      (setq lo hi hi (min limit (+ lo (- lo start)))))
    (while (> (- hi lo) 1)
      (let ((mid (/ (+ lo hi) 2)))
        (if (<= (markdown-ts-prose-table--width (substring text start mid)) width)
            (setq lo mid)
          (setq hi mid))))
    (max (1+ start) lo)))

(defun markdown-ts-prose-table--wrap (text width)
  "Break TEXT at word or CJK boundaries, splitting long tokens as needed."
  (let ((start 0) (end (length text)) lines)
    (while (< start end)
      (let* ((fit (markdown-ts-prose-table--fit text start width))
             (cut fit))
        (when (< fit end)
          (while (and (> cut start)
                      (not (memq (aref text cut) '(?\s ?\t)))
                      (not (memq (aref text (1- cut)) '(?\s ?\t)))
                      (not (and (or (aref (char-category-set (aref text (1- cut))) ?|)
                                    (aref (char-category-set (aref text cut)) ?|))
                                (not (aref (char-category-set (aref text cut)) ?>))
                                (not (aref (char-category-set (aref text (1- cut))) ?<)))))
            (cl-decf cut))
          (when (= cut start)
            (setq cut (if-let* ((slash (cl-position ?/ text :start start :end fit :from-end t)))
                          (1+ slash) fit))))
        ;; Whitespace inside an inline code span can be the only break
        ;; opportunity.  Do not render that prefix as a separate empty line.
        (let ((line (string-trim-right (substring text start cut))))
          (unless (string-empty-p line) (push line lines)))
        (setq start (or (string-match-p "[^ \t]" text cut) end))))
    (or (nreverse lines) '(""))))

(defun markdown-ts-prose-table--space (x &optional first last)
  "Align to X, padding only the FIRST and LAST visual lines of a row.
Use the scaled window font, since relative space heights use the frame
font.  Reserve more descent because the rule sits above line spacing."
  (let ((height (when (or first last) (window-font-height))))
    (propertize " " 'display
                `(space :align-to (,x)
                        ,@(cond ((and first last) `(:height (,(round (* height 1.44))) :ascent 62))
                                (first `(:height (,(round (* height 1.05))) :ascent 85))
                                (last `(:height (,(round (* height 1.22))) :ascent 55)))))))

(defun markdown-ts-prose-table--row (cells widths aligns header)
  "Lay out CELLS at pixel stops.  Draw one rule after the last visual line."
  (let ((columns (cl-mapcar #'markdown-ts-prose-table--wrap cells widths))
        lines)
    (while (seq-some #'identity columns)
      (let ((x 0) parts)
        (cl-loop for col on columns for width in widths for align in aligns
                 for text = (or (pop (car col)) "")
                 for extra = (max 0 (- width (markdown-ts-prose-table--width text))) do
                 (push (markdown-ts-prose-table--space
                        (+ x (pcase align ('right extra) ('center (/ extra 2)) (_ 0)))) parts)
                 (push text parts)
                 (cl-incf x (+ width markdown-ts-prose-table--gap)))
        (let* ((last (not (seq-some #'identity columns)))
               (tail (markdown-ts-prose-table--space (- x markdown-ts-prose-table--gap)
                                                     (null lines) last))
               (line (apply #'concat (nreverse (cons tail parts)))))
          (when header
            (add-face-text-property 0 (length line) 'markdown-ts-prose-table-header t line))
          (when last
            ;; A link's own underline would otherwise interrupt the rule.
            (add-face-text-property 0 (length line) 'markdown-ts-prose-table-rule nil line))
          ;; The window already remaps default.  Adding it to the string
          ;; scales the drawn glyphs twice while the measured cells scale once.
          (push line lines))))
    (nreverse lines)))

(defun markdown-ts-prose-table--draw (table window width)
  "Create display overlays for TABLE in WINDOW at WIDTH."
  (let* ((data (overlay-get table 'data))
         (widths (markdown-ts-prose-table--widths data width))
         (origin (overlay-start table))
         overlays)
    (when widths
      ;; Include the hidden delimiter in the header display.  Hiding the
      ;; separator and its newline separately can give pixel scrolling a
      ;; zero-height predecessor at the first data row.
      (dolist (row (cons (cadr data) (cdddr data)))
        (pcase-let* ((`(,beg ,end ,cells) row)
                     (header (eq row (cadr data)))
                     (finish (if header (nth 1 (nth 2 data)) end))
                     (start (+ origin beg))
                     (lines (markdown-ts-prose-table--row cells widths (car data) header)))
          ;; Each visual line needs a distinct buffer position.  Embedded
          ;; newlines in one before-string make backward pixel motion land
          ;; at the source EOL and redisplay then snaps to the start.
          (while lines
            (let* ((line (pop lines))
                   (next (if lines (1+ start) (+ origin finish)))
                   (ov (make-overlay start next)))
              (overlay-put ov 'window window)
              (overlay-put ov 'markdown-ts-prose-row table)
              (put-text-property 0 1 'cursor t line)
              (overlay-put ov 'before-string line)
              (overlay-put ov 'display (if lines (string ?\n) '(space :width (1))))
              (push ov overlays)
              (setq start next))))))
    overlays))

(defun markdown-ts-prose-table--clear (table)
  (dolist (view (overlay-get table 'views))
    (mapc #'delete-overlay (cddr view)))
  (overlay-put table 'views nil))

(defun markdown-ts-prose-table-remove (table)
  (markdown-ts-prose-table--clear table)
  (setq markdown-ts-prose-table--tables (delq table markdown-ts-prose-table--tables))
  (delete-overlay table))

(defun markdown-ts-prose-table-add (node)
  (let ((table (make-overlay (treesit-node-start node) (treesit-node-end node))))
    (overlay-put table 'markdown-ts-prose 'table)
    (push table markdown-ts-prose-table--tables)))

(defun markdown-ts-prose-table--at (pos)
  (seq-find (lambda (ov) (eq (overlay-get ov 'markdown-ts-prose) 'table))
            (overlays-at (if (and (= pos (point-max)) (> pos (point-min))
                                  (not (eq (char-before pos) ?\n)))
                             (1- pos) pos))))

(defun markdown-ts-prose-table-refresh ()
  (when markdown-ts-prose-table--tables
    (save-restriction
      (widen)
      (markdown-ts-prose-table--refresh-views))))

(defun markdown-ts-prose-table--refresh-views ()
  "Reuse each window's rendered rows until its width or typography changes."
  (let ((windows (get-buffer-window-list nil nil t)))
    (dolist (table markdown-ts-prose-table--tables)
      (let ((views (overlay-get table 'views))
            (start (overlay-start table)))
        (dolist (view views)
          (unless (memq (car view) windows)
            (mapc #'delete-overlay (cddr view))
            (setq views (delq view views))))
        (if (or (and markdown-ts-prose-table--editing
                     (eq table (markdown-ts-prose-table--at markdown-ts-prose-table--editing)))
                (outline-invisible-p start))
            (markdown-ts-prose-table--clear table)
          (dolist (win windows)
            (when (display-graphic-p (window-frame win))
              (with-selected-window win
                ;; Allow room for the cursor stop, bar cursor and rounding.
                (let* ((width (- (window-body-width win t) (line-number-display-width t) 4))
                       (key (list width (window-font-width win) (window-font-height win)
                                  (bound-and-true-p text-scale-mode-amount)))
                       (view (assq win views)))
                  (unless (equal key (cadr view))
                    (when view
                      (mapc #'delete-overlay (cddr view))
                      (setq views (delq view views)))
                    (unless (overlay-get table 'data)
                      (let ((node (treesit-parent-until
                                   (treesit-node-at start 'markdown) "^pipe_table$" t)))
                        (when node (overlay-put table 'data (markdown-ts-prose-table--read node)))))
                    (push (cons win (cons key (and (overlay-get table 'data)
                                                  (markdown-ts-prose-table--draw table win width))))
                          views))))))
          (overlay-put table 'views views))))))

(defun markdown-ts-prose-table--rendered (pos)
  (and (eq (current-buffer) (window-buffer))
       (or (get-char-property pos 'markdown-ts-prose-row (selected-window))
           (and (> pos (point-min)) (not (eq (char-before pos) ?\n))
                (get-char-property (1- pos) 'markdown-ts-prose-row (selected-window))))))

(defun markdown-ts-prose-table-move (count)
  "Move COUNT rendered rows, skipping the hidden delimiter line."
  (interactive "^p")
  (let ((step (if (< count 0) -1 1)))
    (dotimes (_ (abs count))
      (if-let* ((table (markdown-ts-prose-table--rendered (point))))
          (let ((delimiter (nth 2 (overlay-get table 'data))))
            (forward-line step)
            (when (= (point) (+ (overlay-start table) (car delimiter)))
              (forward-line step)))
        (line-move step)))))

(defun markdown-ts-prose-table-previous (count)
  "Move back COUNT rendered rows."
  (interactive "^p")
  (markdown-ts-prose-table-move (- count)))

(defun markdown-ts-prose-table-skip-delimiter (previous)
  "Keep motion from PREVIOUS off an invisible separator row."
  (when-let* ((table (markdown-ts-prose-table--rendered (point)))
              (delimiter (nth 2 (overlay-get table 'data)))
              ((= (pos-bol) (+ (overlay-start table) (car delimiter)))))
    (if (< (point) previous)
        (goto-char (1- (pos-bol)))
      (forward-line 1))))

(defun markdown-ts-prose-table--track (table)
  (setq markdown-ts-prose-table--editing
        (set-marker (or markdown-ts-prose-table--editing (make-marker)) (overlay-start table))))

(defun markdown-ts-prose-table-edit ()
  "Open the entire table at point, handing subsequent keys to Markdown."
  (interactive)
  (when-let* ((table (markdown-ts-prose-table--at (point))))
    (markdown-ts-prose-table--track table)
    (markdown-ts-prose-table--clear table)))

(defun markdown-ts-prose-table-after-change (beg end old)
  ;; Newest first.  Two live markers per edit would make bulk edits quadratic.
  (push (list beg end old) markdown-ts-prose-table--changes))

(defun markdown-ts-prose-table--touched-p (changes start limit)
  "Check for edits in [START, LIMIT), or a final row edit when LIMIT is nil.
Walk edits backwards, translating the target into each earlier coordinate
system.  Edits following the target cannot shift it."
  (cl-loop for (beg end old) in changes
           for shift = (- old (- end beg))
           thereis
           (cond
            ((< end start)
             (cl-incf start shift)
             (when limit (cl-incf limit shift))
             nil)
            (limit (< beg limit))
            ((= end start)
             (or (and (< beg end) (eolp))
                 (and (= beg end) (> old 0)))))))

(defun markdown-ts-prose-table-reconcile ()
  "Keep a rebuilt table editable while typing or repairing its syntax."
  (when-let* ((changes markdown-ts-prose-table--changes))
    (setq markdown-ts-prose-table--changes nil markdown-ts-prose-table--tail-edit nil)
    (if-let* ((table (markdown-ts-prose-table--at (point))))
        (when (markdown-ts-prose-table--touched-p changes (overlay-start table) (overlay-end table))
          (markdown-ts-prose-table--track table))
      (when-let* (((and (bolp) (> (point) (point-min))))
                  (previous (markdown-ts-prose-table--at (1- (point))))
                  ((= (point) (overlay-end previous)))
                  ((markdown-ts-prose-table--touched-p changes (point) nil)))
        (setq markdown-ts-prose-table--tail-edit t)
        (markdown-ts-prose-table--track previous)))))

(defun markdown-ts-prose-table-leave ()
  (when markdown-ts-prose-table--editing
    (let ((table (markdown-ts-prose-table--at markdown-ts-prose-table--editing)))
      (unless (and table
                   (or (eq table (markdown-ts-prose-table--at (point)))
                       ;; Inserting or deleting a final row can leave point just past the table.
                       (and markdown-ts-prose-table--tail-edit (= (point) (overlay-end table)))))
        (set-marker markdown-ts-prose-table--editing nil)
        (setq markdown-ts-prose-table--editing nil)
        (markdown-ts-prose-table-refresh))))
  (setq markdown-ts-prose-table--tail-edit nil))

(provide 'markdown-ts-prose-table)
;;; markdown-ts-prose-table.el ends here
