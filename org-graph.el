;;; org-graph.el --- Visualize org-mode headings as Mind Map or WBS -*- lexical-binding: t -*-

;; Author: org-graph
;; Version: 0.6.0
;; Package-Requires: ((emacs "27.1") (org "9.0"))
;; Keywords: org, visualization, mindmap, wbs
;; URL: https://github.com/example/org-graph

;;; Commentary:
;;
;; Global minor mode that displays a live SVG diagram beside every org buffer.
;; The diagram tracks point: heading highlight, fold state, and top-level tree
;; all update in real time.
;;
;; Toggle:  M-x org-graph-global-mode
;;
;; Keys (display buffer):  m/w view  +/-/0 zoom  r refresh  e/s export  q quit  ? help

;;; Code:

(require 'org)
(require 'svg)
(require 'dom)
(require 'cl-lib)

;;;; ── Customization ───────────────────────────────────────────────

(defgroup org-graph nil
  "Live org-mode heading visualizer (Mind Map / WBS)."
  :group 'org
  :prefix "org-graph-")

(defcustom org-graph-default-view 'mindmap
  "Default diagram type: `mindmap' or `wbs'."
  :type '(choice (const mindmap) (const wbs))
  :group 'org-graph)

(defcustom org-graph-node-font-size 13
  "Font size (px) for node labels."
  :type 'integer :group 'org-graph)

(defcustom org-graph-node-font-family "Sans-Serif"
  "Font family for node labels."
  :type 'string :group 'org-graph)

(defcustom org-graph-node-h-padding 14
  "Horizontal padding (px) inside each node box."
  :type 'integer :group 'org-graph)

(defcustom org-graph-node-v-padding 8
  "Vertical padding (px) inside each node box."
  :type 'integer :group 'org-graph)

(defcustom org-graph-level-gap 80
  "Gap (px) between tree levels."
  :type 'integer :group 'org-graph)

(defcustom org-graph-sibling-gap 16
  "Minimum gap (px) between sibling subtrees."
  :type 'integer :group 'org-graph)

(defcustom org-graph-level-colors
  '("#4C72B0" "#DD8452" "#55A868" "#C44E52"
    "#8172B3" "#937860" "#DA8BC3" "#8C8C8C"
    "#CCB974" "#64B5CD")
  "Node fill colours, cycled by depth."
  :type '(repeat string) :group 'org-graph)

(defcustom org-graph-background-color "#1E1E2E"
  "SVG canvas background colour."
  :type 'string :group 'org-graph)

(defcustom org-graph-edge-color "#6E6E99"
  "Connector line colour."
  :type 'string :group 'org-graph)

(defcustom org-graph-node-text-color "#FFFFFF"
  "Node label text colour."
  :type 'string :group 'org-graph)

(defcustom org-graph-highlight-color "#FFFFFF"
  "Highlight ring colour for the active node."
  :type 'string :group 'org-graph)

(defcustom org-graph-export-directory "~/"
  "Default directory for SVG/PNG exports."
  :type 'directory :group 'org-graph)

;;;; ── Node data structure ─────────────────────────────────────────

(cl-defstruct org-graph-node
  title      ; heading text, truncated to 60 chars
  depth      ; 0 = root
  pos        ; buffer position of the heading line
  children   ; list of child org-graph-nodes
  x y w h)   ; set by the layout pass

;;;; ── Org-mode parsing ────────────────────────────────────────────

(defun org-graph--truncate (str max)
  "Return STR truncated to MAX chars with a trailing … if needed."
  (if (> (length str) max)
      (concat (substring str 0 (1- max)) "…")
    str))

(defun org-graph--top-heading-point ()
  "Buffer position of the level-1 ancestor heading of point."
  (save-excursion
    (unless (org-at-heading-p) (org-back-to-heading t))
    (while (> (org-current-level) 1) (outline-up-heading 1 t))
    (point)))

(defun org-graph--heading-pos-at-point ()
  "Buffer position of the heading at or enclosing point, or nil."
  (when (ignore-errors (save-excursion (org-back-to-heading t) t))
    (save-excursion (org-back-to-heading t) (point))))

(defun org-graph--child-markers ()
  "Markers for the direct visible children of the heading at point.
Returns nil when the subtree is folded."
  (save-excursion
    (when (and (org-goto-first-child) (not (org-invisible-p)))
      (cl-loop collect (point-marker) while (org-goto-sibling)))))

(defun org-graph--parse-tree-at (point)
  "Parse the top-level subtree containing POINT; return root `org-graph-node'.
Iterative (explicit stack) to handle arbitrarily deep trees."
  (save-excursion
    (goto-char (org-graph--top-heading-point))
    (let* ((root  (make-org-graph-node
                   :title (org-graph--truncate (org-get-heading t t t t) 60)
                   :depth 0 :pos (point) :children nil))
           (stack (list (cons root (org-graph--child-markers)))))
      (while stack
        (pcase-let ((`(,parent . ,markers) (car stack)))
          (if (null markers)
              (pop stack)
            (let* ((m     (pop (cdar stack)))
                   (child (save-excursion
                            (goto-char m) (set-marker m nil)
                            (make-org-graph-node
                             :title (org-graph--truncate (org-get-heading t t t t) 60)
                             :depth (1+ (org-graph-node-depth parent))
                             :pos   (point) :children nil))))
              (setf (org-graph-node-children parent)
                    (nconc (org-graph-node-children parent) (list child)))
              (when-let* ((gc (save-excursion
                                (goto-char (org-graph-node-pos child))
                                (org-graph--child-markers))))
                (push (cons child gc) stack))))))
      root)))

;;;; ── Tree traversal ─────────────────────────────────────────────

(defun org-graph--walk (node fn)
  "Call FN on NODE and every descendant (iterative pre-order DFS)."
  (let ((stack (list node)))
    (while stack
      (let ((n (pop stack)))
        (funcall fn n)
        (dolist (c (reverse (org-graph-node-children n)))
          (push c stack))))))

(defun org-graph--walk-collect (node pred)
  "First node in NODE's tree satisfying PRED, or nil."
  (let ((stack (list node)) result)
    (while (and stack (not result))
      (let ((n (pop stack)))
        (if (funcall pred n)
            (setq result n)
          (dolist (c (org-graph-node-children n)) (push c stack)))))
    result))

(defun org-graph--post-order-cache (node leaf-fn branch-fn)
  "Hash-table of bottom-up values for every node in NODE's tree.
Leaves: (LEAF-FN node).  Internal nodes: (BRANCH-FN node cache)."
  (let ((cache (make-hash-table :test 'eq))
        (stack1 (list node)) stack2)
    (while stack1
      (let ((n (pop stack1)))
        (push n stack2)
        (dolist (c (org-graph-node-children n)) (push c stack1))))
    (while stack2
      (let ((n (pop stack2)))
        (puthash n (if (org-graph-node-children n)
                       (funcall branch-fn n cache)
                     (funcall leaf-fn n))
                 cache)))
    cache))

;;;; ── Layout – shared ────────────────────────────────────────────

(defun org-graph--text-pixel-width (str font-size)
  "Estimate the rendered pixel width of STR at FONT-SIZE.
 For CJK characters (wide chars) use a factor of 1.0;
 for ASCII/Latin use 0.62."
  (let ((width 0.0))
    (mapc (lambda (ch)
            (cl-incf width
                     (if (or (and (>= ch #x4E00) (<= ch #x9FFF))   ; CJK Unified
                             (and (>= ch #x3000) (<= ch #x303F))   ; CJK Symbols
                             (and (>= ch #xFF00) (<= ch #xFFEF))   ; Fullwidth
                             (and (>= ch #x3400) (<= ch #x4DBF))   ; CJK Extension A
                             (and (>= ch #x20000) (<= ch #x2A6DF)) ; CJK Extension B
                             (and (>= ch #xF900) (<= ch #xFAFF))   ; CJK Compat
                             (and (>= ch #x2E80) (<= ch #x2EFF))   ; CJK Radicals
                             (and (>= ch #x31C0) (<= ch #x31EF))   ; CJK Strokes
                             (and (>= ch #xAC00) (<= ch #xD7AF))   ; Hangul
                             (and (>= ch #x3040) (<= ch #x30FF)))  ; Hiragana/Katakana
                         (* font-size 1.24)
                       (* font-size 0.62))))
          str)
    width))

(defun org-graph--assign-sizes (root)
  "Set :w and :h on ROOT and all descendants based on label length."
  (org-graph--walk root
   (lambda (n)
     (setf (org-graph-node-w n)
           (max 60 (+ (org-graph--text-pixel-width
                       (org-graph-node-title n)
                       org-graph-node-font-size)
                      (* 2 org-graph-node-h-padding)))
           (org-graph-node-h n)
           (max 28 (+ org-graph-node-font-size
                      (* 2 org-graph-node-v-padding)))))))

(defun org-graph--normalize (root margin)
  "Translate all nodes so the top-left corner lands at (MARGIN, MARGIN)."
  (let ((min-x most-positive-fixnum) (min-y most-positive-fixnum))
    (org-graph--walk root (lambda (n)
                            (setq min-x (min min-x (org-graph-node-x n))
                                  min-y (min min-y (org-graph-node-y n)))))
    (let ((dx (- margin min-x)) (dy (- margin min-y)))
      (org-graph--walk root (lambda (n)
                              (cl-incf (org-graph-node-x n) dx)
                              (cl-incf (org-graph-node-y n) dy))))))

(defun org-graph--bounding-box (root margin)
  "Return (width . height) of the laid-out tree with MARGIN padding."
  (let ((max-x 0) (max-y 0))
    (org-graph--walk root
                     (lambda (n)
                       (setq max-x (max max-x (+ (org-graph-node-x n) (org-graph-node-w n)))
                             max-y (max max-y (+ (org-graph-node-y n) (org-graph-node-h n))))))
    (cons (+ max-x margin) (+ max-y margin))))

(defun org-graph--subtree-span (node dim-fn)
  "Pixel span of NODE's subtree along the dimension returned by DIM-FN.
Computed bottom-up; DIM-FN is `org-graph-node-w' (WBS) or `org-graph-node-h' (mind-map)."
  (gethash node
           (org-graph--post-order-cache
            node dim-fn
            (lambda (n cache)
              (let ((ch (org-graph-node-children n)))
                (max (funcall dim-fn n)
                     (+ (* (1- (length ch)) org-graph-sibling-gap)
                        (cl-reduce #'+ ch :key (lambda (c) (gethash c cache 0))))))))))

;;;; ── Layout – WBS ───────────────────────────────────────────────

(defun org-graph--wbs-span (node)
  "Total horizontal span (px) of NODE's subtree."
  (org-graph--subtree-span node #'org-graph-node-w))

(defun org-graph--layout-wbs (root)
  "Assign WBS positions to ROOT's tree.  Returns (width . height)."
  (org-graph--assign-sizes root)
  ;; BFS queue entries: (node center-x top-y row-height)
  (let* ((row-h (+ (org-graph-node-h root) 40))
         (queue (list (list root (/ (float (max (org-graph--wbs-span root) 400)) 2) 40 row-h))))
    (while queue
      (pcase-let ((`(,node ,cx ,y ,row-h) (pop queue)))
        (setf (org-graph-node-x node) (- cx (/ (float (org-graph-node-w node)) 2))
              (org-graph-node-y node) y)
        (let* ((ch      (org-graph-node-children node))
               (child-y (+ y (org-graph-node-h node) row-h))
               (cur-x   (- cx (/ (float (if ch
                                            (+ (* (1- (length ch)) org-graph-sibling-gap)
                                               (cl-reduce #'+ ch :key #'org-graph--wbs-span))
                                          0))
                                 2))))
          (dolist (c ch)
            (let ((sw (org-graph--wbs-span c)))
              (push (list c (+ cur-x (/ (float sw) 2)) child-y row-h) queue)
              (cl-incf cur-x (+ sw org-graph-sibling-gap))))))))
  (org-graph--normalize root 20)
  (org-graph--bounding-box root 20))

;;;; ── Layout – Mind Map ──────────────────────────────────────────

(defun org-graph--mm-span (node)
  "Total vertical span (px) of NODE's subtree."
  (org-graph--subtree-span node #'org-graph-node-h))

(defun org-graph--layout-mindmap (root)
  "Assign mind-map positions to ROOT's tree.  Returns (width . height).
Children are split evenly left/right of the root node."
  (org-graph--assign-sizes root)
  (setf (org-graph-node-x root) 400
        (org-graph-node-y root) (- 400 (/ (float (org-graph-node-h root)) 2)))
  (let* ((ch    (org-graph-node-children root))
         (split (ceiling (/ (length ch) 2.0)))
         ;; BFS queue entries: (children start-x center-y side)
         (queue (delq nil
                      (list (when ch
                              (list (cl-subseq ch 0 split)
                                    (+ 400 (org-graph-node-w root) org-graph-level-gap)
                                    400 'right))
                            (when (> (length ch) split)
                              (list (cl-subseq ch split)
                                    (- 400 org-graph-level-gap)
                                    400 'left))))))
    (while queue
      (pcase-let ((`(,children ,start-x ,center-y ,side) (pop queue)))
        (let* ((total-h (+ (* (1- (length children)) org-graph-sibling-gap)
                           (cl-reduce #'+ children :key #'org-graph--mm-span)))
               (cur-y   (- center-y (/ (float total-h) 2))))
          (dolist (c children)
            (let* ((sh     (org-graph--mm-span c))
                   (c-cy   (+ cur-y (/ (float sh) 2)))
                   (node-x (if (eq side 'right) start-x
                             (- start-x (org-graph-node-w c))))
                   (next-x (if (eq side 'right)
                               (+ node-x (org-graph-node-w c) org-graph-level-gap)
                             (- node-x org-graph-level-gap))))
              (setf (org-graph-node-x c) node-x
                    (org-graph-node-y c) (- c-cy (/ (float (org-graph-node-h c)) 2)))
              (cl-incf cur-y (+ sh org-graph-sibling-gap))
              (when (org-graph-node-children c)
                (push (list (org-graph-node-children c) next-x c-cy side) queue))))))))
  (org-graph--normalize root 20)
  (org-graph--bounding-box root 20))

;;;; ── Colour helpers ─────────────────────────────────────────────

(defun org-graph--level-color (depth)
  "Fill colour for DEPTH, cycling through `org-graph-level-colors'."
  (nth (mod depth (length org-graph-level-colors)) org-graph-level-colors))

(defun org-graph--darken (hex factor)
  "Darken HEX colour by FACTOR (0–1)."
  (cl-flet ((ch (s) (string-to-number (substring hex s (+ s 2)) 16)))
    (format "#%02x%02x%02x"
            (round (* (ch 1) (- 1.0 factor)))
            (round (* (ch 3) (- 1.0 factor)))
            (round (* (ch 5) (- 1.0 factor))))))

;;;; ── SVG rendering ──────────────────────────────────────────────

(defsubst org-graph--node-cx (n)
  (+ (org-graph-node-x n) (/ (float (org-graph-node-w n)) 2)))
(defsubst org-graph--node-cy (n)
  (+ (org-graph-node-y n) (/ (float (org-graph-node-h n)) 2)))

(defun org-graph--render-edges (g root)
  "Append Bézier <path> edges for ROOT's tree into SVG group G."
  (org-graph--walk root
   (lambda (node)
     (let ((pcx (org-graph--node-cx node))
           (pcy (org-graph--node-cy node)))
       (dolist (c (org-graph-node-children node))
         (let ((mx (/ (+ pcx (org-graph--node-cx c)) 2.0)))
           (dom-append-child g
             (dom-node 'path
                       `((d             . ,(format "M%g %g C%g %g,%g %g,%g %g"
                                                   pcx pcy mx pcy
                                                   mx  (org-graph--node-cy c)
                                                   (org-graph--node-cx c)
                                                   (org-graph--node-cy c)))
                         (fill         . "none")
                         (stroke       . ,org-graph-edge-color)
                         (stroke-width . "1.5")
                         (opacity      . "0.75"))))))))))

(defun org-graph--render-nodes (g root active-pos)
  "Append <rect>+<text> nodes for ROOT's tree into SVG group G.
Highlights the node whose :pos equals ACTIVE-POS (nil = no highlight)."
  (org-graph--walk root
   (lambda (node)
     (let* ((x     (org-graph-node-x node))
            (y     (org-graph-node-y node))
            (w     (org-graph-node-w node))
            (h     (org-graph-node-h node))
            (depth (org-graph-node-depth node))
            (fill  (org-graph--level-color depth))
            (active (and active-pos (eql (org-graph-node-pos node) active-pos))))
       (dom-append-child g          ; shadow
         (dom-node 'rect `((x . ,(+ x 3)) (y . ,(+ y 3))
                           (width . ,w) (height . ,h)
                           (rx . "6") (ry . "6") (fill . "#00000044"))))
       (when active                  ; glow ring
         (dom-append-child g
           (dom-node 'rect `((x . ,(- x 4))    (y . ,(- y 4))
                             (width . ,(+ w 8)) (height . ,(+ h 8))
                             (rx . "9") (ry . "9") (fill . "none")
                             (stroke . ,org-graph-highlight-color)
                             (stroke-width . "2.5") (opacity . "0.9")))))
       (dom-append-child g          ; body
         (dom-node 'rect `((x . ,x) (y . ,y) (width . ,w) (height . ,h)
                           (rx . "6") (ry . "6") (fill . ,fill)
                           (stroke . ,(if active org-graph-highlight-color
                                        (org-graph--darken fill 0.3)))
                           (stroke-width . ,(if active "2" "1.5")))))
       (dom-append-child g          ; label
         (dom-node 'text
                   `((x . ,(format "%g" (org-graph--node-cx node)))
                     (y . ,(format "%g" (org-graph--node-cy node)))
                     (text-anchor . "middle") (dominant-baseline . "central")
                     (font-family . ,org-graph-node-font-family)
                     (font-size   . ,(number-to-string org-graph-node-font-size))
                     (font-weight . ,(if (or (= depth 0) active) "bold" "normal"))
                     (fill        . ,org-graph-node-text-color))
                   (org-graph-node-title node)))))))

(defun org-graph--make-svg (root view zoom active-pos)
  "Render ROOT as an SVG DOM.
VIEW is `mindmap' or `wbs'; ZOOM scales the diagram; ACTIVE-POS highlights a node."
  (let* ((bb    (if (eq view 'wbs) (org-graph--layout-wbs root)
                  (org-graph--layout-mindmap root)))
         (bar-h 26)
         (svg-w (round (* (car bb) zoom)))
         (svg-h (round (+ (* (cdr bb) zoom) bar-h)))
         (svg   (svg-create svg-w svg-h))
         (eg    (dom-node 'g nil))
         (ng    (dom-node 'g nil))
         (active-title (when-let* ((n (and active-pos
                                           (org-graph--walk-collect
                                            root (lambda (n)
                                                   (eql (org-graph-node-pos n) active-pos))))))
                         (org-graph-node-title n)))
         (node-count (let ((c 0))
                       (org-graph--walk root (lambda (_) (cl-incf c))) c)))
    (dom-append-child svg                ; canvas background
      (dom-node 'rect `((x . 0) (y . 0) (width . ,svg-w) (height . ,svg-h)
                        (fill . ,org-graph-background-color))))
    (dom-append-child svg                ; title bar background
      (dom-node 'rect `((x . 0) (y . 0) (width . ,svg-w) (height . ,bar-h)
                        (fill . "#2A2A3E"))))
    (dom-append-child svg                ; status text
      (dom-node 'text
                `((x . 8) (y . 17) (font-family . ,org-graph-node-font-family)
                  (font-size . "11") (fill . "#9999BB"))
                (format "org-graph · %s · zoom %d%% · %d nodes%s"
                        (if (eq view 'wbs) "WBS" "Mind Map")
                        (round (* zoom 100)) node-count
                        (if active-title (format " · ▶ %s" active-title) ""))))
    (org-graph--render-edges eg root)
    (org-graph--render-nodes ng root active-pos)
    (dom-append-child svg
      (dom-node 'g `((transform . ,(format "translate(0,%d) scale(%g)" bar-h zoom)))
                eg ng))
    svg))

;;;; ── Display buffer (org-graph-view-mode) ───────────────────────

(defconst org-graph--display-buffer "*org-graph*"
  "Name of the SVG display buffer.")

(defvar-local org-graph--view       'mindmap "Current diagram type.")
(defvar-local org-graph--zoom       1.0      "Current zoom factor.")
(defvar-local org-graph--org-buffer nil      "Org buffer being tracked.")
(defvar-local org-graph--top-point  nil      "Top-heading position last rendered.")

(defvar org-graph-view-mode-map
  (let ((map (make-sparse-keymap)))
    (dolist (b '(("q" . org-graph-view-quit)    ("r" . org-graph-view-refresh)
                 ("+" . org-graph-view-zoom-in) ("=" . org-graph-view-zoom-in)
                 ("-" . org-graph-view-zoom-out)("0" . org-graph-view-zoom-reset)
                 ("m" . org-graph-view-mindmap) ("w" . org-graph-view-wbs)
                 ("e" . org-graph-view-export-svg) ("s" . org-graph-view-export-png)
                 ("?" . org-graph-view-help)))
      (define-key map (kbd (car b)) (cdr b)))
    map)
  "Keymap for `org-graph-view-mode'.")

(define-derived-mode org-graph-view-mode special-mode "Org-Graph"
  "Major mode for the org-graph SVG display buffer.
\\{org-graph-view-mode-map}"
  :group 'org-graph
  (setq truncate-lines t))

(defun org-graph--display-buffer ()
  "Return the display buffer, creating and initialising it if needed."
  (let ((buf (get-buffer-create org-graph--display-buffer)))
    (with-current-buffer buf
      (unless (eq major-mode 'org-graph-view-mode)
        (org-graph-view-mode)
        (setq org-graph--view org-graph-default-view
              org-graph--zoom 1.0)))
    buf))

(defun org-graph--redraw (org-buf top-point active-pos)
  "Parse ORG-BUF at TOP-POINT and refresh the display buffer.
ACTIVE-POS is the heading position to highlight, or nil."
  (let* ((root (with-current-buffer org-buf (org-graph--parse-tree-at top-point)))
         (buf  (org-graph--display-buffer)))
    (with-current-buffer buf
      (setq org-graph--org-buffer org-buf
            org-graph--top-point  top-point)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "\n")
        (insert-image (svg-image (org-graph--make-svg root org-graph--view
                                                       org-graph--zoom active-pos)
                                 :scale 1.0))
        (insert "\n\n"
                (propertize
                 "  [m/w] view  [+/-/0] zoom  [r] refresh  [e/s] export  [q] quit  [?] help"
                 'face '(:foreground "#777799" :height 0.82)))
        (goto-char (point-min))))))

;;;; ── Hook machinery ─────────────────────────────────────────────

(defvar org-graph--in-hook nil
  "Non-nil while an org-graph hook is running; prevents re-entrant redraws.")

(defvar-local org-graph--last-top-point nil
  "Top-heading position from the previous `post-command-hook' run.
Buffer-local so each org buffer tracks its own state.")

(defun org-graph--post-command ()
  "Redraw after each command: full redraw on tree change, highlight-only otherwise."
  (when (and (not org-graph--in-hook)
             (derived-mode-p 'org-mode)
             (ignore-errors (save-excursion (org-back-to-heading t) t)))
    (let ((org-graph--in-hook t)
          (top    (org-graph--top-heading-point))
          (active (org-graph--heading-pos-at-point)))
      (cond
       ((not (equal top org-graph--last-top-point))   ; new tree or first visit
        (setq org-graph--last-top-point top)
        (org-graph--redraw (current-buffer) top active)
        (unless (get-buffer-window org-graph--display-buffer)
          (display-buffer (org-graph--display-buffer)
                          '(display-buffer-use-some-window (inhibit-same-window . t)))))
       ((let ((disp (get-buffer org-graph--display-buffer))) ; same tree, update highlight
          (and disp (buffer-live-p disp)
               (eq (buffer-local-value 'org-graph--org-buffer disp) (current-buffer))))
        (org-graph--redraw (current-buffer) top active))))))

(defun org-graph--buffer-switch (&rest _)
  "Reset state on window/buffer switch, triggering a full redraw on next command."
  (unless org-graph--in-hook
    (when (derived-mode-p 'org-mode)
      (setq org-graph--last-top-point nil)
      (let ((org-graph--in-hook t))
        (org-graph--post-command)))))

(define-minor-mode org-graph--local-mode
  "Internal: attach fold-change hooks to the current org buffer."
  :lighter nil
  (if org-graph--local-mode
      (progn
        (add-hook 'org-cycle-hook           #'org-graph--post-command nil t)
        (add-hook 'outline-view-change-hook #'org-graph--post-command nil t))
    (remove-hook 'org-cycle-hook           #'org-graph--post-command t)
    (remove-hook 'outline-view-change-hook #'org-graph--post-command t)))

(defun org-graph--local-mode-maybe ()
  "Enable `org-graph--local-mode' when visiting a new org buffer."
  (when org-graph-global-mode (org-graph--local-mode 1)))

;;;; ── Global mode ────────────────────────────────────────────────

;;;###autoload
(defvar org-graph-global-mode nil
  "Non-nil when `org-graph-global-mode' is enabled.")

(defun org-graph--set-global-hooks (enable)
  "Register (ENABLE non-nil) or deregister the global org-graph hooks."
  (let ((fn (if enable #'add-hook #'remove-hook)))
    (funcall fn 'post-command-hook                 #'org-graph--post-command)
    (funcall fn 'window-buffer-change-functions    #'org-graph--buffer-switch)
    (funcall fn 'window-selection-change-functions #'org-graph--buffer-switch)
    (funcall fn 'org-mode-hook                     #'org-graph--local-mode-maybe)))

;;;###autoload
(defun org-graph-global-mode (&optional arg)
  "Toggle the live SVG org diagram globally.
With prefix ARG, enable if positive, disable otherwise."
  (interactive (list (or current-prefix-arg 'toggle)))
  (let ((enable (cond ((eq arg 'toggle) (not org-graph-global-mode))
                      (arg              (> (prefix-numeric-value arg) 0))
                      (t                (not org-graph-global-mode)))))
    (setq org-graph-global-mode enable)
    (org-graph--set-global-hooks enable)
    (dolist (buf (buffer-list))
      (with-current-buffer buf
        (when (derived-mode-p 'org-mode)
          (org-graph--local-mode (if enable 1 -1)))))
    (if enable
        (progn (org-graph--post-command)
               (message "org-graph-global-mode enabled"))
      (when-let* ((buf (get-buffer org-graph--display-buffer)))
        (with-current-buffer buf (setq org-graph--org-buffer nil)))
      (message "org-graph-global-mode disabled"))))

;;;; ── Display buffer commands ────────────────────────────────────

(defun org-graph-view-quit ()
  "Close the org-graph display buffer."
  (interactive) (quit-window t))

(defun org-graph--view-redraw ()
  "Re-parse and redraw from inside the display buffer."
  (when (and org-graph--org-buffer (buffer-live-p org-graph--org-buffer))
    (org-graph--redraw org-graph--org-buffer org-graph--top-point
                       (with-current-buffer org-graph--org-buffer
                         (org-graph--heading-pos-at-point)))))

(defun org-graph-view-refresh ()
  "Re-parse the org source and refresh the diagram."
  (interactive) (org-graph--view-redraw) (message "org-graph: refreshed"))

(defun org-graph-view-zoom-in ()
  "Zoom in by 15%."
  (interactive)
  (setq org-graph--zoom (min 5.0 (* org-graph--zoom 1.15)))
  (org-graph--view-redraw))

(defun org-graph-view-zoom-out ()
  "Zoom out by 15%."
  (interactive)
  (setq org-graph--zoom (max 0.2 (/ org-graph--zoom 1.15)))
  (org-graph--view-redraw))

(defun org-graph-view-zoom-reset ()
  "Reset zoom to 100%."
  (interactive) (setq org-graph--zoom 1.0) (org-graph--view-redraw))

(defun org-graph-view-mindmap ()
  "Switch to Mind Map view."
  (interactive) (setq org-graph--view 'mindmap) (org-graph--view-redraw))

(defun org-graph-view-wbs ()
  "Switch to WBS view."
  (interactive) (setq org-graph--view 'wbs) (org-graph--view-redraw))

(defun org-graph-view-help ()
  "Show keybinding reference."
  (interactive)
  (with-help-window "*org-graph help*"
    (princ "org-graph keybindings (display buffer)\n")
    (princ "───────────────────────────────────────\n\n")
    (dolist (row '(("m / w"   "Switch view: Mind Map / WBS")
                   ("+/= / -" "Zoom in / out (15% steps)")
                   ("0"       "Reset zoom to 100%")
                   ("r"       "Refresh (re-parse org buffer)")
                   ("e"       "Export to SVG file")
                   ("s"       "Export to PNG (needs inkscape or rsvg-convert)")
                   ("q"       "Close display buffer")
                   ("?"       "This help")))
      (princ (format "  %-9s  %s\n" (car row) (cadr row))))
    (princ "\nGlobal mode:  M-x org-graph-global-mode  (toggle)\n")
    (princ "Customise:    M-x customize-group RET org-graph\n")))

;;;; ── Export ─────────────────────────────────────────────────────

(defun org-graph--svg-string ()
  "SVG XML string for the current diagram at zoom=1 with no highlight."
  (unless (and org-graph--org-buffer (buffer-live-p org-graph--org-buffer))
    (user-error "org-graph: source org buffer is no longer available"))
  (with-temp-buffer
    (svg-print
     (let ((root (with-current-buffer org-graph--org-buffer
                   (org-graph--parse-tree-at org-graph--top-point))))
       (org-graph--make-svg root org-graph--view 1.0 nil)))
    (buffer-string)))

(defun org-graph-view-export-svg ()
  "Export the current diagram as an SVG file."
  (interactive)
  (let ((file (read-file-name "Export SVG to: "
                              (expand-file-name org-graph-export-directory) nil nil
                              (format "org-graph-%s.svg" (format-time-string "%Y%m%d-%H%M%S")))))
    (with-temp-file file (insert (org-graph--svg-string)))
    (message "org-graph: exported SVG → %s" file)))

(defun org-graph-view-export-png ()
  "Export the current diagram as a PNG (requires inkscape or rsvg-convert)."
  (interactive)
  (let* ((conv (or (executable-find "inkscape")
                   (executable-find "rsvg-convert")
                   (user-error "org-graph: PNG export needs inkscape or rsvg-convert")))
         (png  (read-file-name "Export PNG to: "
                               (expand-file-name org-graph-export-directory) nil nil
                               (format "org-graph-%s.png" (format-time-string "%Y%m%d-%H%M%S"))))
         (tmp  (make-temp-file "org-graph-" nil ".svg")))
    (with-temp-file tmp (insert (org-graph--svg-string)))
    (unwind-protect
        (shell-command-to-string
         (if (string-match-p "inkscape" conv)
             (format "%s --export-filename=%s %s"
                     conv (shell-quote-argument (expand-file-name png)) (shell-quote-argument tmp))
           (format "%s -o %s %s"
                   conv (shell-quote-argument (expand-file-name png)) (shell-quote-argument tmp))))
      (delete-file tmp))
    (if (file-exists-p png)
        (message "org-graph: exported PNG → %s" png)
      (error "org-graph: PNG export failed — check that %s works" conv))))

(provide 'org-graph)
;;; org-graph.el ends here
