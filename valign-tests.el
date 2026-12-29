;;; valign-tests.el --- Tests for valign -*- lexical-binding: t; -*-

;; Copyright (C) 2019-2020 Free Software Foundation, Inc.

;; This file is part of GNU Emacs.

;; GNU Emacs is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; GNU Emacs is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <https://www.gnu.org/licenses/>.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'valign)

(defvar org-indent-mode-hook)

(defmacro valign-test--with-mock-gui (&rest body)
  "Evaluate BODY with deterministic mocked GUI display geometry."
  (declare (indent 0))
  `(let ((orig-wl (symbol-function 'window-live-p)))
     (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
               ((symbol-function 'get-buffer-window) (lambda (&rest _) 'valign-test-win))
               ((symbol-function 'window-live-p)
                (lambda (w) (or (eq w 'valign-test-win) (funcall orig-wl w))))
               ((symbol-function 'window-text-pixel-size)
                (lambda (_window from to &rest _)
                  ;; Deterministic proportional-like widths:
                  ;; space = 5px, ASCII = 8px, non-ASCII = 14px.
                  (let ((w 0)
                        (s (buffer-substring-no-properties from to)))
                    (dotimes (i (length s))
                      (let ((c (aref s i)))
                        (setq w (+ w (cond ((= c ?\s) 5)
                                           ((< c 128) 8)
                                           (t 14))))))
                    (cons w 16))))
               ((symbol-function 'line-number-display-width)
                (lambda (&rest _) 0))
               ((symbol-function 'valign--glyph-width-of)
                (lambda (str _pt)
                  (if (equal str " ") 5 4))))
       ,@body)))

(defun valign-test--overlay-summary ()
  "Return sorted list of (START END DISPLAY FACE) for valign overlays."
  (let ((ovs nil))
    (dolist (ov (overlays-in (point-min) (point-max)))
      (when (overlay-get ov 'valign)
        (push (list (overlay-start ov)
                    (overlay-end ov)
                    (overlay-get ov 'display)
                    (overlay-get ov 'face))
              ovs)))
    (sort ovs (lambda (a b)
                (or (< (car a) (car b))
                    (and (= (car a) (car b))
                         (< (cadr a) (cadr b))))))))

(defun valign-test--align (text)
  "Align TEXT with deterministic mocked geometry and count pixel calls.
This checks measurement selection, not real GUI font geometry."
  (with-temp-buffer
    (insert text)
    (setq major-mode 'org-mode)
    (goto-char (point-min))
    (let ((calls 0))
      (cl-letf (((symbol-function 'window-text-pixel-size)
                 (lambda (_window from to &rest _)
                   (cl-incf calls)
                   (cons (string-width
                          (buffer-substring-no-properties from to)) 1)))
                ((symbol-function 'line-number-display-width)
                 (lambda (&rest _) 0))
                ((symbol-function 'valign--glyph-width-of)
                 (lambda (&rest _) 1)))
        (valign-table-1))
      (list calls (length (overlays-in (point-min) (point-max)))))))

;;; Measurement count & geometry reuse

(ert-deftest valign-test-left-render-skips-unused-width ()
  ;; Four discovery widths (8 calls) plus two row origins; no render widths.
  (should (= 10 (car (valign-test--align "| aaa | bbb |\n| ccc | ddd |\n")))))

(ert-deftest valign-test-right-render-reuses-discovery-width ()
  ;; Four discovery widths (8 calls) plus two row origins; render reuses widths.
  (let ((res (valign-test--align "|  1 |  2 |\n|  3 |  4 |\n")))
    (should (= 10 (car res)))
    (should (= 4 (cadr res)))))

(ert-deftest valign-test-mixed-render-reuses-discovery-width ()
  (let ((res (valign-test--align "| aaa |  2 |\n| ccc |  4 |\n")))
    (should (= 10 (car res)))
    (should (= 4 (cadr res)))))

(ert-deftest valign-test-left-render-preserves-overlays ()
  (should (> (cadr (valign-test--align "| aaa | bbb |\n| ccc | ddd |\n")) 0)))

;;; Org table alignment parity

(ert-deftest valign-test-org-alignment-overlays ()
  (let ((valign-fancy-bar nil))
    (valign-test--with-mock-gui
      (with-temp-buffer
        (insert "| aaa | bbb |   1 |\n"
                "|-----+-----+-----|\n"
                "| c   | dddd |  22 |\n"
                "|     | e   |     |\n")
        (setq major-mode 'org-mode)
        (goto-char (point-min))
        (valign-table-maybe t)
        (let ((ovs (valign-test--overlay-summary)))
          ;; 3 cells in row 1, 3 cells + 2 '+' bars in sep row,
          ;; 3 cells in row 3, 3 cells in row 4 => 14 overlays.
          (should (= 14 (length ovs)))
          ;; Row 1 col 0 (" aaa "): col0 max = 24 ("aaa") + 8 = 32;
          ;; column-start = 8 ("|"), space-width = 5 => align-to 45.
          (should (equal (nth 0 ovs) '(6 7 (space :align-to (45)) nil)))
          ;; Row 1 col 2 ("   1 "): right-aligned; col1 max = 32+8=40;
          ;; col2 max = 5+16 (" 22") + 8 = 29;
          ;; row1 col2 start = 8 + 32+4+5 + 40+4+5 = 98;
          ;; cell width of " 1" = 5+8 = 13 => align-to 98 + (29 - 13) = 114.
          (should (equal (nth 2 ovs) '(14 16 (space :align-to (114)) nil)))
          ;; Separator row '+' signs get "|" display overlays.
          (should (equal (nth 4 ovs) '(27 28 "|" nil)))
          (should (equal (nth 6 ovs) '(33 34 "|" nil)))
          ;; Empty cell in row 4 col 0 gets overlay after first space to align-to 45.
          (should (equal (nth 11 ovs) '(64 68 (space :align-to (45)) nil))))))))

(ert-deftest valign-test-org-leading-and-trailing-separator ()
  (let ((valign-fancy-bar nil))
    (valign-test--with-mock-gui
      (with-temp-buffer
        (insert "|--------+------+----|\n"
                "| 汉字   | test | 89 |\n"
                "| a      |      |  3 |\n"
                "|--------+------+----|\n")
        (setq major-mode 'org-mode)
        (goto-char (point-min))
        (valign-table-maybe t)
        (let ((ovs (valign-test--overlay-summary)))
          (should (= 16 (length ovs)))
          ;; First separator row col 0 strike-through overlay aligns to same xpos as data rows.
          (should (equal (caddr (nth 0 ovs))
                         (caddr (nth 5 ovs)))))))))

(ert-deftest valign-test-org-indented-and-no-trailing-newline ()
  (let ((valign-fancy-bar nil))
    (valign-test--with-mock-gui
      (with-temp-buffer
        ;; No trailing newline at EOB.
        (insert "   | a   |  1 |\n"
                "   |-----+----|\n"
                "   | bbb | 22 |")
        (setq major-mode 'org-mode)
        (goto-char (point-min))
        (valign-table-maybe t)
        ;; 2 + (2+1) + 2 = 7 overlays; no parse error at EOB.
        (should (= 7 (length (valign-test--overlay-summary))))))))

(ert-deftest valign-test-org-fancy-bar ()
  (let ((valign-fancy-bar t))
    (valign-test--with-mock-gui
      (with-temp-buffer
        (insert "| aaa |  1 |\n"
                "|-----+----|\n"
                "| b   | 22 |\n")
        (setq major-mode 'org-mode)
        (goto-char (point-min))
        (valign-table-maybe t)
        ;; Every '|' and '+' (3 rows x 3 bars = 9 distinct bar positions) has
        ;; a valign-bar overlay and cursor-sensor-functions property.
        (let ((bar-positions nil))
          (dolist (ov (overlays-in (point-min) (point-max)))
            (when (overlay-get ov 'valign-bar)
              (cl-pushnew (overlay-start ov) bar-positions)
              (should (equal (overlay-get ov 'display) '(space :width (1))))
              (should (equal (get-text-property (overlay-start ov)
                                                'cursor-sensor-functions)
                             '(valign--fancy-bar-cursor-fn)))))
          (should (= 9 (length bar-positions))))
        ;; Exercise cursor-sensor callback on first bar.
        (goto-char (point-min))
        (let ((cursor-type 'bar))
          (valign--fancy-bar-cursor-fn nil (point-max) 'entered)
          (let ((bar-ov (cl-find-if (lambda (ov) (overlay-get ov 'valign-bar))
                                    (overlays-at (point-min)))))
            (should (equal (overlay-get bar-ov 'display) '(space :width (3))))
            (valign--fancy-bar-cursor-fn nil (point-min) 'left)
            (should (equal (overlay-get bar-ov 'display) '(space :width (1))))))))))

(ert-deftest valign-test-org-block-skipped ()
  (valign-test--with-mock-gui
    (with-temp-buffer
      (insert "| a | b |\n| c | d |\n")
      (setq major-mode 'org-mode)
      (put-text-property (point-min) (point-max) 'face '(org-block))
      (goto-char (point-min))
      (should-not (valign--align-p))
      (valign-region (point-min) (point-max))
      (should (= 0 (length (valign-test--overlay-summary))))
      ;; Composite face inheriting from (org-block).
      (put-text-property (point-min) (point-max) 'face '(:inherit (org-block)))
      (should-not (valign--align-p))
      (valign-region (point-min) (point-max))
      (should (= 0 (length (valign-test--overlay-summary)))))))

(ert-deftest valign-test-max-table-size-fallback ()
  (let ((valign-max-table-size 10))
    (valign-test--with-mock-gui
      (with-temp-buffer
        (insert "| aaa | bbb |\n| ccc | ddd |\n")
        (setq major-mode 'org-mode)
        (goto-char (point-min))
        (valign-table-maybe t)
        (let ((ovs (valign-test--overlay-summary)))
          (should (= 1 (length ovs)))
          (should (eq (nth 3 (car ovs)) 'valign-table-fallback)))))))

(ert-deftest valign-test-parse-error-signals-and-cleans-up ()
  (valign-test--with-mock-gui
    ;; Mismatched column count.
    (with-temp-buffer
      (insert "| a | b |\n| c |\n")
      (setq major-mode 'org-mode)
      (goto-char (point-min))
      (should-error (valign-table-1) :type 'valign-parse-error)
      ;; valign-table-maybe catches parse errors and cleans up.
      (valign-table-maybe t)
      (should (= 0 (length (valign-test--overlay-summary)))))
    ;; Cell with no space padding.
    (with-temp-buffer
      (insert "|foo| b |\n| c | d |\n")
      (setq major-mode 'org-mode)
      (goto-char (point-min))
      (should-error (valign-table-1) :type 'valign-parse-error))))

;;; Markdown table alignment parity

(ert-deftest valign-test-markdown-alignment-overlays ()
  (let ((valign-fancy-bar nil))
    (valign-test--with-mock-gui
      (with-temp-buffer
        (insert "| Left   | Right | Center | Default |\n"
                "|:-------|------:|:------:|---------|\n"
                "| a      |     1 | mid    | def     |\n"
                "| longer |  2222 | x      | y       |\n"
                "|        |       |        |         |\n")
        (setq major-mode 'markdown-mode)
        (goto-char (point-min))
        (should (equal (valign--calculate-alignment 'markdown (point-max))
                       '(left right left left)))
        (valign-table-maybe t)
        (let ((ovs (valign-test--overlay-summary)))
          ;; 5 rows x 4 columns = 20 overlays.
          (should (= 20 (length ovs)))
          ;; Right-aligned column (col 1) in row 3 ("     1 "):
          ;; overlay covers leading padding before " 1", not trailing space.
          (let ((row3-col1-ov (nth 9 ovs)))
            (should (equal (buffer-substring-no-properties
                            (car row3-col1-ov) (cadr row3-col1-ov))
                           "    "))
            (should (eq (car (caddr row3-col1-ov)) 'space))))))))

(ert-deftest valign-test-markdown-mismatched-separators ()
  (valign-test--with-mock-gui
    (with-temp-buffer
      (insert "| a | b |\n|:---|---:|\n| c | d |\n|:---|\n")
      (setq major-mode 'markdown-mode)
      (goto-char (point-min))
      (should-error (valign-table-1) :type 'valign-parse-error))))

;;; table.el alignment parity

(ert-deftest valign-test-table-el-ascii-and-clean ()
  (valign-test--with-mock-gui
    (with-temp-buffer
      (insert "+-----+-------------+\n"
              "|你好 |中文长点更长 |\n"
              "+-----+-------------+\n"
              "|good |hi           |\n"
              "+-----+-------------+\n")
      (setq major-mode 'org-mode)
      (goto-char (point-min))
      (valign-table-maybe t)
      ;; Top-left corner '+' displayed as '┌', bottom-right '+' as '┘'.
      (should (equal (get-text-property (point-min) 'display) "┌"))
      (should (eq (get-text-property (point-min) 'valign) t))
      (should (equal (get-text-property (- (point-max) 2) 'display) "┘"))
      ;; Vertical bar displayed as '│'.
      (goto-char (point-min))
      (forward-line 1)
      (should (equal (get-text-property (point) 'display) "│"))
      ;; Clean removes all valign and display properties.
      (valign--clean-text-property (point-min) (point-max))
      (should-not (text-property-not-all (point-min) (point-max) 'valign nil))
      (should-not (text-property-not-all (point-min) (point-max) 'display nil)))))

(ert-deftest valign-test-table-el-unicode-and-empty-cell ()
  (valign-test--with-mock-gui
    (with-temp-buffer
      (insert "┌─────────────┬────────────────────┐\n"
              "│Options      │Description         │\n"
              "├─────────────┼────────────────────┤\n"
              "│foo          │Bar baz qux         │\n"
              "│             │Continuation line   │\n"
              "└─────────────┴────────────────────┘\n")
      (setq major-mode 'org-mode)
      (goto-char (point-min))
      ;; Verify empty Unicode cell is detected as empty by valign--cell-empty-p.
      (save-excursion
        (forward-line 4)
        (search-forward "│")
        (should (valign--cell-empty-p "│"))
        (should (= 0 (valign--cell-nonempty-width "│"))))
      (valign-table-maybe t)
      (should (equal (get-text-property (point-min) 'display) "┌"))
      (should (equal (get-text-property (- (point-max) 2) 'display) "┘"))
      (valign--clean-text-property (point-min) (point-max))
      (should-not (text-property-not-all (point-min) (point-max) 'valign nil)))))

;;; valign-region, valign--at-table-p, and charset cache invalidation

(ert-deftest valign-test-region-early-exits ()
  (with-temp-buffer
    (insert "| aaa | bbb |\n| ccc | ddd |\n")
    (setq major-mode 'org-mode)
    ;; 1. Non-graphical display exits early without touching overlays.
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) nil)))
      (should (equal (valign-region (point-min) (point-max))
                     (cons 'jit-lock-bounds (cons (point-min) (point-max)))))
      (should (= 0 (length (valign-test--overlay-summary)))))
    ;; 2. No live window exits early.
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'get-buffer-window) (lambda (&rest _) nil)))
      (should (equal (valign-region (point-min) (point-max))
                     (cons 'jit-lock-bounds (cons (point-min) (point-max)))))
      (should (= 0 (length (valign-test--overlay-summary)))))
    ;; 3. Command in valign-not-align-after-list exits early.
    (valign-test--with-mock-gui
      (let ((last-command 'self-insert-command)
            (this-command nil))
        (should (equal (valign-region (point-min) (point-max))
                       (cons 'jit-lock-bounds (cons (point-min) (point-max)))))
        (should (= 0 (length (valign-test--overlay-summary))))))))

(ert-deftest valign-test-region-prose-no-false-positives-and-multi-table ()
  (let ((valign-fancy-bar nil)
        (align-calls 0))
    (valign-test--with-mock-gui
      (let ((orig-maybe (symbol-function 'valign-table-maybe)))
        (cl-letf (((symbol-function 'valign-table-maybe)
                   (lambda (&rest args)
                     (setq align-calls (1+ align-calls))
                     (apply orig-maybe args))))
          (with-temp-buffer
            (insert "Prose with a + b | c || d\n"
                    "+ bullet one\n"
                    "  + bullet two\n"
                    "\n"
                    "| Left | Right |\n"
                    "|:-----|------:|\n"
                    "| x    |     1 |\n"
                    "| yyy  |    22 |\n"
                    "\n"
                    "More prose | pipe + plus\n"
                    "\n"
                    "| col1 | col2 |\n"
                    "|:-----|-----:|\n"
                    "| a    |    1 |\n"
                    "| bbb  |   22 |\n")
            (setq major-mode 'markdown-mode)
            (let ((bounds (valign-region (point-min) (point-max))))
              (should (equal bounds
                             (cons 'jit-lock-bounds
                                   (cons (point-min) (point-max)))))
              ;; Called ONLY twice (once per real table, zero on prose/bullets).
              (should (= 2 align-calls))
              (should (= 16 (length (valign-test--overlay-summary)))))))))))

(ert-deftest valign-test-region-mid-line-beg ()
  (let ((valign-fancy-bar nil))
    (valign-test--with-mock-gui
      (with-temp-buffer
        (insert "| aaa | bbb |\n| ccc | ddd |\n")
        (setq major-mode 'org-mode)
        ;; Starting mid-line inside row 1 still aligns the entire table and
        ;; extends jit-lock-bounds to table-end.
        (let* ((beg 4)
               (end 10)
               (bounds (valign-region beg end)))
          (should (= 4 (length (valign-test--overlay-summary))))
          (should (eq (car bounds) 'jit-lock-bounds))
          (should (= (cadr bounds) beg))
          (should (>= (cddr bounds) (1- (point-max)))))))))

(ert-deftest valign-test-at-table-p-and-charset-cache-invalidation ()
  (with-temp-buffer
    (insert "| org |\n"
            "  | indented |\n"
            "+---+---+\n"
            "+ bullet\n"
            "┌───┬───┐\n"
            "│ cell  │\n"
            "├───┼───┤\n"
            "└───┴───┘\n"
            "plain text\n"
            "\n")
    (goto-char (point-min))
    (dolist (expected '(t t t nil t t t t nil nil))
      (should (eq (not (null (valign--at-table-p))) expected))
      (forward-line 1))
    ;; EOB returns nil.
    (goto-char (point-max))
    (should-not (valign--at-table-p)))
  ;; Cache invalidation when valign-box-charset-alist is rebound with a custom charset.
  (let ((custom-charset (copy-sequence "\n#=#=\n! !!\n#=#=\n#=#=")))
    (let ((valign-box-charset-alist
           (cons (cons 'custom custom-charset) valign-box-charset-alist)))
      (with-temp-buffer
        (insert "#===#===#\n! a ! b !\n#===#===#\n")
        (goto-char (point-min))
        (should (valign--at-table-p))
        (forward-line 1)
        (should (valign--at-table-p)))
      ;; In-place string mutation also invalidates the cache.
      (aset custom-charset 1 ?*)
      (aset custom-charset 2 ?~)
      (with-temp-buffer
        (insert "*~~~*~~~*\n")
        (goto-char (point-min))
        (should (valign--at-table-p))))))

;;; valign--clean-text-property isolation

(ert-deftest valign-test-clean-text-property-preserves-unrelated ()
  (with-temp-buffer
    (insert "hello world foo bar\n")
    (let ((keep-ov (make-overlay 1 6))
          (valign-ov (make-overlay 7 12)))
      (overlay-put keep-ov 'face 'bold)
      (overlay-put valign-ov 'valign t)
      (overlay-put valign-ov 'display '(space :align-to (100)))
      ;; Unrelated display property on [1, 6), valign display on [13, 16).
      (put-text-property 1 6 'display "KEEP")
      (add-text-properties 13 16 '(display (space :align-to (50)) valign t))
      (put-text-property 17 20 'cursor-sensor-functions '(valign--fancy-bar-cursor-fn))
      (valign--clean-text-property (point-min) (point-max))
      ;; Unrelated overlay & text property preserved.
      (should (overlay-buffer keep-ov))
      (should (equal (get-text-property 1 'display) "KEEP"))
      ;; Valign overlay, text properties, and cursor-sensor-functions removed.
      (should-not (overlay-buffer valign-ov))
      (should-not (get-text-property 13 'valign))
      (should-not (get-text-property 13 'display))
      (should-not (get-text-property 17 'cursor-sensor-functions)))))

(ert-deftest valign-test-preserve-foreign-cursor-sensor-functions ()
  (let ((valign-fancy-bar t)
        (foreign-bar-fn (lambda (&rest _) nil))
        (foreign-bar-fn-2 (lambda (&rest _) nil))
        (standalone-fn (lambda (&rest _) nil)))
    (valign-test--with-mock-gui
      ;; 1. Foreign cursor-sensor callbacks on table bars survive rendering,
      ;; re-rendering (without duplication), and cleanup.
      (with-temp-buffer
        (insert "| aaa |  1 |\n"
                "|-----+----|\n"
                "| b   | 22 |\n")
        (setq major-mode 'org-mode)
        (put-text-property 1 2 'cursor-sensor-functions (list foreign-bar-fn))
        (put-text-property 7 8 'cursor-sensor-functions (list foreign-bar-fn-2))
        (goto-char (point-min))
        (valign-table-maybe t)
        (let ((csf1 (get-text-property 1 'cursor-sensor-functions))
              (csf7 (get-text-property 7 'cursor-sensor-functions))
              (csf12 (get-text-property 12 'cursor-sensor-functions)))
          (should (= 2 (length csf1)))
          (should (memq #'valign--fancy-bar-cursor-fn csf1))
          (should (memq foreign-bar-fn csf1))
          (should (= 2 (length csf7)))
          (should (memq #'valign--fancy-bar-cursor-fn csf7))
          (should (memq foreign-bar-fn-2 csf7))
          (should (equal csf12 '(valign--fancy-bar-cursor-fn))))
        ;; Re-aligning must not duplicate valign--fancy-bar-cursor-fn.
        (valign-table-maybe t)
        (should (= 2 (length (get-text-property 1 'cursor-sensor-functions))))
        ;; Cleanup removes only valign--fancy-bar-cursor-fn and keeps foreign fns.
        (valign--clean-text-property (point-min) (point-max))
        (should (equal (get-text-property 1 'cursor-sensor-functions)
                       (list foreign-bar-fn)))
        (should (equal (get-text-property 7 'cursor-sensor-functions)
                       (list foreign-bar-fn-2)))
        (should-not (get-text-property 12 'cursor-sensor-functions)))
      ;; 2. Foreign cursor-sensor callback on a standalone `│' line survives
      ;; both valign-region (parse-error cleanup) and direct cleanup.
      (with-temp-buffer
        (insert "│ standalone line │\n")
        (setq major-mode 'org-mode)
        (put-text-property (point-min) (point-max)
                           'cursor-sensor-functions (list standalone-fn))
        (valign-region (point-min) (point-max))
        (should (equal (get-text-property 1 'cursor-sensor-functions)
                       (list standalone-fn)))
        (should (equal (get-text-property 5 'cursor-sensor-functions)
                       (list standalone-fn)))
        (valign--clean-text-property (point-min) (point-max))
        (should (equal (get-text-property 1 'cursor-sensor-functions)
                       (list standalone-fn)))))))

;;; Regression tests for table.el error safety, partial jit-lock, charsets, validation

(ert-deftest valign-test-table-el-measurement-error-no-corruption ()
  (dolist (table-text
           (list (concat "+-----+-------------+\n"
                         "|你好 |中文长点更长 |\n"
                         "+-----+-------------+\n")
                 (concat "┌─────┬─────────────┐\n"
                         "│你好 │中文长点更长 │\n"
                         "└─────┴─────────────┘\n")))
    (valign-test--with-mock-gui
      (with-temp-buffer
        (insert table-text)
        (setq major-mode 'org-mode)
        (set-buffer-modified-p nil)
        (goto-char (point-min))
        (cl-letf (((symbol-function 'window-text-pixel-size)
                   (lambda (&rest _)
                     (error "Simulated pixel measurement failure"))))
          ;; Direct call signals, leaves buffer text untouched and unmodified.
          (should-error (valign--table-2))
          (should (equal (buffer-string) table-text))
          (should-not (buffer-modified-p))
          ;; valign-table-maybe catches errors and must still leave buffer clean.
          (goto-char (point-min))
          (valign-table-maybe t)
          (should (equal (buffer-string) table-text))
          (should-not (buffer-modified-p)))))))

(ert-deftest valign-test-jit-lock-partial-region-box-corner ()
  (valign-test--with-mock-gui
    ;; 1. ASCII table.el: jit-lock region ending immediately after `+'.
    (with-temp-buffer
      (insert "intro line\n"
              "+-----+-------------+\n"
              "|你好 |中文长点更长 |\n"
              "+-----+-------------+\n")
      (setq major-mode 'org-mode)
      (add-hook 'jit-lock-functions #'valign-region 80 t)
      (goto-char (point-min))
      (search-forward "+")
      (let ((plus-pos (match-beginning 0))
            (after-plus (point)))
        (jit-lock-fontify-now (point-min) after-plus)
        (should (equal (get-text-property plus-pos 'display) "┌"))
        (should (equal (get-text-property (- (point-max) 2) 'display) "┘"))))
    ;; 2. Unicode table.el: jit-lock region ending immediately after `┌'.
    (with-temp-buffer
      (insert "intro line\n"
              "┌─────┬─────────────┐\n"
              "│你好 │中文长点更长 │\n"
              "└─────┴─────────────┘\n")
      (setq major-mode 'org-mode)
      (add-hook 'jit-lock-functions #'valign-region 80 t)
      (goto-char (point-min))
      (search-forward "┌")
      (let ((corner-pos (match-beginning 0))
            (after-corner (point)))
        (jit-lock-fontify-now (point-min) after-corner)
        (should (equal (get-text-property corner-pos 'display) "┌"))
        (should (equal (get-text-property (- (point-max) 2) 'display) "┘"))))
    ;; 3. Indented ASCII table.el: ends strictly before `+' does not
    ;; spuriously align; ends immediately after `+' aligns.
    (let ((indented (concat "intro line\n"
                            "  +-----+-------------+\n"
                            "  |你好 |中文长点更长 |\n"
                            "  +-----+-------------+\n")))
      (with-temp-buffer
        (insert indented)
        (setq major-mode 'org-mode)
        (add-hook 'jit-lock-functions #'valign-region 80 t)
        (goto-char (point-min))
        (search-forward "+")
        (let ((plus-pos (match-beginning 0)))
          (jit-lock-fontify-now (point-min) plus-pos)
          (should-not (get-text-property plus-pos 'display))))
      (with-temp-buffer
        (insert indented)
        (setq major-mode 'org-mode)
        (add-hook 'jit-lock-functions #'valign-region 80 t)
        (goto-char (point-min))
        (search-forward "+")
        (let ((plus-pos (match-beginning 0))
              (after-plus (point)))
          (jit-lock-fontify-now (point-min) after-plus)
          (should (equal (get-text-property plus-pos 'display) "┌")))))
    ;; 4. Region ending strictly before `|' does not spuriously align.
    (with-temp-buffer
      (insert "intro line\n"
              "   | aaa | bbb |\n"
              "   | ccc | ddd |\n")
      (setq major-mode 'org-mode)
      (add-hook 'jit-lock-functions #'valign-region 80 t)
      (goto-char (point-min))
      (search-forward "|")
      (jit-lock-fontify-now (point-min) (match-beginning 0))
      (should (= 0 (length (valign-test--overlay-summary)))))))

(ert-deftest valign-test-custom-charset-pipe-upper-left ()
  (let* ((pipe-charset "\n|-||\n: ::\n|-||\n|-||")
         (valign-box-charset-alist
          (cons (cons 'pipe-box pipe-charset) valign-box-charset-alist)))
    (valign-test--with-mock-gui
      (with-temp-buffer
        (insert "|-----|-------------|\n"
                ":你好 :中文长点更长 :\n"
                "|-----|-------------|\n"
                ":good :hi           :\n"
                "|-----|-------------|\n")
        (setq major-mode 'org-mode)
        (goto-char (point-min))
        (should (equal (valign--guess-charset) pipe-charset))
        (valign-table-maybe t)
        (should (equal (get-text-property (point-min) 'display) "┌"))
        (should (equal (get-text-property (- (point-max) 2) 'display) "┘"))
        (forward-line 1)
        (should (equal (get-text-property (point) 'display) "│")))))
  ;; Default alist still treats `|' as an Org/Markdown table, not table.el.
  (with-temp-buffer
    (insert "| a | b |\n")
    (goto-char (point-min))
    (should-not (valign--guess-charset))))

(ert-deftest valign-test-separator-column-count-validation ()
  (valign-test--with-mock-gui
    ;; Org: too many separator columns.
    (with-temp-buffer
      (insert "| a | b |\n|---+---+---|\n| c | d |\n")
      (setq major-mode 'org-mode)
      (goto-char (point-min))
      (should-error (valign-table-1) :type 'valign-parse-error))
    ;; Org: too few separator columns.
    (with-temp-buffer
      (insert "| a | b | c |\n|---+---|\n| d | e | f |\n")
      (setq major-mode 'org-mode)
      (goto-char (point-min))
      (should-error (valign-table-1) :type 'valign-parse-error))
    ;; Org: separator-only table with no data rows.
    (with-temp-buffer
      (insert "|---+---|\n")
      (setq major-mode 'org-mode)
      (goto-char (point-min))
      (should-error (valign-table-1) :type 'valign-parse-error))
    ;; Markdown: too many separator columns.
    (with-temp-buffer
      (insert "| a | b |\n|:---|---:|---:|\n| c | d |\n")
      (setq major-mode 'markdown-mode)
      (goto-char (point-min))
      (should-error (valign-table-1) :type 'valign-parse-error))
    ;; Markdown: too few separator columns.
    (with-temp-buffer
      (insert "| a | b | c |\n|:---|---:|\n| d | e | f |\n")
      (setq major-mode 'markdown-mode)
      (goto-char (point-min))
      (should-error (valign-table-1) :type 'valign-parse-error))
    ;; table.el: too many separator columns.
    (with-temp-buffer
      (insert "+-----+-----+\n|a    |b    |\n+-----+-----+-----+\n")
      (setq major-mode 'org-mode)
      (goto-char (point-min))
      (should-error (valign--table-2) :type 'valign-parse-error))
    ;; table.el: too few separator columns.
    (with-temp-buffer
      (insert "+-----+-----+\n|a    |b    |\n+-----+\n")
      (setq major-mode 'org-mode)
      (goto-char (point-min))
      (should-error (valign--table-2) :type 'valign-parse-error))))

(ert-deftest valign-test-table-el-trailing-whitespace ()
  (valign-test--with-mock-gui
    ;; ASCII table.el with trailing spaces and tabs after closing bars/corners.
    (with-temp-buffer
      (insert "+-----+-------------+   \n"
              "|你好 |中文长点更长 |  \t\n"
              "+-----+-------------+ \t\n"
              "|good |hi           |   \n"
              "+-----+-------------+  \n")
      (setq major-mode 'org-mode)
      (goto-char (point-min))
      (valign--table-2)
      ;; Top-left is `┌', top-right `+' is `┐' (not `┬').
      (should (equal (get-text-property (point-min) 'display) "┌"))
      (goto-char (point-min))
      (re-search-forward "\\+[ \t]*$")
      (should (equal (get-text-property (match-beginning 0) 'display) "┐"))
      ;; Row 2 closing `|' displays `│'.
      (forward-line 1)
      (re-search-forward "|[ \t]*$")
      (should (equal (get-text-property (match-beginning 0) 'display) "│"))
      ;; Middle separator right `+' displays `┤'.
      (forward-line 1)
      (re-search-forward "\\+[ \t]*$")
      (should (equal (get-text-property (match-beginning 0) 'display) "┤"))
      ;; Bottom separator right `+' displays `┘'.
      (forward-line 2)
      (re-search-forward "\\+[ \t]*$")
      (should (equal (get-text-property (match-beginning 0) 'display) "┘")))
    ;; Unicode table.el with trailing spaces/tabs.
    (with-temp-buffer
      (insert "┌─────┬─────────────┐  \n"
              "│foo  │bar baz      │ \t\n"
              "└─────┴─────────────┘  \n")
      (setq major-mode 'org-mode)
      (goto-char (point-min))
      (valign--table-2)
      (should (equal (get-text-property (point-min) 'display) "┌"))
      (goto-char (point-min))
      (forward-line 2)
      (re-search-forward "┘[ \t]*$")
      (should (equal (get-text-property (match-beginning 0) 'display) "┘")))
    ;; Trailing non-whitespace garbage after closing bar signals parse-error.
    (with-temp-buffer
      (insert "+-----+-----+\n|a    |b    | junk\n+-----+-----+\n")
      (setq major-mode 'org-mode)
      (goto-char (point-min))
      (should-error (valign--table-2) :type 'valign-parse-error))))

;;; Direct helper APIs

(ert-deftest valign-test-calculate-cell-width-and-alignment ()
  (valign-test--with-mock-gui
    (with-temp-buffer
      (insert "| a   |   1 |\n"
              "|-----+-----|\n"
              "| bbb |  22 |\n")
      (setq major-mode 'org-mode)
      (goto-char (point-min))
      ;; Col 0 max = "bbb" (24) + 8 = 32; col 1 max = " 22" (5+16=21) + 8 = 29.
      (should (equal (valign--calculate-cell-width (point-max)) '(32 29)))
      (should (equal (valign--calculate-alignment 'org (point-max))
                     '(left right))))))

;;; valign-mode & valign--maybe-clean-advice lifecycle

(defconst valign-test--global-advices
  '((org-cycle . valign--tab-advice)
    (org-table-blank-field . valign--tab-advice)
    (markdown-cycle . valign--tab-advice)
    (org-toggle-inline-images . valign--buffer-advice)
    (org-flag-region . valign--flag-region-advice)
    (org-fold-core-region . valign--flag-region-advice)
    (outline-flag-region . valign--flag-region-advice))
  "All unconditional global advices registered by `valign-mode'.")

(defun valign-test--should-have-all-advices (&optional include-org-indent)
  "Assert every global advice registered by `valign-mode' is installed."
  (dolist (pair valign-test--global-advices)
    (should (advice-member-p (cdr pair) (car pair))))
  (when include-org-indent
    (should (advice-member-p #'valign--org-indent-advice
                             'org-indent-initialize-buffer))))

(defun valign-test--should-have-no-advices (&optional include-org-indent)
  "Assert every global advice registered by `valign-mode' is removed."
  (dolist (pair valign-test--global-advices)
    (should-not (advice-member-p (cdr pair) (car pair))))
  (when include-org-indent
    (should-not (advice-member-p #'valign--org-indent-advice
                                 'org-indent-initialize-buffer))))

(ert-deftest valign-test-mode-disable-removes-advice-on-last-buffer ()
  (let ((orig-featurep (symbol-function 'featurep))
        (valign-fancy-bar nil))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'featurep)
               (lambda (feat &optional subfeat)
                 (or (eq feat 'org-indent)
                     (funcall orig-featurep feat subfeat)))))
      (valign-remove-advice)
      (unwind-protect
          (with-temp-buffer
            (valign-mode 1)
            (valign-test--should-have-all-advices t)
            (should (memq #'valign--buffer-advice org-indent-mode-hook))
            (valign-mode -1)
            (valign-test--should-have-no-advices t)
            (should-not (memq #'valign--buffer-advice org-indent-mode-hook)))
        (valign-remove-advice)))))

(ert-deftest valign-test-mode-disable-keeps-advice-with-other-buffer ()
  (valign-remove-advice)
  (let ((valign-fancy-bar nil)
        (buf1 (generate-new-buffer " *valign-test-1*"))
        (buf2 (generate-new-buffer " *valign-test-2*")))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t)))
      (unwind-protect
          (progn
            (with-current-buffer buf1 (valign-mode 1))
            (with-current-buffer buf2 (valign-mode 1))
            (valign-test--should-have-all-advices)
            ;; Disabling buf1 must KEEP advices while buf2 still has valign-mode.
            (with-current-buffer buf1 (valign-mode -1))
            (valign-test--should-have-all-advices)
            ;; Disabling buf2 (the last buffer) must REMOVE advices.
            (with-current-buffer buf2 (valign-mode -1))
            (valign-test--should-have-no-advices))
        (when (buffer-live-p buf1) (kill-buffer buf1))
        (when (buffer-live-p buf2) (kill-buffer buf2))
        (valign-remove-advice)))))

;; Regression: only `text-scale-increase' and `text-scale-decrease'
;; realigned.
(ert-deftest valign-test-text-scale-set-realigns ()
  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t)))
    (unwind-protect
        (with-temp-buffer
          (valign-mode 1)
          (let ((calls 0))
            (cl-letf (((symbol-function 'valign-region)
                       (lambda (&rest _) (setq calls (1+ calls)))))
              (text-scale-set 2)
              (should (= calls 1))
              (text-scale-increase 1)
              (should (= calls 2)))))
      (valign-remove-advice))))

;; Regression: folded tables were measured, and stayed misaligned after
;; Org 9.6 and later, which don't call `org-flag-region', unfolded them.
(ert-deftest valign-test-unfold-realigns-tables ()
  (require 'org)
  (skip-unless (fboundp 'org-fold-core-region))
  (valign-test--with-mock-gui
    (unwind-protect
        (with-temp-buffer
          (insert "* A\n| 1 |\n* B\ntext\n| 2 |\n| 3 |\n")
          (org-mode)
          (valign-mode 1)
          (dolist (unfold (list #'org-fold-show-all
                                #'org-fold-reveal
                                ;; Text outside of the narrowing.
                                (lambda ()
                                  (save-restriction
                                    (narrow-to-region 1 4)
                                    (dolist (spec '(headline outline))
                                      (org-fold-region
                                       1 (1+ (buffer-size)) nil spec)))
                                  (goto-char (point-max))
                                  (forward-line -1))))
            (valign--clean-text-property (point-min) (point-max))
            (org-fold-hide-sublevels 1)
            (valign-region)
            (should-not (valign-test--overlay-summary))
            (put-text-property (point-min) (point-max) 'fontified t)
            (goto-char (point-max))
            (forward-line -1)
            (funcall unfold)
            (should-not (org-invisible-p))
            (should-not (get-text-property (point) 'fontified))
            (should-not (get-text-property (line-beginning-position 0)
                                           'fontified))
            ;; Only tables.
            (should (get-text-property (line-beginning-position -1)
                                       'fontified))
            (valign-region)
            (should (valign-test--overlay-summary))))
      (valign-remove-advice))))

(ert-deftest valign-test-unfold-region-bounds ()
  "Realign rows in regions that start or end anywhere."
  (dolist (text '("| 1 |\n| 2 |\ntext\n  | 3 |\n  | 4 |"
                  "+---+\n| 2 |\ntext\n  +---+\n  | 4 |\n"
                  ;; Fields stop `beginning-of-line'.
                  #("┌───┐\n│ 2 │\ntext\n  ┌───┐\n  │ 4 │\n"
                    0 1 (field a) 19 20 (field b) 27 28 (field c))))
    (with-temp-buffer
      (insert text)
      (let ((valign-mode t))
        ;; Outline calls this with 0.
        (dotimes (beg (point-max))
          (dolist (end (number-sequence (max 1 beg) (point-max)))
            (put-text-property (point-min) (point-max) 'fontified t)
            (string-match "b" "ab")
            (valign--flag-region-advice beg end nil)
            (should (= (match-beginning 0) 1))
            (goto-char (max 1 beg))
            (while (< (point) end)
              (should (eq (not (let ((inhibit-field-text-motion t))
                                 (valign--at-table-p)))
                          (get-text-property (point) 'fontified)))
              (forward-char))))))))

(ert-deftest valign-test-unfold-again-is-cheap ()
  "`org-occur' unfolds the same table for each match."
  (with-temp-buffer
    (insert "text\n")
    (dotimes (_ 100) (insert "| 1 |\n"))
    (put-text-property (point-min) (point-max) 'fontified t)
    (let ((valign-mode t)
          (orig (symbol-function 'valign--at-table-p))
          (calls 0))
      (valign--flag-region-advice (point-min) (point-max) nil)
      (cl-letf (((symbol-function 'valign--at-table-p)
                 (lambda () (setq calls (1+ calls)) (funcall orig))))
        (valign--flag-region-advice (point-min) (point-max) nil))
      (should (< calls 5)))))

(ert-deftest valign-test-unfold-after-fontification-elsewhere ()
  "An indirect buffer without the mode shares the text properties."
  (with-temp-buffer
    (insert "text\n| 1 |\n")
    (let ((clone (make-indirect-buffer (current-buffer) " *valign-clone*")))
      (unwind-protect
          (let ((valign-mode t))
            (dotimes (_ 2)
              (with-current-buffer clone
                (with-silent-modifications
                  (put-text-property (point-min) (point-max) 'fontified t)))
              (valign--flag-region-advice (point-min) (point-max) nil)
              (should-not (get-text-property 6 'fontified))))
        (kill-buffer clone)))))

(ert-deftest valign-test-unfold-again-after-interruption ()
  (with-temp-buffer
    (insert "text\n| 1 |\n")
    (put-text-property (point-min) (point-max) 'fontified t)
    (let ((valign-mode t))
      (cl-letf (((symbol-function 'valign--at-table-p)
                 (lambda () (throw 'interrupted nil))))
        (catch 'interrupted
          (valign--flag-region-advice (point-min) (point-max) nil)))
      (valign--flag-region-advice (point-min) (point-max) nil)
      (should-not (get-text-property 6 'fontified)))))

;; Regression: this looped forever.
(ert-deftest valign-test-unfold-custom-letter-corner ()
  (with-temp-buffer
    (insert "text\nx-axis\n| 1 |\n")
    (put-text-property (point-min) (point-max) 'fontified t)
    (let ((valign-mode t)
          (case-fold-search t)
          (orig (symbol-function 'valign--at-table-p))
          (calls 0)
          (valign-box-charset-alist
           (cons '(custom . "\nX-XX\n| ||\nX-XX\nX-XX") valign-box-charset-alist)))
      (cl-letf (((symbol-function 'valign--at-table-p)
                 (lambda ()
                   (when (> (setq calls (1+ calls)) 50)
                     (ert-fail "Endless loop"))
                   (funcall orig))))
        (valign--flag-region-advice (point-min) (point-max) nil))
      (should (get-text-property 7 'fontified))
      (should-not (get-text-property 14 'fontified)))))

;;; Realigning after org-indent

(defvar valign-test--aligned nil
  "Buffer and first line of each table aligned, the last one first.")

(defmacro valign-test--after-org-indent (text &rest body)
  "Evaluate BODY when org-indent has just finished a buffer with TEXT.
The buffer `buffer' is in the selected window.  Pretend that the
display is graphical and that aligning a table takes 60 ms."
  (declare (indent 1))
  `(let ((valign-fancy-bar nil)
         (valign-test--aligned nil)
         (buffer (generate-new-buffer "valign-test")))
     (require 'org)
     (when (featurep 'org-indent)
       (unload-feature 'org-indent t))
     (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
               ((symbol-function 'current-idle-time)
                (lambda () (seconds-to-time 10)))
               ((symbol-function 'valign-table-maybe)
                (lambda (&rest _)
                  (push (list (current-buffer)
                              (buffer-substring-no-properties
                               (line-beginning-position)
                               (line-end-position)))
                        valign-test--aligned)
                  (sleep-for 0.06)
                  (goto-char (line-end-position)))))
       (unwind-protect
           (save-window-excursion
             (switch-to-buffer buffer)
             (insert ,text)
             (goto-char (point-min))
             (org-mode)
             ;; Before org-indent is loaded.
             (valign-mode 1)
             (org-indent-mode 1)
             (setq valign-test--aligned nil)
             ;; Another buffer may be current then.
             (with-temp-buffer
               (while org-indent-agentized-buffers
                 (org-indent-initialize-agent)))
             ,@body)
         (when (buffer-live-p buffer)
           (kill-buffer buffer))
         (valign-remove-advice)))))

(defun valign-test--timers ()
  "Return valign's timers."
  (cl-remove-if-not
   (lambda (timer) (eq (timer--function timer) #'valign--realign-regions))
   (append timer-list timer-idle-list)))

(defun valign-test--idle ()
  "Run valign's timers until they are done, at most 50 times."
  (dotimes (_ 50)
    (dolist (timer (valign-test--timers))
      (apply (timer--function timer) (timer--args timer)))))

(defconst valign-test--tables
  (mapconcat (lambda (n) (format "| %d |\n%s" n (make-string 1500 ?\n)))
             '(1 2 3) ""))

(ert-deftest valign-test-org-indent-realigns-in-steps ()
  (valign-test--after-org-indent valign-test--tables
    (should (equal valign-test--aligned `((,buffer "| 1 |"))))
    ;; Without a window, wait.
    (switch-to-buffer "*scratch*")
    (valign-test--idle)
    (should (= 1 (length valign-test--aligned)))
    (should (= 1 (length (valign-test--timers))))
    ;; Text inserted meanwhile doesn't matter.
    (with-current-buffer buffer
      (goto-char (point-min))
      (while (re-search-forward "^| [23]" nil t)
        (save-excursion
          (beginning-of-line)
          (insert "text\n"))))
    (switch-to-buffer buffer)
    (valign-test--idle)
    (should (equal (mapcar #'cadr valign-test--aligned)
                   '("| 3 |" "| 2 |" "| 1 |")))
    (should-not (valign-test--timers))))

(ert-deftest valign-test-org-indent-stops-with-mode ()
  (valign-test--after-org-indent valign-test--tables
    (should (valign-test--timers))
    (valign-mode -1)
    (should-not (valign-test--timers))))

(ert-deftest valign-test-org-indent-stops-after-changing-mode ()
  "Reverting a buffer turns the mode off like this."
  (valign-test--after-org-indent valign-test--tables
    (fundamental-mode)
    (setq valign-test--aligned nil)
    (valign-test--idle)
    (should-not valign-test--aligned)
    (should-not (valign-test--timers))))

(ert-deftest valign-test-org-indent-keeps-narrowing ()
  (valign-test--after-org-indent valign-test--tables
    (valign-test--idle)
    (setq valign-test--aligned nil)
    (narrow-to-region (point-min) 100)
    (org-indent-initialize-buffer buffer nil)
    (widen)
    (valign-test--idle)
    (should (equal (mapcar #'cadr valign-test--aligned) '("| 1 |")))))

(ert-deftest valign-test-scale-after-unfinished-pass-of-clone ()
  (valign-test--after-org-indent valign-test--tables
    (let ((clone (make-indirect-buffer buffer "valign-clone" t)))
      (unwind-protect
          (progn
            (split-window)
            (switch-to-buffer clone)
            (set-window-buffer (next-window) buffer)
            (valign--buffer-advice)
            (should-not (valign-test--timers))
            (should (equal (mapcar #'car valign-test--aligned)
                           (list clone clone clone
                                 buffer buffer buffer))))
        (kill-buffer clone)))))

(ert-deftest valign-test-kill-buffer-advice-cleanup ()
  (valign-remove-advice)
  (let ((valign-fancy-bar nil)
        (buf1 (generate-new-buffer " *valign-kill-1*"))
        (buf2 (generate-new-buffer " *valign-kill-2*")))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t)))
      (unwind-protect
          (progn
            (with-current-buffer buf1 (valign-mode 1))
            (with-current-buffer buf2 (valign-mode 1))
            (valign-test--should-have-all-advices)
            ;; Killing buf1 must KEEP advices while buf2 is alive.
            (kill-buffer buf1)
            (valign-test--should-have-all-advices)
            ;; Killing buf2 must REMOVE advices.
            (kill-buffer buf2)
            (valign-test--should-have-no-advices))
        (when (buffer-live-p buf1) (kill-buffer buf1))
        (when (buffer-live-p buf2) (kill-buffer buf2))
        (valign-remove-advice)))))

(ert-deftest valign-test-mode-disable-preserves-independent-cursor-sensor ()
  (valign-remove-advice)
  (dolist (fancy '(nil t))
    (let ((valign-fancy-bar fancy))
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t)))
        (unwind-protect
            (with-temp-buffer
              (cursor-sensor-mode 1)
              (valign-mode 1)
              (should-not valign--cursor-sensor-enabled)
              (valign-mode -1)
              (should (bound-and-true-p cursor-sensor-mode)))
          (valign-remove-advice))))))

(ert-deftest valign-test-mode-disable-cleans-cursor-sensor-after-fancy-bar-toggle ()
  (valign-remove-advice)
  (let ((valign-fancy-bar t))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t)))
      (unwind-protect
          (with-temp-buffer
            (should-not (bound-and-true-p cursor-sensor-mode))
            (valign-mode 1)
            (should (bound-and-true-p cursor-sensor-mode))
            (should valign--cursor-sensor-enabled)
            ;; Re-enabling while active must retain ownership.
            (valign-mode 1)
            (should valign--cursor-sensor-enabled)
            ;; Changing valign-fancy-bar to nil before disabling must still
            ;; disable the cursor-sensor-mode instance valign enabled.
            (setq valign-fancy-bar nil)
            (valign-mode -1)
            (should-not (bound-and-true-p cursor-sensor-mode))
            (should-not valign--cursor-sensor-enabled))
        (valign-remove-advice)))))

(ert-deftest valign-test-unicode-directory-tree-no-quadratic-or-fallback ()
  (valign-test--with-mock-gui
    (let ((align-attempts 0))
      (cl-letf (((symbol-function 'valign-table-1)
                 (lambda (&rest _) (cl-incf align-attempts)))
                ((symbol-function 'valign--table-2)
                 (lambda (&rest _) (cl-incf align-attempts))))
        ;; 600 lines of `├── foo` (> valign-max-table-size) must trigger 0
        ;; alignment attempts and 0 `valign-table-fallback` overlays.
        (with-temp-buffer
          (insert "# Directory Tree\n\n")
          (dotimes (i 600)
            (insert (format "├── file-%03d.el\n" i)))
          (setq major-mode 'markdown-mode)
          (valign-region (point-min) (point-max))
          (should (= align-attempts 0))
          (should-not (overlays-in (point-min) (point-max))))
        ;; Starting directly on `├──` at point-min also skips alignment/fallback.
        (with-temp-buffer
          (dotimes (i 600)
            (insert (format "├── file-%03d.el\n" i)))
          (setq major-mode 'org-mode)
          (valign-region (point-min) (point-max))
          (should (= align-attempts 0))
          (should-not (overlays-in (point-min) (point-max))))))))

(ert-deftest valign-test-cursor-sensor-external-disable-clears-ownership ()
  (valign-remove-advice)
  (let ((valign-fancy-bar t))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t)))
      (unwind-protect
          (with-temp-buffer
            (valign-mode 1)
            (should valign--cursor-sensor-enabled)
            (cursor-sensor-mode -1)
            (should-not valign--cursor-sensor-enabled)
            ;; Independently re-enabled by user; valign-mode -1 must keep it on.
            (cursor-sensor-mode 1)
            (should-not valign--cursor-sensor-enabled)
            (valign-mode -1)
            (should (bound-and-true-p cursor-sensor-mode)))
        (valign-remove-advice)))))

(ert-deftest valign-test-charset-cache-snapshot-isolates-string-mutation ()
  (let* ((str-a (copy-sequence "\n+-++\n| ||\n+-++\n+-++"))
         (str-b (copy-sequence str-a))
         (valign-box-charset-alist (list (cons 'ascii str-a)))
         (valign--charset-cache nil))
    (valign--charset-cache-ensure)
    ;; Rebind to equal copy B, then mutate original A in place.
    (setq valign-box-charset-alist (list (cons 'ascii str-b)))
    (aset str-a 1 ?X)
    (with-temp-buffer
      (insert "+---+---+\n| a | b |\n+---+---+\n")
      (goto-char (point-min))
      (should (equal (valign--guess-charset) str-b)))))

(ert-deftest valign-test-jit-lock-indentation-only-chunk-skipped ()
  (valign-test--with-mock-gui
    (with-temp-buffer
      (insert "   +-----+-----+\n   | a   | b   |\n   +-----+-----+\n")
      (setq major-mode 'org-mode)
      (valign-region 2 3)
      ;; Opening corner is at pos 4, outside [2, 3), so nothing should align.
      (should-not (get-text-property 4 'valign)))))

(ert-deftest valign-test-align-p-blocks ()
  (dolist (props '((src-block t)
                   (face org-block)
                   (face (org-block))
                   (face (font-lock-keyword-face org-block))
                   (face (:inherit org-block))
                   (face (:inherit (org-block)))
                   (face (:inherit (fixed-pitch org-block)))
                   (face (:background "#000" :inherit (foo org-block bar)))
                   (face (font-lock-string-face (:inherit (fixed-pitch org-block))))))
    (with-temp-buffer
      (insert "| a | b |\n")
      (add-text-properties (point-min) (point-max) props)
      (goto-char (point-min))
      (should-not (valign--align-p))))
  (dolist (props '(nil
                   (face org-table)
                   (face (org-table fixed-pitch))
                   (face (:inherit (fixed-pitch)))
                   (face ("red" . "blue"))))
    (with-temp-buffer
      (insert "| a | b |\n")
      (when props
        (add-text-properties (point-min) (point-max) props))
      (goto-char (point-min))
      (should (valign--align-p)))))

(provide 'valign-tests)
;;; valign-tests.el ends here
