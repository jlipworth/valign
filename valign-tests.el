;;; valign-tests.el --- Render measurement regressions -*- lexical-binding: t; -*-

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

(require 'ert)
(require 'cl-lib)
(require 'cursor-sensor)
(require 'valign)

(defvar org-indent-mode-hook)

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

(ert-deftest valign-test-left-render-skips-unused-width ()
  ;; Four discovery widths (8 calls) plus two row origins; no render widths.
  (should (= 10 (car (valign-test--align "| aaa | bbb |\n| ccc | ddd |\n")))))

(ert-deftest valign-test-right-render-retains-width ()
  ;; Four discovery AND four render widths, plus two row origins.
  (should (= 18 (car (valign-test--align "|  1 |  2 |\n|  3 |  4 |\n")))))

(ert-deftest valign-test-mixed-render-measures-only-right ()
  (should (= 14 (car (valign-test--align "| aaa |  2 |\n| ccc |  4 |\n")))))

(ert-deftest valign-test-left-render-preserves-overlays ()
  (should (> (cadr (valign-test--align "| aaa | bbb |\n| ccc | ddd |\n")) 0)))

(ert-deftest valign-test-eof-without-newline ()
  (cl-flet ((collect (text)
              (with-temp-buffer
                (insert text)
                (setq major-mode 'org-mode)
                (goto-char (point-min))
                (cl-letf (((symbol-function 'window-text-pixel-size)
                           (lambda (_window from to &rest _)
                             (cons (string-width
                                    (buffer-substring-no-properties from to)) 1)))
                          ((symbol-function 'line-number-display-width)
                           (lambda (&rest _) 0))
                          ((symbol-function 'valign--glyph-width-of)
                           (lambda (&rest _) 1)))
                  (valign-table-1))
                (sort (mapcar (lambda (ov)
                                (list (overlay-start ov)
                                      (overlay-end ov)
                                      (overlay-get ov 'display)))
                              (overlays-in (point-min) (point-max)))
                      (lambda (a b) (< (car a) (car b)))))))
    (let ((with-nl (collect "| aaa |  2 |\n| c   | 44 |\n"))
          (no-nl (collect "| aaa |  2 |\n| c   | 44 |")))
      (should (> (length no-nl) 0))
      (should (equal with-nl no-nl)))))

(ert-deftest valign-test-table-regexp-cache-invalidation ()
  (let ((re (valign--table-regexp)))
    (should (string-match-p re "| a | b |"))
    (should (string-match-p re "  | a | b |"))
    (should (string-match-p re "+---+---+"))
    (should (string-match-p re "┌───┬───┐"))
    (should (string-match-p re "│ a │ b │"))
    (should (string-match-p re "├───┼───┤"))
    (should (string-match-p re "└───┴───┘"))
    (should-not (string-match-p re "+ bullet item"))
    (should-not (string-match-p re "text | pipe + plus"))
    (should (eq re (valign--table-regexp)))
    (let ((valign-box-charset-alist
           (cons '(custom . "\n*=**\n! !!\n*=**\n*=**")
                 valign-box-charset-alist)))
      (let ((re2 (valign--table-regexp)))
        (should-not (equal re re2))
        (should (string-match-p re2 "*===*"))
        (should (string-match-p re2 "! a !"))))))

(ert-deftest valign-test-region-skips-non-live-window ()
  (with-temp-buffer
    (insert "| a | b |\n")
    (let ((regexp-called nil))
      (cl-letf (((symbol-function 'valign--table-regexp)
                 (lambda () (setq regexp-called t) "^|")))
        (should (equal (valign-region (point-min) (point-max))
                       (cons 'jit-lock-bounds (cons (point-min) (point-max)))))
        (should-not regexp-called)))))

(ert-deftest valign-test-region-advances-when-unaligned ()
  (with-temp-buffer
    (insert "| a | b |\n| c | d |\n")
    (let ((calls 0))
      (save-window-excursion
        (set-window-buffer (selected-window) (current-buffer))
        (cl-letf (((symbol-function 'valign-table-maybe)
                   (lambda (&rest _) (cl-incf calls))))
          (should (equal (valign-region (point-min) (point-max))
                         (cons 'jit-lock-bounds (cons (point-min) (point-max)))))
          (should (= calls 2)))))))

(ert-deftest valign-test-maybe-clean-advice-multi-buffer ()
  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t)))
    (let ((b1 (generate-new-buffer " *valign-b1*"))
          (b2 (generate-new-buffer " *valign-b2*")))
      (unwind-protect
          (progn
            (with-current-buffer b1 (valign-mode 1))
            (with-current-buffer b2 (valign-mode 1))
            (should (advice-member-p #'valign--tab-advice 'org-cycle))
            ;; Disable 1-of-2: advices must remain active for b2.
            (with-current-buffer b1 (valign-mode -1))
            (should (advice-member-p #'valign--tab-advice 'org-cycle))
            ;; Disable 2-of-2: advices must now be removed.
            (with-current-buffer b2 (valign-mode -1))
            (should-not (advice-member-p #'valign--tab-advice 'org-cycle))
            ;; Re-enable both and test kill-buffer-hook path.
            (with-current-buffer b1 (valign-mode 1))
            (with-current-buffer b2 (valign-mode 1))
            (should (advice-member-p #'valign--tab-advice 'org-cycle))
            ;; Kill 1-of-2: advices must remain active for b2.
            (kill-buffer b1)
            (setq b1 nil)
            (should (advice-member-p #'valign--tab-advice 'org-cycle))
            ;; Kill 2-of-2: advices must now be removed.
            (kill-buffer b2)
            (setq b2 nil)
            (should-not (advice-member-p #'valign--tab-advice 'org-cycle)))
        (when (buffer-live-p b1) (kill-buffer b1))
        (when (buffer-live-p b2) (kill-buffer b2))
        (valign-remove-advice)))))

(ert-deftest valign-test-mode-disable-cleans-hooks-and-cursor-sensor ()
  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t)))
    (unwind-protect
        (with-temp-buffer
          (let ((valign-fancy-bar nil))
            (cursor-sensor-mode 1)
            (valign-mode 1)
            (should (memq #'valign--buffer-advice org-indent-mode-hook))
            (valign-mode -1)
            (should-not (memq #'valign--buffer-advice org-indent-mode-hook))
            (should cursor-sensor-mode))
          (let ((valign-fancy-bar t))
            (cursor-sensor-mode -1)
            (valign-mode 1)
            (should cursor-sensor-mode)
            (valign-mode -1)
            (should-not cursor-sensor-mode)))
      (valign-remove-advice))))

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

(ert-deftest valign-test-cell-empty-p-bar-char ()
  (with-temp-buffer
    (insert "│      │text │\n")
    (goto-char 2)
    (should (valign--cell-empty-p "│"))
    (should-not (valign--cell-empty-p "|"))
    (should (= 0 (valign--cell-nonempty-width "│")))
    (goto-char 9)
    (should-not (valign--cell-empty-p "│"))))

(provide 'valign-tests)
;;; valign-tests.el ends here
