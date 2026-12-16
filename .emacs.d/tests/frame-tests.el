;;; frame-tests.el --- Startup frame tiling on a single display -*- lexical-binding: t -*-

;;; Commentary:

;; Tiling only runs at startup on a graphical display, so a mistake shows up
;; once, as a layout that looks almost right.  These check the arithmetic
;; directly, with the frame primitives stubbed.

;;; Code:

(require 'ert)
(load (expand-file-name "test-helper"
                        (file-name-directory (or load-file-name buffer-file-name))))

(defvar frame-tests--loaded nil)

(defun frame-tests--setup ()
  (unless frame-tests--loaded
    (cfg-test-eval-init-region
     "(defvar my/frame-min-columns 96"
     "(defun my/tile-frames (work n)")
    (setq frame-tests--loaded t)))

;; 9px characters and 30px of chrome per frame: roughly a 13pt fixed font
;; with fringes and borders.
(defun frame-tests--fit (width)
  (my/frames-that-fit width 9 30 3))

(ert-deftest frames/ultrawide-gets-three ()
  (frame-tests--setup)
  (should (= (frame-tests--fit 3440) 3)))

(ert-deftest frames/qhd-gets-two-when-three-would-be-too-narrow ()
  "2560/3 leaves 91 columns, under the minimum; 2560/2 leaves 138."
  (frame-tests--setup)
  (should (= (frame-tests--fit 2560) 2)))

(ert-deftest frames/laptop-gets-one ()
  (frame-tests--setup)
  (should (= (frame-tests--fit 1512) 1)))

(ert-deftest frames/the-minimum-is-inclusive ()
  "A frame of exactly `my/frame-min-columns' columns counts as fitting."
  (frame-tests--setup)
  (let ((exact (* 2 (+ 30 (* 9 my/frame-min-columns)))))
    (should (= (frame-tests--fit exact) 2))
    (should (= (frame-tests--fit (- exact 2)) 1))))

(ert-deftest frames/columns-cover-the-width-without-a-gap ()
  "3440 does not divide by 3: the remainder must be spread, not left over."
  (frame-tests--setup)
  (let ((made 0) (placed nil))
    (cl-letf (((symbol-function 'selected-frame) (lambda () 'f0))
              ((symbol-function 'make-frame)
               (lambda (&rest _) (intern (format "f%d" (cl-incf made)))))
              ((symbol-function 'frame-outer-width) (lambda (&rest _) 1030))
              ((symbol-function 'frame-text-width) (lambda (&rest _) 1000))
              ((symbol-function 'frame-outer-height) (lambda (&rest _) 1050))
              ((symbol-function 'frame-text-height) (lambda (&rest _) 1000))
              ((symbol-function 'set-frame-parameter) #'ignore)
              ((symbol-function 'set-frame-position)
               (lambda (frame x _y) (push (list frame x) placed)))
              ((symbol-function 'set-frame-size)
               (lambda (frame w _h &rest _)
                 (setcdr (assq frame placed) (list (cadr (assq frame placed)) w)))))
      (my/tile-frames '(workarea 100 0 3440 1415) 3))
    (setq placed (sort placed (lambda (a b) (< (cadr a) (cadr b)))))
    (should (equal (mapcar #'car placed) '(f0 f1 f2)))
    ;; Each column starts where the previous one ended, chrome included,
    ;; and the last one ends at the right edge of the work area.
    (let ((edge 100))
      (dolist (p placed)
        (should (= (nth 1 p) edge))
        (setq edge (+ (nth 1 p) (nth 2 p) 30)))
      (should (= edge (+ 100 3440))))))

(provide 'frame-tests)
;;; frame-tests.el ends here
