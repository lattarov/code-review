;;; code-review-navigation-test.el --- Specs of moving around a review -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(require 'code-review-test-util)

(describe "Review buffer window"
  (after-each (delete-other-windows))
  (it "takes the whole frame and quitting restores the layout"
    (delete-other-windows)
    (let ((a (get-buffer-create "*cr-a*")) (b (get-buffer-create "*cr-b*"))
          (review (get-buffer-create "*cr-review*"))
          (display-buffer-alist '(("\\*cr-review" (display-buffer-in-side-window) (side . bottom)))))
      (switch-to-buffer a)
      (set-window-buffer (split-window-right) b)
      (code-review-display-buffer-full-frame review)
      (expect (length (window-list)) :to-equal 1)
      (expect (window-buffer (selected-window)) :to-be review)
      ;; a reload while shown does not forget the layout to restore
      (code-review-display-buffer-full-frame review)
      (with-current-buffer review
        (code-review-mode)
        (expect (key-binding [remap magit-mode-bury-buffer]) :to-be 'code-review-quit)
        (expect (key-binding [remap quit-window]) :to-be 'code-review-quit)
        (code-review-quit))
      (expect (mapcar #'window-buffer (window-list)) :to-have-same-items-as (list a b))
      (mapc #'kill-buffer (list a b review)))))

(provide 'code-review-navigation-test)
;;; code-review-navigation-test.el ends here
