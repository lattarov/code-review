;;; code-review-render-test.el --- Specs on a whole review buffer -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(require 'code-review-test-util)

(defun code-review-render-test--text ()
  "Text of the current buffer."
  (buffer-substring-no-properties (point-min) (point-max)))

(describe "The review buffer"
  (after-each (code-review-test-clean-up))
  (it "shows the comments of the diff under their line"
    (with-current-buffer (code-review-test-render)
      (expect (code-review-render-test--text)
              :to-match "^-two\n\\+TWO\nReviewed by @bob.*\n why\n loud")))
  (it "draws a hunk right when reading the database changes the match data"
    (let ((curr-path (symbol-function 'code-review-db--curr-path)))
      (cl-letf (((symbol-function 'code-review-db--curr-path)
                 (lambda () (prog1 (funcall curr-path) (string-match "." "x")))))
        (with-current-buffer (code-review-test-render)
          (expect (code-review-render-test--text)
                  :to-match "^@@ -1,3 \\+1,3 @@ int main$")))))
  (it "shows a hidden file again"
    (with-current-buffer (code-review-test-render)
      (let ((file (code-review-test-section 'file)))
        (magit-section-hide file)
        (magit-section-show file)
        (expect (oref file hidden) :to-be nil)))))

(provide 'code-review-render-test)
;;; code-review-render-test.el ends here
