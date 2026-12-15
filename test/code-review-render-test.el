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

(defun code-review-render-test--faces-at (text)
  "Faces of the first character of the first TEXT in the current buffer."
  (save-excursion
    (goto-char (point-min))
    (search-forward text)
    (ensure-list (get-text-property (match-beginning 0) 'face))))

(describe "Comment colours"
  (after-each (code-review-test-clean-up))
  (it "go from the first face to the last over the first comments of a thread"
    (spy-on 'face-foreground :and-call-fake
            (lambda (face &rest _)
              (pcase face
                ('code-review-comment-face "#000000")
                ('code-review-comment-gradient-end-face "#ffffff"))))
    (let ((code-review-comment-gradient-steps 3))
      (expect (code-review-section--comment-face 0) :to-be 'code-review-comment-face)
      (expect (code-review-section--comment-face nil) :to-be 'code-review-comment-face)
      (expect (plist-get (code-review-section--comment-face 1) :foreground) :to-equal "#7f7f7f")
      (expect (code-review-section--comment-face 2) :to-be 'code-review-comment-gradient-end-face)
      (expect (code-review-section--comment-face 9) :to-be 'code-review-comment-gradient-end-face))
    (let ((code-review-comment-gradient-steps 1))
      (expect (code-review-section--comment-face 0) :to-be 'code-review-comment-face)
      (expect (code-review-section--comment-face 1) :to-be 'code-review-comment-gradient-end-face)))
  (it "stay those of the faces when they are not colours"
    (spy-on 'face-foreground :and-return-value "unspecified-fg")
    (expect (code-review-section--comment-face 1) :to-be 'code-review-comment-face))
  (it "follow the comments of a thread in the diff and in the conversation"
    (let ((code-review-comment-gradient-steps 2))
      (with-current-buffer
          (code-review-test-render
           '((reviews
              (nodes ((author (login . "bob")) (state . "COMMENTED") (bodyHTML . "")
                      (createdAt . "2021-01-03T10:00:00Z") (databaseId . 8)
                      (comments
                       (nodes ((createdAt . "2021-01-03T10:00:00Z") (bodyHTML . "why loud?")
                               (position . 3) (path . "src/a.c") (databaseId . 9)
                               (diffHunk . "@@ -1,3 +1,3 @@ int main\n one\n-two\n+TWO"))
                              ((createdAt . "2021-01-03T11:00:00Z") (bodyHTML . "<a href=\"x\">because</a> reasons")
                               (position . 3) (path . "src/a.c") (databaseId . 10)
                               (diffHunk . "@@ -1,3 +1,3 @@ int main\n one\n-two\n+TWO")))))))))
        (expect (code-review-render-test--faces-at "why") :to-contain 'code-review-comment-face)
        (expect (code-review-render-test--faces-at "reasons") :to-contain
                'code-review-comment-gradient-end-face)
        ;; after the faces of the HTML, here the link's
        (let ((faces (code-review-render-test--faces-at "because")))
          (expect (car (last faces)) :to-be 'code-review-comment-gradient-end-face)
          (expect faces :to-contain 'shr-link))
        ;; the conversation of a GitHub PR is one thread
        (expect (code-review-render-test--faces-at "nice") :to-contain 'code-review-comment-face)))))

(provide 'code-review-render-test)
;;; code-review-render-test.el ends here
