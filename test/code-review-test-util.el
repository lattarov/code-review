;;; code-review-test-util.el --- Shared helpers of the specs -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(require 'buttercup)
(require 'code-review)

(defconst code-review-test-diff
  (concat "diff --git src/a.c src/a.c\n--- src/a.c\n+++ src/a.c\n"
          "@@ -1,3 +1,3 @@ int main\n one\n-two\n+TWO\n three\n"
          "@@ -10,2 +10,3 @@ int other\n ten\n+ten and a half\n eleven\n"
          "diff --git README.md README.md\n--- README.md\n+++ README.md\n"
          "@@ -1 +1 @@\n-old title\n+new title\n")
  "A diff of two files, as stored in the database.")

(defconst code-review-test-infos
  '((title . "Add things") (number . 1) (state . "OPEN")
    (author (login . "alice") (url . "https://example.com/alice"))
    (headRefOid . "abc") (headRefName . "feature") (baseRefName . "main")
    (bodyHTML . "what it does") (bodyText . "what it does")
    (createdAt . "2021-01-01T10:00:00Z") (updatedAt . "2021-01-01T10:00:00Z")
    (comments (nodes ((author (login . "carol")) (bodyHTML . "nice")
                      (databaseId . 7) (createdAt . "2021-01-02T10:00:00Z")
                      (typename . "IssueComment"))))
    (reviews (nodes ((author (login . "bob")) (state . "COMMENTED") (bodyHTML . "")
                     (createdAt . "2021-01-03T10:00:00Z") (databaseId . 8)
                     (comments (nodes ((createdAt . "2021-01-03T10:00:00Z")
                                       (updatedAt . "2021-01-03T10:00:00Z")
                                       (bodyHTML . "why loud?") (bodyText . "why loud?")
                                       (position . 3) (originalPosition . 3)
                                       (diffHunk . "@@ -1,3 +1,3 @@ int main\n one\n-two\n+TWO")
                                       (path . "src/a.c") (databaseId . 9))))))))
  "Infos of a Github PR with a conversation comment and a diff comment.")

(defun code-review-test-render (&optional infos diff)
  "Draw the review of a Github PR with INFOS and DIFF; return its buffer.
INFOS come before, and so replace, those of `code-review-test-infos'."
  ;; from a neutral buffer, as `code-review-start' does: the current one
  ;; may keep a PR of its own
  (with-temp-buffer
    (code-review-db--pullreq-create
     (code-review-github-repo :owner "o" :repo "r" :number "1"))
    (code-review-db--pullreq-raw-infos-update (append infos code-review-test-infos))
    (code-review-db--pullreq-raw-diff-update (or diff code-review-test-diff))
    (setq code-review-comment-cursor-pos nil)
    (code-review--trigger-hooks code-review-buffer-name))
  (get-buffer code-review-buffer-name))

(defun code-review-test-clean-up ()
  "Kill the review buffer, if there is one, and leave one window."
  (when (get-buffer code-review-buffer-name) (kill-buffer code-review-buffer-name))
  (delete-other-windows))

(defun code-review-test-section (type &optional n)
  "The Nth (default first) section of TYPE in the current buffer."
  (let (found)
    (magit-map-sections (lambda (s) (when (eq (oref s type) type) (push s found))))
    (nth (or n 0) (nreverse found))))

(provide 'code-review-test-util)
;;; code-review-test-util.el ends here
