;;; code-review-own-pr-test.el --- Specs of reviews that keep their own PR -*- lexical-binding: t; -*-
;;; Commentary:
;; A review buffer may hold its PR and its name in buffer-local values,
;; while the other reviews share one buffer.
;;; Code:

(require 'code-review-test-util)

(describe "A review buffer that keeps its own PR"
  :var (own own-id other-id)
  (before-each
    (delete-other-windows)
    (let ((code-review-new-buffer-window-strategy #'switch-to-buffer))
      (code-review-test-render '((title . "Own"))))
    (setq own-id code-review-db--pullreq-id
          own (get-buffer-create "*code-review-own*"))
    (with-current-buffer own
      (setq-local code-review-db--pullreq-id own-id
                  code-review-buffer-name (buffer-name)))
    (let ((code-review-new-buffer-window-strategy #'switch-to-buffer))
      (code-review-test-render '((title . "Other"))))
    (setq other-id (default-value 'code-review-db--pullreq-id)))
  (after-each
    (code-review-comment-reset-global-vars)
    (kill-buffer own)
    (when (get-buffer code-review-buffer-name) (kill-buffer code-review-buffer-name))
    (delete-other-windows))
  (cl-flet ((title () (alist-get 'title (code-review-db--pullreq-raw-infos))))

    (it "does not take the PR of the review opened after it"
      (expect own-id :not :to-equal other-id)
      (expect (with-current-buffer own (title)) :to-equal "Own")
      (expect (with-temp-buffer (title)) :to-equal "Other"))

    (it "keeps it when its mode starts again"
      (with-current-buffer own
        (code-review-mode)
        (expect code-review-db--pullreq-id :to-equal own-id)
        (expect code-review-buffer-name :to-equal "*code-review-own*")))

    (it "runs its asynchronous callbacks on it"
      (let ((fn (with-current-buffer own (code-review-utils-bind-pr #'title))))
        (expect (with-temp-buffer (funcall fn)) :to-equal "Own")))

    (it "sends what its editor holds to it"
      (let (sent)
        (spy-on 'code-review-send-title
                :and-call-fake (lambda (pr _cb) (setq sent (oref pr id))))
        (switch-to-buffer own)
        (code-review-set-title)
        (set-buffer (window-buffer (selected-window)))
        (erase-buffer)
        (insert "New title")
        (code-review-comment-commit)
        (expect sent :to-equal own-id)))

    (it "is left alone by a review opened from it"
      (let ((code-review--shared-buffer-name "*Code Review*") seen)
        (spy-on 'code-review--build-buffer
                :and-call-fake (lambda (name &rest _)
                                 (setq seen (list name code-review-buffer-name (title)))))
        (with-current-buffer own
          (code-review--open-shared
           (lambda () (setq code-review-db--pullreq-id other-id)))
          (expect seen :to-equal '("*Code Review*" "*Code Review*" "Other"))
          (expect code-review-db--pullreq-id :to-equal own-id))))

    (it "is left alone by a saved review recovered from it"
      (let ((code-review--shared-buffer-name "*Code Review*") seen)
        (spy-on 'code-review--build-buffer
                :and-call-fake (lambda (name &rest _)
                                 (setq seen (list name code-review-db--pullreq-id
                                                  code-review-section-full-refresh?))))
        (let ((saved (with-temp-buffer (code-review-db-get-pullreq))))
          (with-current-buffer own
            (code-review--show-stored-pr saved)
            (expect seen :to-equal (list "*Code Review*" other-id nil))
            (expect code-review-db--pullreq-id :to-equal own-id)))))

    (it "takes the PR that is drawn in it"
      (let ((code-review-new-buffer-window-strategy #'switch-to-buffer))
        (with-temp-buffer (code-review--trigger-hooks "*code-review-own*")))
      (with-current-buffer own
        (expect code-review-db--pullreq-id :to-equal other-id)))))

(provide 'code-review-own-pr-test)
;;; code-review-own-pr-test.el ends here
