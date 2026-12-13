;;; code-review-db-prune-test.el --- Specs of pruning code-review's database -*- lexical-binding: t; -*-

;;; Commentary:

;; The sandbox database is shared with the other specs, so these only
;; look at their own rows.

;;; Code:

(require 'buttercup)
(require 'code-review)

(defun code-review-db-prune-test--rows (owner)
  "Ids and numbers of OWNER's pullreq rows, newest first."
  (emacsql (code-review-db)
           [:select [id number] :from pullreq :where (= owner $s1) :order-by [(desc rowid)]]
           owner))

(defun code-review-db-prune-test--open (owner number &rest slots)
  "Store an open of PR NUMBER of OWNER, with SLOTS; return its id."
  (let ((code-review-db-prune-on-open nil)
        (pr (code-review-github-repo :owner owner :repo "r" :number number)))
    (oset pr raw-diff (make-string 2000 ?x))
    (cl-loop for (slot value) on slots by #'cddr
             do (eieio-oset pr (intern (substring (symbol-name slot) 1)) value))
    (code-review-db--pullreq-create pr)
    (oref pr id)))

(describe "Pruning code-review's database"
  :var (owner)
  (before-each
    (setq owner (format "prune-%s" (random 100000)))
    (setq-default code-review-db--pullreq-id nil))

  (it "keeps the newest copy of each PR and only the most recent PRs"
    (let ((old (code-review-db-prune-test--open owner 1)))
      (code-review-db-prune-test--open owner 1)
      (code-review-db-prune-test--open owner 2)
      (code-review-db-prune-test--open owner 3)
      (setq-default code-review-db--pullreq-id nil)
      (let ((code-review-db-keep-pullreqs 2))
        ;; other specs' rows count too: keep a window that includes ours
        (cl-letf (((symbol-function 'code-review-db--live-pullreq-ids) #'ignore))
          (code-review-db-prune)))
      (let ((rows (code-review-db-prune-test--rows owner)))
        (expect (mapcar #'cadr rows) :to-equal '(3 2))
        (expect (assoc old rows) :to-be nil))))

  (it "keeps unfinished saved reviews and the PRs of review buffers"
    (let* ((saved (code-review-db-prune-test--open owner 1 :saved t))
           (finished (code-review-db-prune-test--open owner 1 :saved t :finished t))
           (shown (code-review-db-prune-test--open owner 2))
           (stale (code-review-db-prune-test--open owner 2)))
      (code-review-db-prune-test--open owner 3)
      (setq-default code-review-db--pullreq-id nil)
      (with-temp-buffer
        (setq-local code-review-db--pullreq-id shown)
        (let ((code-review-db-keep-pullreqs 0))
          (code-review-db-prune)))
      (let ((ids (mapcar #'car (code-review-db-prune-test--rows owner))))
        (expect ids :to-contain saved)
        (expect ids :to-contain shown)
        (expect ids :not :to-contain finished)
        (expect ids :not :to-contain stale)
        (expect (length ids) :to-equal 2))))

  (it "deletes a pruned PR's buffer and path rows too"
    (let ((id (code-review-db-prune-test--open owner 1)))
      (setq-default code-review-db--pullreq-id id)
      (code-review-db--curr-path-update "a.c")
      (expect (emacsql (code-review-db) [:select id :from buffer :where (= pullreq $s1)] id)
              :not :to-be nil)
      (setq-default code-review-db--pullreq-id nil)
      (let ((code-review-db-keep-pullreqs 0))
        (code-review-db-prune))
      (expect (emacsql (code-review-db) [:select id :from buffer :where (= pullreq $s1)] id)
              :to-be nil)
      (expect (emacsql (code-review-db) [:select id :from path :where (= buffer $s1)] id)
              :to-be nil)))

  (it "shrinks the file when asked or when much of it is free"
    (code-review-db-prune-test--open owner 1)
    (setq-default code-review-db--pullreq-id nil)
    (let ((code-review-db-keep-pullreqs 0)
          (code-review-db-vacuum-threshold 0))
      (expect (code-review-db-prune) :to-be-greater-than 0)
      (expect (caar (emacsql (code-review-db) [:pragma freelist-count])) :to-equal 0)))

  (it "deletes the copies of one PR, sparing unfinished reviews and open buffers"
    (let* ((saved (code-review-db-prune-test--open owner 1 :saved t))
           (shown (code-review-db-prune-test--open owner 1))
           (stale (code-review-db-prune-test--open owner 1))
           (other (code-review-db-prune-test--open owner 2)))
      (setq-default code-review-db--pullreq-id nil)
      (with-temp-buffer
        (setq-local code-review-db--pullreq-id shown)
        (expect (code-review-db-delete-pr owner "r" 1) :to-equal 1))
      (let ((ids (mapcar #'car (code-review-db-prune-test--rows owner))))
        (expect ids :to-have-same-items-as (list saved shown other))
        (expect ids :not :to-contain stale))
      ;; once the buffer is gone, its copy goes too
      (setq-default code-review-db--pullreq-id nil)
      (expect (code-review-db-delete-pr owner "r" 1) :to-equal 1)
      (expect (mapcar #'cadr (code-review-db-prune-test--rows owner)) :to-have-same-items-as '(1 2))))

  (it "runs when a PR is opened, and never breaks opening"
    (spy-on 'code-review-db-prune :and-throw-error 'error)
    (spy-on 'message)
    (let ((code-review-db-prune-on-open t))
      (expect (code-review-db--pullreq-create
               (code-review-github-repo :owner owner :repo "r" :number 9))
              :not :to-throw))
    (expect 'code-review-db-prune :to-have-been-called)))

(provide 'code-review-db-prune-test)
;;; code-review-db-prune-test.el ends here
