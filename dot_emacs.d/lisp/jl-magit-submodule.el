;;; jl-magit-submodule.el --- Resolve submodule pointer conflicts -*- lexical-binding: t; -*-

;;; Commentary:

;; `jl/magit-resolve-submodule-conflict' resolves a conflict on a submodule
;; pointer (e.g. t2-sandbox/base during a rebase) by staging the tip of a
;; branch in the submodule:
;;
;;   1. pick the conflicted submodule (the one at point, if any);
;;   2. pick a branch in it (default: the newest branch that contains and
;;      has moved past stage 2's pointer);
;;   3. check that the branch contains stage 2's pointer -- when rebasing,
;;      the commit you rebase onto -- so upstream's submodule work is kept;
;;   4. `git update-index --cacheinfo 160000,SHA,PATH'.
;;
;; Unlike `git add PATH', this doesn't depend on what the submodule has
;; checked out.  Then continue the rebase as usual (r r).

;;; Code:

(require 'seq)
(require 'magit)

(defun jl/magit--unmerged-submodules ()
  "Alist of conflicted submodules: (PATH . ((STAGE . SHA) ...)).
PATH is relative to the toplevel; STAGE is 1 (base), 2 or 3."
  (let (result)
    (dolist (line (magit-with-toplevel (magit-git-lines "ls-files" "-u")))
      (when (string-match "\\`160000 \\([0-9a-f]+\\) \\([123]\\)\t\\(.+\\)\\'" line)
        (let* ((path (match-string 3 line))
               (entry (or (assoc path result)
                          (car (push (list path) result)))))
          (push (cons (string-to-number (match-string 2 line))
                      (match-string 1 line))
                (cdr entry)))))
    (nreverse result)))

(defun jl/magit--submodule-dir (path)
  "Directory of submodule PATH (relative to the toplevel)."
  (file-name-as-directory (expand-file-name path (magit-toplevel))))

(defun jl/magit--read-submodule-conflict ()
  "Read a conflicted submodule and a branch in it; return (PATH BRANCH)."
  (let* ((conflicts (or (jl/magit--unmerged-submodules)
                        (user-error "No conflicted submodule pointers")))
         (at-point (magit-current-file))
         (path (cond ((assoc at-point conflicts) at-point)
                     ((null (cdr conflicts)) (caar conflicts))
                     ((magit-completing-read "Conflicted submodule"
                                             (mapcar #'car conflicts) nil t))))
         (theirs (alist-get 2 (cdr (assoc path conflicts))))
         (default-directory (jl/magit--submodule-dir path))
         ;; Newest branch that contains stage 2 and has moved past it:
         ;; usually your (rebased) branch with the new submodule work.
         (default
          (and theirs
               (seq-some (lambda (line)
                           (pcase-let ((`(,name ,oid) (split-string line " ")))
                             (and (not (equal oid theirs)) name)))
                         (magit-git-lines "for-each-ref" "--contains" theirs
                                          "--sort=-committerdate"
                                          "--format=%(refname:short) %(objectname)"
                                          "refs/heads")))))
    (list path
          (magit-completing-read (format "Stage branch tip in %s" path)
                                 (magit-list-local-branch-names)
                                 nil nil nil 'magit-revision-history default))))

(defun jl/magit-resolve-submodule-conflict (path branch)
  "Resolve the pointer conflict on submodule PATH with the tip of BRANCH.
BRANCH (any revision, in the submodule) must contain the stage 2
pointer, i.e. when rebasing, the one from the commit being rebased
onto; otherwise that side's submodule changes would be lost."
  (interactive (jl/magit--read-submodule-conflict))
  (let* ((stages (or (cdr (assoc path (jl/magit--unmerged-submodules)))
                     (user-error "%s has no pointer conflict" path)))
         (theirs (alist-get 2 stages))
         (sha (let ((default-directory (jl/magit--submodule-dir path)))
                (or (magit-rev-verify (concat branch "^{commit}"))
                    (user-error "%s: no commit %s" path branch))))
         (contained (or (null theirs)
                        (let ((default-directory (jl/magit--submodule-dir path)))
                          (magit-git-success "merge-base" "--is-ancestor"
                                             theirs sha)))))
    (unless contained
      (user-error "%s does not contain %s (stage 2); fetch/merge it in %s first"
                  branch (substring theirs 0 12) path))
    (magit-with-toplevel
      (magit-run-git "update-index" "--cacheinfo"
                     (format "160000,%s,%s" sha path)))
    (message "Staged %s at %s (%s)" path (substring sha 0 12) branch)))

(provide 'jl-magit-submodule)
;;; jl-magit-submodule.el ends here
