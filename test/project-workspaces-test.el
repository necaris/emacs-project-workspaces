;;; project-workspaces-test.el --- ERT tests for `project-workspaces' -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'project)
(require 'project-workspaces)

;; Not defined in Emacs 29's built-in `project.el'.
(defvar project-files-relative-names)

(project-workspaces-setup)

(defmacro project-workspaces-test--with-tmp (var &rest body)
  "Create a temporary directory bound to VAR, run BODY, then delete it."
  (declare (indent 1))
  `(let ((,var (make-temp-file "project-workspaces-test-" t)))
     (unwind-protect
         (progn ,@body)
       (delete-directory ,var t))))

(defun project-workspaces-test--make-git-dir (dir &optional branch)
  "Create DIR with a `.git/' directory and optional BRANCH in HEAD.
When BRANCH is `:detached', write a detached commit SHA."
  (let ((git-dir (expand-file-name ".git" dir)))
    (make-directory git-dir t)
    (when branch
      (write-region (if (eq branch :detached)
                        "deadbeefdeadbeefdeadbeefdeadbeefdeadbeef\n"
                      (format "ref: refs/heads/%s\n" branch))
                    nil (expand-file-name "HEAD" git-dir) nil 'silent))))

(defun project-workspaces-test--make-linked-worktree (main-dir wt-dir branch)
  "Create linked worktree WT-DIR pointing into MAIN-DIR's `.git/worktrees/'."
  (let* ((id (file-name-nondirectory (directory-file-name wt-dir)))
         (git-dir (expand-file-name (concat ".git/worktrees/" id) main-dir)))
    (make-directory git-dir t)
    (make-directory wt-dir t)
    (write-region (format "gitdir: %s\n" git-dir)
                  nil (expand-file-name ".git" wt-dir) nil 'silent)
    (write-region (if (eq branch :detached)
                      "deadbeefdeadbeefdeadbeefdeadbeefdeadbeef\n"
                    (format "ref: refs/heads/%s\n" branch))
                  nil (expand-file-name "HEAD" git-dir) nil 'silent)))

(ert-deftest project-workspaces-test/parse-matrix ()
  "Verify `project-workspaces-parse' across nested, symlink, standalone, and negative cases."
  (project-workspaces-test--with-tmp tmp
    (let* ((work-a (expand-file-name "work-a" tmp))
           (personal (expand-file-name "personal" tmp))
           ;; Case 1: nested org linked worktree with flattened dir vs slashed branch.
           (infra-main (expand-file-name ".worktrees/acme-west/cloud-infra/develop" work-a))
           (infra-wt (expand-file-name ".worktrees/acme-west/cloud-infra/feat-cache-worker-image" work-a))
           ;; Case 2: primary symlink + subproject + detached HEAD.
           (cli-main (expand-file-name ".worktrees/acme-west/cloud-cli/develop" work-a))
           (cli-sub (expand-file-name "modules/foo" cli-main))
           (cli-sym (expand-file-name "acme-west/cloud-cli" work-a))
           ;; Case 3: 0-org worktree + multi-level subgroup worktree.
           (dot-wt (expand-file-name ".worktrees/dotfiles/main" personal))
           (subgrp-wt (expand-file-name ".worktrees/acme-west/platform/svc/develop" work-a))
           ;; Case 4: standalone repos (0 org and nested org) with subdir.
           (standalone (expand-file-name "gptel-agent" personal))
           (standalone-sub (expand-file-name "test" standalone))
           (org-standalone (expand-file-name "some-org/plain-repo" work-a))
           ;; Case 5: external .worktrees/ and negative cases.
           (ext-wt (expand-file-name "other/.worktrees/foo/feat" tmp))
           (orphan (expand-file-name ".worktrees/acme-west/cloud-infra/scale-cache-master/scripts" work-a))
           (dotdir (expand-file-name ".claude/commands" work-a))
           (ordinary (expand-file-name "standalone" tmp))
           (project-workspaces-dirs (list work-a personal)))
      (project-workspaces-test--make-git-dir infra-main "develop")
      (project-workspaces-test--make-linked-worktree
       infra-main infra-wt "feat/cache-worker-image")
      (project-workspaces-test--make-git-dir cli-main :detached)
      (make-directory cli-sub t)
      (make-directory (file-name-directory cli-sym) t)
      (make-symbolic-link "../.worktrees/acme-west/cloud-cli/develop" cli-sym)
      (project-workspaces-test--make-git-dir dot-wt "main")
      (project-workspaces-test--make-git-dir subgrp-wt "develop")
      (project-workspaces-test--make-git-dir standalone "fd-glob")
      (make-directory standalone-sub t)
      (project-workspaces-test--make-git-dir org-standalone "main")
      (project-workspaces-test--make-git-dir ext-wt "feat")
      (make-directory orphan t)
      (make-directory dotdir t)
      (make-directory ordinary t)

      ;; Case 1: linked worktree, worktree != branch.
      (let ((info (project-workspaces-parse infra-wt)))
        (should (project-workspaces-info-p info))
        (should (equal (project-workspaces-info-workspace info) "work-a"))
        (should (equal (project-workspaces-info-org info) "acme-west"))
        (should (equal (project-workspaces-info-repo info) "cloud-infra"))
        (should (equal (project-workspaces-info-worktree info) "feat-cache-worker-image"))
        (should (equal (project-workspaces-info-branch info) "feat/cache-worker-image"))
        (should-not (project-workspaces-info-subdir info))
        (should (equal (project-workspaces-format-info info)
                       "cloud-infra/feat/cache-worker-image"))
        (should (equal (project-workspaces-format-info info t)
                       "cloud-infra")))

      ;; Case 2: primary symlink + subproject + detached HEAD falls back to worktree.
      (let ((info (project-workspaces-parse (expand-file-name "modules/foo" cli-sym))))
        (should (equal (project-workspaces-info-workspace info) "work-a"))
        (should (equal (project-workspaces-info-org info) "acme-west"))
        (should (equal (project-workspaces-info-repo info) "cloud-cli"))
        (should (equal (project-workspaces-info-worktree info) "develop"))
        (should-not (project-workspaces-info-branch info))
        (should (equal (project-workspaces-info-subdir info) "modules/foo"))
        (should (equal (project-workspaces-format-info info)
                       "cloud-cli/develop/modules/foo"))
        (should (equal (project-workspaces-format-info info t)
                       "cloud-cli/modules/foo")))

      ;; Case 3: 0-org and 2-level subgroup worktrees.
      (let ((info (project-workspaces-parse dot-wt)))
        (should (equal (project-workspaces-info-workspace info) "personal"))
        (should-not (project-workspaces-info-org info))
        (should (equal (project-workspaces-info-repo info) "dotfiles"))
        (should (equal (project-workspaces-info-worktree info) "main"))
        (should (equal (project-workspaces-info-branch info) "main"))
        (should (equal (project-workspaces-format-info info) "dotfiles/main")))
      (let ((info (project-workspaces-parse subgrp-wt)))
        (should (equal (project-workspaces-info-org info) "acme-west/platform"))
        (should (equal (project-workspaces-info-repo info) "svc"))
        (should (equal (project-workspaces-format-info info) "svc/develop")))

      ;; Case 4: standalone repos omit branch slot.
      (let ((info (project-workspaces-parse standalone-sub)))
        (should (equal (project-workspaces-info-workspace info) "personal"))
        (should-not (project-workspaces-info-org info))
        (should (equal (project-workspaces-info-repo info) "gptel-agent"))
        (should-not (project-workspaces-info-worktree info))
        (should (equal (project-workspaces-info-branch info) "fd-glob"))
        (should (equal (project-workspaces-info-subdir info) "test"))
        (should (equal (project-workspaces-format-info info) "gptel-agent/test"))
        (should (equal (project-workspaces-format-info info t) "gptel-agent/test")))
      (let ((info (project-workspaces-parse org-standalone)))
        (should (equal (project-workspaces-info-org info) "some-org"))
        (should (equal (project-workspaces-info-repo info) "plain-repo"))
        (should-not (project-workspaces-info-worktree info))
        (should (equal (project-workspaces-format-info info) "plain-repo")))

      ;; Case 5: external .worktrees/ and negative cases.
      (let ((info (project-workspaces-parse ext-wt)))
        (should-not (project-workspaces-info-workspace info))
        (should-not (project-workspaces-info-org info))
        (should (equal (project-workspaces-info-repo info) "foo"))
        (should (equal (project-workspaces-info-worktree info) "feat"))
        (should (equal (project-workspaces-info-branch info) "feat"))
        (should (equal (project-workspaces-format-info info) "foo/feat"))
        (should (equal (project-workspaces-format-info info t) "foo")))
      (should-not (project-workspaces-parse orphan))
      (should-not (project-workspaces-parse dotdir))
      (should-not (project-workspaces-parse ordinary))
      (should-not (project-workspaces-parse "/ssh:host:/home/u/repos/work-a/.worktrees/a/develop")))))

(ert-deftest project-workspaces-test/disambiguation-ladder ()
  "Verify minimal disambiguation across none, workspace, org, and both levels."
  (project-workspaces-test--with-tmp tmp
    (let* ((work-a (expand-file-name "work-a" tmp))
           (work-b (expand-file-name "work-b" tmp))
           ;; Unique repo (multiple worktrees still count as one owner).
           (uniq-a (expand-file-name ".worktrees/acme-west/cloud-cli/develop" work-a))
           (uniq-b (expand-file-name ".worktrees/acme-west/cloud-cli/feat-x" work-a))
           ;; Cross-workspace collision -> 'workspace.
           (ws-a (expand-file-name ".worktrees/acme-west/ops-automation/main" work-a))
           (ws-b (expand-file-name ".worktrees/acme/ops-automation/main" work-b))
           ;; Same-workspace, different-org collision -> 'org.
           (org-a (expand-file-name ".worktrees/tools/repo-sync/develop" work-a))
           (org-b (expand-file-name ".worktrees/acme-west/repo-sync/develop" work-a))
           ;; 3-way collision across both workspace and org -> 'both.
           (both-1 (expand-file-name ".worktrees/org-a/shared/main" work-a))
           (both-2 (expand-file-name ".worktrees/org-b/shared/main" work-a))
           (both-3 (expand-file-name ".worktrees/org-a/shared/main" work-b))
           ;; Same-workspace nil-org vs non-nil-org -> 'both.
           (nilorg-1 (expand-file-name "mixed" work-a))
           (nilorg-2 (expand-file-name ".worktrees/team/mixed/main" work-a))
           (project-workspaces-dirs (list work-a work-b)))
      (project-workspaces-test--make-git-dir uniq-a "develop")
      (project-workspaces-test--make-linked-worktree uniq-a uniq-b "feat/x")
      (project-workspaces-test--make-git-dir ws-a "main")
      (project-workspaces-test--make-git-dir ws-b "main")
      (project-workspaces-test--make-git-dir org-a "develop")
      (project-workspaces-test--make-git-dir org-b "develop")
      (project-workspaces-test--make-git-dir both-1 "main")
      (project-workspaces-test--make-git-dir both-2 "main")
      (project-workspaces-test--make-git-dir both-3 "main")
      (project-workspaces-test--make-git-dir nilorg-1 "main")
      (project-workspaces-test--make-git-dir nilorg-2 "main")

      (should (equal (project-workspaces-dir-name uniq-a) "cloud-cli/develop"))
      (should (equal (project-workspaces-dir-name uniq-b) "cloud-cli/feat/x"))

      (should (equal (project-workspaces-dir-name ws-a) "work-a/ops-automation/main"))
      (should (equal (project-workspaces-dir-name ws-b) "work-b/ops-automation/main"))
      (should (equal (project-workspaces-dir-name ws-a t) "work-a/ops-automation"))

      (should (equal (project-workspaces-dir-name org-a) "tools/repo-sync/develop"))
      (should (equal (project-workspaces-dir-name org-b) "acme-west/repo-sync/develop"))
      (should (equal (project-workspaces-dir-name org-a t) "tools/repo-sync"))

      (should (equal (project-workspaces-dir-name both-1) "work-a/org-a/shared/main"))
      (should (equal (project-workspaces-dir-name both-2) "work-a/org-b/shared/main"))
      (should (equal (project-workspaces-dir-name both-3) "work-b/org-a/shared/main"))

      (should (equal (project-workspaces-dir-name nilorg-1) "work-a/mixed"))
      (should (equal (project-workspaces-dir-name nilorg-2) "work-a/team/mixed/main")))))

(ert-deftest project-workspaces-test/picker-churn-and-vc-refresh ()
  "Verify live picker discovery (skipping symlinks), disambiguation updates, and VC cache eviction."
  (project-workspaces-test--with-tmp tmp
    (let* ((work-a (expand-file-name "work-a" tmp))
           (work-b (expand-file-name "work-b" tmp))
           (wt-a (expand-file-name ".worktrees/acme-west/svc/develop" work-a))
           (sym-a (expand-file-name "acme-west/svc" work-a))
           (standalone (expand-file-name "team/tool" work-a))
           (project-workspaces-dirs (list work-a work-b)))
      (project-workspaces-test--make-git-dir wt-a "develop")
      (make-directory (file-name-directory sym-a) t)
      (make-symbolic-link "../.worktrees/acme-west/svc/develop" sym-a)
      (project-workspaces-test--make-git-dir standalone "main")

      ;; Picker keeps full WS[/ORG]/REPO[/WORKTREE] labels and skips workspace symlinks.
      (let ((cands (project-workspaces--repo-candidates)))
        (should (assoc "work-a/acme-west/svc/develop" cands))
        (should (assoc "work-a/team/tool" cands))
        (should (= (length cands) 2)))
      (should (equal (project-workspaces-dir-name wt-a) "svc/develop"))

      ;; Adding a new worktree and a colliding repo shows up immediately on next picker scan.
      (let ((wt-b (expand-file-name ".worktrees/acme-west/svc/feat-new" work-a))
            (wt-other (expand-file-name ".worktrees/acme/svc/main" work-b)))
        (project-workspaces-test--make-linked-worktree wt-a wt-b "feat/new")
        (project-workspaces-test--make-git-dir wt-other "main")
        (let ((cands (project-workspaces--repo-candidates)))
          (should (assoc "work-a/acme-west/svc/feat-new" cands))
          (should (assoc "work-b/acme/svc/main" cands)))
        ;; Disambiguation refreshed by the picker scan.
        (should (equal (project-workspaces-dir-name wt-a) "work-a/svc/develop"))
        (should (equal (project-workspaces-dir-name wt-other) "work-b/svc/main")))

      ;; `vc-refresh-state' invalidation lets a checked-out branch change take effect.
      (let ((proj (cons 'transient (file-name-as-directory wt-a))))
        (cl-letf (((symbol-function 'project-current) (lambda (&rest _) proj)))
          (with-temp-buffer
            (setq default-directory (file-name-as-directory wt-a))
            (should (equal (project-workspaces-current-name) "work-a/svc/develop"))
            (write-region "ref: refs/heads/hotfix/urgent\n" nil
                          (expand-file-name ".git/HEAD" wt-a) nil 'silent)
            ;; Still cached until VC refreshes or `project-workspaces-refresh' runs.
            (should (equal (project-workspaces-current-name) "work-a/svc/develop"))
            (project-workspaces--invalidate-current)
            (should (equal (project-workspaces-current-name) "work-a/svc/hotfix/urgent"))
            (should (equal (project-workspaces-current-name t) "work-a/svc"))))))))
(ert-deftest project-workspaces-test/fd-listing-and-refresh ()
  "Verify `project-workspaces--use-fd' flags, filtering, fallbacks, and `project-workspaces-refresh'."
  (project-workspaces-test--with-tmp tmp
    (let* ((args-log (expand-file-name "fd-args.txt" tmp))
           (fake-fd (expand-file-name "fake-fd" tmp))
           (orig-calls 0)
           (orig-fn (lambda (&rest _) (cl-incf orig-calls) '("fallback.el"))))
      (write-region
       (format "#!/bin/sh\nprintf '%%s\\n' \"$@\" > %s\nprintf 'a.el\\0b.txt\\0sub/c.el\\0'\n"
               (shell-quote-argument args-log))
       nil fake-fd nil 'silent)
      (set-file-modes fake-fd #o755)
      ;; Relative names, ignores (`./' stripped), wildcard filter, and `--no-require-git'.
      (let ((project-workspaces--fd-program fake-fd)
            (project-files-relative-names t)
            (project-workspaces--include-all nil))
        (should (equal (project-workspaces--use-fd orig-fn tmp '("./dist" "*.log") "*.el")
                       '("a.el" "sub/c.el")))
        (let ((argv (split-string (with-temp-buffer
                                    (insert-file-contents args-log)
                                    (buffer-string))
                                  "\n" t)))
          (should (member "--no-require-git" argv))
          (should (member "--strip-cwd-prefix=always" argv))
          (should (member "--exclude=/dist" argv))
          (should (member "--exclude=*.log" argv))))
      ;; `include-all' switches to `--no-ignore', and absolute mode passes the dir path.
      (let ((project-workspaces--fd-program fake-fd)
            (project-files-relative-names nil))
        (project-workspaces--track-include-all
         (lambda (&rest _)
           (project-workspaces--use-fd orig-fn tmp nil nil))
         nil nil nil t)
        (let ((argv (split-string (with-temp-buffer
                                    (insert-file-contents args-log)
                                    (buffer-string))
                                  "\n" t)))
          (should (member "--no-ignore" argv))
          (should-not (member "--strip-cwd-prefix=always" argv))))
      ;; Remote dirs, missing fd, and non-zero exit all delegate to `orig'.
      (let ((project-workspaces--fd-program fake-fd))
        (should (equal (project-workspaces--use-fd orig-fn "/ssh:host:/tmp/" nil) '("fallback.el"))))
      (let ((project-workspaces--fd-program nil))
        (should (equal (project-workspaces--use-fd orig-fn tmp nil) '("fallback.el"))))
      (write-region "#!/bin/sh\nexit 2\n" nil fake-fd nil 'silent)
      (let ((project-workspaces--fd-program fake-fd))
        (should (equal (project-workspaces--use-fd orig-fn tmp nil) '("fallback.el"))))
      (should (= orig-calls 3)))
    ;; `project-workspaces-refresh' clears all three caches.
    (let ((project-workspaces--roots-cache '(dummy))
          (project-workspaces--disambiguation (make-hash-table :test #'equal))
          (project-workspaces--current-cache (make-hash-table :test #'equal)))
      (puthash "/tmp/" 'none project-workspaces--current-cache)
      (project-workspaces-refresh)
      (should-not project-workspaces--roots-cache)
      (should-not project-workspaces--disambiguation)
      (should (= (hash-table-count project-workspaces--current-cache) 0)))))

(provide 'project-workspaces-test)
;;; project-workspaces-test.el ends here
