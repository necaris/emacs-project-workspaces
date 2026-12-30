;;; project-workspaces.el --- Workspace repo/worktree picker, naming, and fd listing  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Rami Chowdhury

;; Author: Rami Chowdhury <rami.chowdhury@gmail.com>
;; URL: https://github.com/necaris/emacs-project-workspaces
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: project, tools, convenience

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Workspace-aware repository and worktree picker, compact `project-name'
;; formatting with automatic workspace/org disambiguation, and an `fd'-backed
;; `project--files-in-directory' accelerator.
;;
;; Expects workspace roots configured via `project-workspaces-dirs', laid out
;; with primary checkouts (or symlinks) at `WORKSPACE/[ORG/]REPO' and linked
;; worktrees under `WORKSPACE/.worktrees/[ORG/]REPO/WORKTREE'.
;;
;; Integrates optionally with `transient', `embark', `magit', `agent-shell',
;; and `worktrunk' when those packages are installed.

;;; Code:

(require 'cl-lib)
(eval-when-compile
  (require 'subr-x)
  (when (bound-and-true-p byte-compile-current-file)
    (require 'transient)))
(defvar embark-around-action-hooks)
(defvar embark-file-map)
(defvar embark-target-injection-hooks)
(defvar embark-transformer-alist)
(defvar project-files-relative-names)

(declare-function agent-shell "agent-shell")
(declare-function embark--cd "embark")
(declare-function embark--ignore-target "embark")
(declare-function magit-status "magit-status")
(declare-function project-current "project")
(declare-function project-name "project")
(declare-function project-root "project")
(declare-function project-switch-project "project")
(declare-function project-workspaces--dispatch "project-workspaces")
(declare-function transient--set-layout "transient")
(declare-function transient-prefix "transient")
(declare-function transient-setup "transient")
(declare-function worktrunk-agent-shell "worktrunk")
(declare-function worktrunk-dispatch "worktrunk")
(declare-function worktrunk-list "worktrunk")
(declare-function worktrunk-switch "worktrunk")
(declare-function worktrunk-switch-create "worktrunk")

(defgroup project-workspaces nil
  "Workspace-aware repository/worktree navigation and `project.el' helpers."
  :group 'project
  :prefix "project-workspaces-")

(defcustom project-workspaces-dirs nil
  "Workspaces laid out as PATH/ symlinks plus .worktrees/PATH/BRANCH/."
  :type '(repeat directory)
  :group 'project-workspaces)

(cl-defstruct (project-workspaces-info
               (:constructor project-workspaces-info--create)
               (:copier nil))
  "Parsed workspace/repository identity for a local directory.
Slots:
- `dir': canonical `file-truename' without trailing slash.
- `git-root': nearest ancestor holding `.git'.
- `workspace': workspace name (e.g. \"work\"), or nil outside workspaces.
- `org': subgroup/org path between workspace and repo, or nil.
- `repo': repository name.
- `worktree': worktree directory under `.worktrees/', or nil for standalone.
- `branch': checked-out Git branch from `.git/HEAD', or nil when detached.
- `subdir': relative path below `git-root', or nil."
  dir git-root workspace org repo worktree branch subdir)

(defvar project-workspaces--ready nil
  "Non-nil after package init so `project-current' uses the active `project'.")

(defvar project-workspaces--include-all nil
  "Non-nil while `project-find-file-in' lists ignored files too.")

(defvar project-workspaces--roots-cache nil
  "Cached (DIRS . ((TRUE-ROOT . NAME) ...)) for `project-workspaces-dirs'.")

(defvar project-workspaces--disambiguation nil
  "Hash table mapping repo name to `none', `workspace', `org', or `both'.")

(defvar project-workspaces--current-cache (make-hash-table :test #'equal)
  "Hash table mapping `default-directory' to info, override string, or `none'.")

(defvar project-workspaces--last-candidates nil
  "Active candidate alist during `project-workspaces--read-repo' for Embark.")

(defvar project-workspaces--fd-program 'unset
  "Cached path to `fd', nil if unavailable, or `unset'.")

(defun project-workspaces--roots ()
  "Return ((TRUE-ROOT . NAME) ...) for `project-workspaces-dirs', cached.
Invalidates disambiguation and current-directory caches whenever
`project-workspaces-dirs' changes."
  (unless (and project-workspaces--roots-cache
               (equal (car project-workspaces--roots-cache) project-workspaces-dirs))
    (setq project-workspaces--disambiguation nil)
    (clrhash project-workspaces--current-cache)
    (setq project-workspaces--roots-cache
          (cons (copy-sequence project-workspaces-dirs)
                (mapcar (lambda (ws)
                          (let ((root (file-name-as-directory (file-truename ws))))
                            (cons root (file-name-nondirectory
                                        (directory-file-name root)))))
                        project-workspaces-dirs))))
  (cdr project-workspaces--roots-cache))

;;;###autoload
(defun project-workspaces-refresh ()
  "Clear cached workspace disambiguation and active-directory lookups."
  (interactive)
  (setq project-workspaces--roots-cache nil
        project-workspaces--disambiguation nil)
  (clrhash project-workspaces--current-cache))

(defun project-workspaces--invalidate-current (&rest _)
  "Evict `default-directory' from `project-workspaces--current-cache'."
  (when (stringp default-directory)
    (remhash default-directory project-workspaces--current-cache)))

(defun project-workspaces--find-git-root (dir &optional stop-dir)
  "Return the nearest ancestor of DIR holding `.git', or nil.
When STOP-DIR is non-nil, stop before reaching STOP-DIR itself."
  (let ((cur dir)
        (stop (and stop-dir (directory-file-name stop-dir)))
        found)
    (while (and cur (not found) (or (null stop) (not (equal cur stop))))
      (if (file-exists-p (expand-file-name ".git" cur))
          (setq found cur)
        (let ((parent (directory-file-name (file-name-directory cur))))
          (setq cur (unless (equal parent cur) parent)))))
    found))

(defun project-workspaces--git-branch (git-root)
  "Return the checked-out Git branch name for GIT-ROOT, or nil if detached."
  (let* ((dotgit (expand-file-name ".git" git-root))
         (git-dir
          (cond
           ((file-directory-p dotgit) dotgit)
           ((file-regular-p dotgit)
            (with-temp-buffer
              (insert-file-contents dotgit nil 0 1024)
              (let ((line (string-trim (buffer-string))))
                (when (string-match "\\`gitdir:[ \t]*\\(.+\\)\\'" line)
                  (expand-file-name (match-string 1 line) git-root)))))))
         (head-file (and git-dir (expand-file-name "HEAD" git-dir))))
    (when (and head-file (file-readable-p head-file))
      (with-temp-buffer
        (insert-file-contents head-file nil 0 512)
        (let ((head (string-trim (buffer-string))))
          (when (string-prefix-p "ref: refs/heads/" head)
            (let ((branch (substring head (length "ref: refs/heads/"))))
              (unless (string-empty-p branch) branch))))))))

(defun project-workspaces--split-repo-path (rel worktree-p)
  "Split REL into (ORG REPO WORKTREE), or nil if REL has too few segments.
When WORKTREE-P is non-nil, REL ends with REPO/WORKTREE; otherwise REPO."
  (let ((parts (split-string rel "/" t)))
    (if worktree-p
        (when (>= (length parts) 2)
          (let* ((wt (car (last parts)))
                 (rest (butlast parts))
                 (repo (car (last rest)))
                 (org-parts (butlast rest)))
            (list (and org-parts (mapconcat #'identity org-parts "/")) repo wt)))
      (when (>= (length parts) 1)
        (let* ((repo (car (last parts)))
               (org-parts (butlast parts)))
          (list (and org-parts (mapconcat #'identity org-parts "/")) repo nil))))))

(defun project-workspaces-parse (dir)
  "Parse local directory DIR into a `project-workspaces-info', or nil.
Requires a `.git' directory or file at or above DIR (within its workspace
when under `project-workspaces-dirs').  Returns nil for remote, non-Git,
or ordinary directories outside workspaces and `.worktrees/'."
  (when (and (stringp dir) (not (file-remote-p dir)))
    (let* ((true (directory-file-name (file-truename dir)))
           (ws (cl-find-if (lambda (entry)
                             (and (string-prefix-p (car entry) true)
                                  (> (length true) (length (car entry)))))
                           (project-workspaces--roots)))
           (git-root (project-workspaces--find-git-root true (car ws))))
      (when git-root
        (let* ((subdir (when (> (length true) (length git-root))
                         (substring true (1+ (length git-root)))))
               (parsed
                (cond
                 (ws
                  (let ((rel (substring git-root (length (car ws)))))
                    (if (string-prefix-p ".worktrees/" rel)
                        (project-workspaces--split-repo-path
                         (substring rel (length ".worktrees/")) t)
                      (unless (string-prefix-p "." rel)
                        (project-workspaces--split-repo-path rel nil)))))
                 (t
                  (when-let* ((pos (string-search "/.worktrees/" git-root))
                              (start (+ pos (length "/.worktrees/")))
                              ((< start (length git-root))))
                    (project-workspaces--split-repo-path
                     (substring git-root start) t))))))
          (when parsed
            (project-workspaces-info--create
             :dir true
             :git-root git-root
             :workspace (cdr ws)
             :org (nth 0 parsed)
             :repo (nth 1 parsed)
             :worktree (nth 2 parsed)
             :branch (project-workspaces--git-branch git-root)
             :subdir subdir)))))))

(defun project-workspaces--find-git-dirs (dir &optional skip-symlinks)
  "Return Git root directories under DIR, stopping recursion at `.git'.
When SKIP-SYMLINKS is non-nil, ignore symbolic links."
  (mapcan
   (lambda (entry)
     (let ((path (car entry))
           (type (file-attribute-type (cdr entry))))
       (when (if skip-symlinks (eq type t) (file-directory-p path))
         (if (file-exists-p (expand-file-name ".git" path))
             (list path)
           (project-workspaces--find-git-dirs path skip-symlinks)))))
   (directory-files-and-attributes dir t "\\`[^.]" t)))

(defun project-workspaces--compute-disambiguation (owners-table)
  "Return a hash table mapping repo name to its disambiguation level.
OWNERS-TABLE maps each repo name to a list of unique (WORKSPACE . ORG) pairs."
  (let ((table (make-hash-table :test #'equal)))
    (maphash
     (lambda (repo owners)
       (puthash
        repo
        (cond
         ((<= (length owners) 1) 'none)
         ((let ((workspaces (mapcar #'car owners)))
            (= (length workspaces)
               (length (delete-dups (copy-sequence workspaces)))))
          'workspace)
         ((let ((orgs (mapcar #'cdr owners)))
            (and (not (memq nil orgs))
                 (= (length orgs)
                    (length (delete-dups (copy-sequence orgs))))))
          'org)
         (t 'both))
        table))
     owners-table)
    table))

(defun project-workspaces--scan ()
  "Scan `project-workspaces-dirs', updating disambiguation and candidates.
Returns an alist of (LABEL . DIR) for completion."
  (let ((owners (make-hash-table :test #'equal))
        candidates)
    (cl-flet ((record (ws-name rel worktree-p dir)
                (when-let* ((parsed (project-workspaces--split-repo-path rel worktree-p)))
                  (let* ((org (nth 0 parsed))
                         (repo (nth 1 parsed))
                         (owner (cons ws-name org))
                         (existing (gethash repo owners)))
                    (unless (member owner existing)
                      (puthash repo (cons owner existing) owners))
                    (push (cons (concat ws-name "/" rel) dir) candidates)))))
      (dolist (ws (project-workspaces--roots))
        (let ((ws-dir (car ws))
              (ws-name (cdr ws)))
          (when (file-directory-p ws-dir)
            (let ((wt-dir (expand-file-name ".worktrees" ws-dir)))
              (when (file-directory-p wt-dir)
                (dolist (d (project-workspaces--find-git-dirs wt-dir nil))
                  (record ws-name (substring d (1+ (length wt-dir))) t d))))
            (dolist (d (project-workspaces--find-git-dirs ws-dir t))
              (record ws-name (substring d (length ws-dir)) nil d))))))
    (setq project-workspaces--disambiguation
          (project-workspaces--compute-disambiguation owners))
    (nreverse candidates)))

(defun project-workspaces--disambiguation-table ()
  "Return `project-workspaces--disambiguation', scanning workspaces if needed."
  (project-workspaces--roots)
  (unless project-workspaces--disambiguation
    (project-workspaces--scan))
  project-workspaces--disambiguation)

(defun project-workspaces-format-info (info &optional omit-branch)
  "Format `project-workspaces-info' INFO as a compact label.
Drops workspace and org unless INFO's repo is ambiguous across
`project-workspaces-dirs'.  For worktrees, appends `(or branch worktree)'
unless OMIT-BRANCH is non-nil.  Appends `subdir' when present."
  (let* ((ws (project-workspaces-info-workspace info))
         (org (project-workspaces-info-org info))
         (repo (project-workspaces-info-repo info))
         (wt (project-workspaces-info-worktree info))
         (branch (project-workspaces-info-branch info))
         (subdir (project-workspaces-info-subdir info))
         (level (if ws
                    (gethash repo (project-workspaces--disambiguation-table) 'none)
                  'none))
         (parts (delq nil
                      (list (when (memq level '(workspace both)) ws)
                            (when (memq level '(org both)) org)
                            repo
                            (when (and wt (not omit-branch))
                              (or branch wt))
                            subdir))))
    (mapconcat #'identity parts "/")))

(defun project-workspaces-dir-name (dir &optional omit-branch)
  "Return a compact workspace-aware repo/worktree label for DIR, or nil.
When OMIT-BRANCH is non-nil, omit the worktree branch segment."
  (when-let* ((info (project-workspaces-parse dir)))
    (project-workspaces-format-info info omit-branch)))

(defun project-workspaces-current-name (&optional omit-branch)
  "Return the current buffer's project name, cached per `default-directory'.
When OMIT-BRANCH is non-nil, omit the worktree branch segment for
workspace-managed projects.  Returns nil outside a project, on remote
directories, or before packages activate `project'."
  (when (and (stringp default-directory)
             (not (file-remote-p default-directory)))
    (project-workspaces--roots)
    (let ((cached (gethash default-directory project-workspaces--current-cache)))
      (unless cached
        (when (or (featurep 'project) project-workspaces--ready)
          (setq cached
                (or (when-let* ((proj (ignore-errors
                                        (project-current nil default-directory))))
                      (let* ((root (project-root proj))
                             (name (project-name proj))
                             (info (project-workspaces-parse root)))
                        (if (and info
                                 (equal name (project-workspaces-format-info info)))
                            info
                          name)))
                    'none))
          (puthash default-directory cached project-workspaces--current-cache)))
      (cond
       ((project-workspaces-info-p cached)
        (project-workspaces-format-info cached omit-branch))
       ((stringp cached) cached)
       (t nil)))))

(defun project-workspaces--repo-candidates ()
  "Return (LABEL . DIR) for each worktree and each standalone Git repo."
  (project-workspaces--scan))
(defun project-workspaces--read-repo (&optional prompt)
  "Prompt with PROMPT for a repo or worktree under `project-workspaces-dirs'."
  (let* ((candidates (or (project-workspaces--repo-candidates)
                         (user-error "No worktrees found under `project-workspaces-dirs'")))
         (project-workspaces--last-candidates candidates)
         (choice (completing-read
                  (or prompt "Worktree: ")
                  (lambda (string pred action)
                    (if (eq action 'metadata)
                        '(metadata (category . project-workspaces-repo))
                      (complete-with-action action candidates string pred)))
                  nil t)))
    (if-let* ((dir (alist-get choice candidates nil nil #'equal)))
        (file-name-as-directory (file-truename dir))
      (user-error "No worktree selected"))))

;;;###autoload
(defun project-workspaces-repo (dir)
  "Switch to the project in DIR under `project-workspaces-dirs'."
  (interactive (list (project-workspaces--read-repo)))
  (project-switch-project dir))

;;;###autoload
(defun project-workspaces-repo-magit (dir)
  "Open `magit-status' in DIR, a repo or worktree under `project-workspaces-dirs'."
  (interactive (list (project-workspaces--read-repo "Magit in worktree: ")))
  (magit-status dir))

;;;###autoload
(defun project-workspaces-repo-agent-shell (dir &optional arg)
  "Open an `agent-shell' in DIR under `project-workspaces-dirs'.
With prefix ARG, start a new shell instead of reusing an existing one."
  (interactive (list (project-workspaces--read-repo "Agent shell in worktree: ")
                     current-prefix-arg))
  (let ((default-directory dir))
    (agent-shell arg)))

;;;###autoload
(defun project-workspaces-dispatch ()
  "Open the repo and worktree dispatch transient."
  (interactive)
  (require 'transient)
  (call-interactively #'project-workspaces--dispatch))

(defun project-workspaces--embark-repo-dir (_type target)
  "Transform `project-workspaces-repo' TARGET label into a `file' target."
  (cons 'file
        (if-let* ((dir (or (alist-get target project-workspaces--last-candidates nil nil #'equal)
                           (alist-get target (project-workspaces--repo-candidates) nil nil #'equal))))
            (file-name-as-directory (file-truename dir))
          target)))

(defun project-workspaces--project-name-advice (orig project)
  "Use `project-workspaces-dir-name' unless PROJECT overrides its basename.
Calls ORIG with PROJECT first."
  (let* ((res (funcall orig project))
         (root (project-root project))
         (base (file-name-nondirectory (directory-file-name root))))
    (if (equal res base)
        (or (project-workspaces-dir-name root) res)
      res)))

(defun project-workspaces--track-include-all (orig suggested-filename dirs project &optional include-all)
  "Bind `project-workspaces--include-all' around `project-find-file-in'.
Passes SUGGESTED-FILENAME, DIRS, PROJECT, and INCLUDE-ALL to ORIG."
  (let ((project-workspaces--include-all include-all))
    (funcall orig suggested-filename dirs project include-all)))

(defun project-workspaces--use-fd (orig dir ignores &optional files)
  "Use `fd' instead of `find -L' for local directory listings when available.
Falls back to ORIG with DIR, IGNORES, and FILES on remote directories,
when `fd' is missing, or when `fd' exits non-zero."
  (when (eq project-workspaces--fd-program 'unset)
    (setq project-workspaces--fd-program (executable-find "fd")))
  (if (or (not project-workspaces--fd-program) (file-remote-p dir))
      (funcall orig dir ignores files)
    (let* ((localdir (file-name-as-directory (expand-file-name (file-name-unquote dir))))
           (default-directory localdir)
           (file-re (and files
                         (mapconcat #'wildcard-to-regexp
                                    (if (stringp files) (split-string files) files)
                                    "\\|")))
           (args `("--type" "f" "--hidden" "--color=never" "--print0"
                   ,(if project-workspaces--include-all "--no-ignore" "--no-require-git")
                   ,@(mapcar (lambda (pat)
                               (concat "--exclude="
                                       (if (string-prefix-p "./" pat) (substring pat 1) pat)))
                             ignores)
                   ,@(if (bound-and-true-p project-files-relative-names)
                         '("--strip-cwd-prefix=always")
                       (list "--" "" (directory-file-name localdir)))))
           status res)
      (with-temp-buffer
        (when (zerop (setq status (apply #'call-process project-workspaces--fd-program nil '(t nil) nil args)))
          (let ((pt (point-min)))
            (goto-char pt)
            (while (search-forward "\0" nil t)
              (let ((entry (buffer-substring-no-properties pt (1- (point)))))
                (when (or (not file-re) (string-match-p file-re (file-name-nondirectory entry)))
                  (push entry res)))
              (setq pt (point))))))
      (if (zerop status) (sort res #'string<) (funcall orig dir ignores files)))))

;;;###autoload
(defun project-workspaces-setup ()
  "Wire `project-workspaces' into `project', `transient', and `embark'."
  (if (boundp 'elpaca-after-init-hook)
      (add-hook 'elpaca-after-init-hook (lambda () (setq project-workspaces--ready t)))
    (setq project-workspaces--ready t))
  (with-eval-after-load 'transient
    (transient-define-prefix project-workspaces--dispatch ()
      "Switch to a repository or worktree for files, Magit, or agent-shell."
      [["Repo / Worktree"
        ("w" "Find file" project-workspaces-repo)
        ("v" "Magit status" project-workspaces-repo-magit)
        ("a" "Agent shell" project-workspaces-repo-agent-shell)
        ("r" "Refresh cache" project-workspaces-refresh)]
       ["Current Repo (wt)"
        :if (lambda () (locate-dominating-file default-directory ".git"))
        ("z" "Worktrunk dispatch" worktrunk-dispatch)
        ("s" "Switch worktree (Magit)" worktrunk-switch)
        ("c" "Create worktree (Magit)" worktrunk-switch-create)
        ("t" "Worktree agent shell" worktrunk-agent-shell)
        ("l" "List worktrees" worktrunk-list)]]))
  (with-eval-after-load 'embark
    (setf (alist-get 'project-workspaces-repo embark-transformer-alist)
          #'project-workspaces--embark-repo-dir)
    (keymap-set embark-file-map "v" #'magit-status)
    (keymap-set embark-file-map "a" #'agent-shell)
    (keymap-set embark-file-map "p" #'project-switch-project)
    (dolist (cmd '(magit-status agent-shell))
      (add-to-list 'embark-around-action-hooks (list cmd #'embark--cd))
      (add-to-list 'embark-target-injection-hooks (list cmd #'embark--ignore-target))))
  (with-eval-after-load 'project
    (advice-add 'project-name :around #'project-workspaces--project-name-advice)
    (advice-add 'project-find-file-in :around #'project-workspaces--track-include-all)
    (advice-add 'project--files-in-directory :around #'project-workspaces--use-fd))
  (with-eval-after-load 'vc-hooks
    (advice-add 'vc-refresh-state :after #'project-workspaces--invalidate-current)))

(provide 'project-workspaces)
;;; project-workspaces.el ends here
