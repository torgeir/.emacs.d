;;; git-repos.el --- Status of the git repositories in a directory -*- lexical-binding: t; -*-

;;; Commentary:

;; `git-repos-status' lists the git repositories directly inside a
;; directory, one magit section each, with the branch checked out, the
;; number of staged, unstaged and untracked files, how far ahead and
;; behind its upstream it is, and the commits not pushed yet.
;;
;; `default-directory' follows point to the repository of the line it
;; is on, so commands that work on "the current repository" - magit,
;; `consult-hunks' - work on the one at point.  On a commit line
;; `consult-hunks' browses that commit, as `magit-commit-at-point'
;; finds it there.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'magit-section)

(declare-function magit-status-setup-buffer "ext:magit-status" (&optional directory))
(declare-function magit-show-commit "ext:magit-diff" (rev &optional args files module))

(defgroup git-repos nil
  "Status of the git repositories in a directory."
  :group 'tools)

(defcustom git-repos-max-commits 20
  "The most unpushed commits listed for a repository."
  :type 'integer)

(defvar-local git-repos--parent nil
  "The directory whose repositories the buffer lists.")

;;;; Git

(defun git-repos--git (dir &rest args)
  "Run git with ARGS in DIR, return its output lines, nil on failure."
  (let ((default-directory dir))
    (with-temp-buffer
      (when (zerop (apply #'process-file "git" nil t nil args))
        (split-string (buffer-string) "\n" t)))))

(defun git-repos--repos (parent)
  "Return the git repositories directly inside PARENT, sorted by name."
  (seq-filter (lambda (dir)
                (and (file-directory-p dir)
                     (file-exists-p (expand-file-name ".git" dir))))
              (mapcar #'file-name-as-directory
                      (directory-files parent t "\\`[^.]"))))

(defun git-repos--status (dir)
  "Return a plist of the status of the repository DIR."
  (let ((staged 0) (unstaged 0) (untracked 0)
        branch upstream (ahead 0) (behind 0))
    (dolist (line (git-repos--git dir "status" "--porcelain=v2" "--branch"))
      (cond
       ((string-prefix-p "# branch.head " line)
        (setq branch (substring line 14)))
       ((string-prefix-p "# branch.upstream " line)
        (setq upstream (substring line 18)))
       ((string-match "\\`# branch\\.ab \\+\\([0-9]+\\) -\\([0-9]+\\)" line)
        (setq ahead (string-to-number (match-string 1 line))
              behind (string-to-number (match-string 2 line))))
       ((string-match "\\`[12] \\(.\\)\\(.\\)" line)
        (unless (equal (match-string 1 line) ".") (cl-incf staged))
        (unless (equal (match-string 2 line) ".") (cl-incf unstaged)))
       ((string-prefix-p "u " line) (cl-incf unstaged))
       ((string-prefix-p "? " line) (cl-incf untracked))))
    (list :branch branch :upstream upstream :ahead ahead :behind behind
          :staged staged :unstaged unstaged :untracked untracked
          ;; without an upstream, the commits of HEAD no remote has
          :commits (apply #'git-repos--git dir "log"
                          (format "-n%d" git-repos-max-commits)
                          "--format=%H %s"
                          (if upstream '("@{upstream}..HEAD")
                            '("HEAD" "--not" "--remotes"))))))

;;;; Buffer

(defun git-repos--count (n fmt face)
  "Format N with FMT in FACE, or nil when N is zero."
  (and n (> n 0) (propertize (format fmt n) 'font-lock-face face)))

(defun git-repos--insert-repo (dir s width branch-width)
  "Insert the section of the repository DIR of status S.
Its name is padded to WIDTH, its branch to BRANCH-WIDTH."
  (let* (
         (commits (plist-get s :commits))
         (clean (and (zerop (+ (plist-get s :staged) (plist-get s :unstaged)
                               (plist-get s :untracked) (plist-get s :behind)))
                     (null commits)))
         (name (file-name-nondirectory (directory-file-name dir))))
    (magit-insert-section (git-repos-repo dir clean)
      (magit-insert-heading
        (propertize (string-pad name width) 'font-lock-face
                    (if clean 'shadow 'magit-section-heading))
        " "
        (propertize (string-pad (or (plist-get s :branch) "?") branch-width)
                    'font-lock-face
                    (if clean 'shadow 'magit-branch-local))
        " "
        (string-join
         (delq nil
               (list (git-repos--count (plist-get s :staged) "+%d" 'success)
                     (git-repos--count (plist-get s :unstaged) "\u00b7%d" 'warning)
                     (git-repos--count (plist-get s :untracked) "?%d" 'shadow)
                     (git-repos--count (length commits) "↑%d" 'magit-branch-remote)
                     (git-repos--count (plist-get s :behind) "↓%d" 'error)
                     (and commits (not (plist-get s :upstream))
                          (propertize "no upstream" 'font-lock-face 'shadow))
                     (and clean (propertize "clean" 'font-lock-face 'shadow))))
         " "))
      (dolist (line commits)
        (let ((hash (substring line 0 40)))
          (magit-insert-section (commit hash)
            (insert "  " (propertize (substring hash 0 7) 'font-lock-face 'magit-hash)
                    " " (substring line 41) "\n")))))))

(defun git-repos--repo-at-point ()
  "Return the repository of the section at point, or nil."
  (let ((section (magit-current-section)))
    (while (and section (not (eq (oref section type) 'git-repos-repo)))
      (setq section (oref section parent)))
    (and section (oref section value))))

(defun git-repos--follow-point ()
  "Point `default-directory' at the repository at point."
  (setq default-directory (or (git-repos--repo-at-point) git-repos--parent)))

(defun git-repos-refresh ()
  "List the repositories again, keeping point on the same line."
  (interactive)
  (let ((inhibit-read-only t)
        (line (line-number-at-pos))
        (repos (git-repos--repos git-repos--parent)))
    (erase-buffer)
    (magit-insert-section (git-repos-root)
      (magit-insert-heading
        (propertize (abbreviate-file-name git-repos--parent)
                    'font-lock-face 'magit-section-heading))
      (let* ((statuses (mapcar (lambda (dir) (cons dir (git-repos--status dir))) repos))
             (width (apply #'max 0 (mapcar (lambda (d) (length (file-name-nondirectory
                                                                  (directory-file-name d))))
                                           repos)))
             (branch-width (apply #'max 0 (mapcar (lambda (s) (length (or (plist-get (cdr s) :branch) "?")))
                                                  statuses))))
        (pcase-dolist (`(,dir . ,s) statuses)
          (git-repos--insert-repo dir s width branch-width))))
    (goto-char (point-min))
    (forward-line (1- line))
    (git-repos--follow-point)))

(defun git-repos-visit ()
  "Show the commit at point, or the magit status of the repository at point."
  (interactive)
  (require 'magit)
  (let ((section (magit-current-section)))
    (cond ((eq (oref section type) 'commit)
           (magit-show-commit (oref section value)))
          ((git-repos--repo-at-point)
           (magit-status-setup-buffer (git-repos--repo-at-point))))))

(defvar-keymap git-repos-mode-map
  :parent magit-section-mode-map
  "RET" #'git-repos-visit
  "g" #'git-repos-refresh)

(define-derived-mode git-repos-mode magit-section-mode "Git-Repos"
  "List the status of the git repositories in a directory."
  (add-hook 'post-command-hook #'git-repos--follow-point nil t))

(with-eval-after-load 'evil
  (when (fboundp 'evil-define-key*)
    (evil-define-key* 'normal git-repos-mode-map
                      (kbd "RET") #'git-repos-visit
                      (kbd "<tab>") #'magit-section-toggle
                      "gr" #'git-repos-refresh
                      "q" #'quit-window)))

;;;###autoload
(defun git-repos-status (parent)
  "List the status of the git repositories directly inside PARENT."
  (interactive (list (read-directory-name "Repositories in: ")))
  (let* ((parent (file-name-as-directory (expand-file-name parent)))
         (buffer (get-buffer-create
                  (format "*git-repos: %s*" (abbreviate-file-name parent)))))
    (with-current-buffer buffer
      (git-repos-mode)
      (setq git-repos--parent parent)
      (git-repos-refresh))
    (pop-to-buffer-same-window buffer)))

(provide 'git-repos)

;;; git-repos.el ends here
