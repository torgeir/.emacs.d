;;; init.el --- Init -*- lexical-binding: t; -*-
(require 'cl-lib)

(message "Yo.")

;;; support local only config
(load (expand-file-name "~/.emacs.d/private-init.el") t)

(defvar t-colors '(:hl "#f5b" :done "#445" :head "#5bf"))

;;; fix temp dir missing when nix-shell emacs
(when (or (not (file-exists-p temporary-file-directory))
          (file-remote-p temporary-file-directory))
  (setenv "TMPDIR" "/tmp")
  (setq temporary-file-directory "/tmp/"))

;;; macros
(defmacro comment (&rest _ignore) nil)
(comment (funcall (t/micro-state nil "j" 'previous-line)))

(defmacro cmd! (&rest body)
  "Run body in interactive lambda."
  `(lambda (&rest _args)
     (interactive)
     ,@body))

(defmacro after! (targets &rest body)
  "Wait for target or targets to load before running body."
  (declare (indent 1))
  (let* ((target-list (cond
                       ((and (consp targets) (eq (car targets) 'quote))
                        (cadr targets))
                       ((listp targets) targets)
                       (t (list targets))))
         (form `(progn ,@body)))
    (dolist (target (reverse target-list) form)
      (setq form `(with-eval-after-load ',target ,form)))))

;;; modeline: string segments, reloadable
;; inspect mode-line-format to find extension points
;; add to list prevents multiple occurrences
;; (setq t-modeline-format " ")
;; (setq t-modeline-sexp '(t-modeline-format ("" t-modeline-format)))
;; (setq mode-line-misc-info (remove t-modeline-sexp mode-line-misc-info))
;; (add-to-list 'mode-line-misc-info t-modeline-sexp)

;;; modeline: function segments, reloadable
(defun t/is-propertized? (s) (get-text-property 0 'face s))
(defun t/modeline-segs ()
  (when (fboundp 't/tasks-left)
    (mapcar
     (lambda (s) (if (not (t/is-propertized? s)) (propertize s 'face 'nano-faded) s))
     (list "[" (t/tasks-left) "]"))))
;; (setq t-modeline-eval '(:eval (t/modeline-segs)))
;; (setq mode-line-misc-info (remove t-modeline-eval mode-line-misc-info))
;; (add-to-list 'mode-line-misc-info t-modeline-eval)

;;; system checks
(defconst is-mac (eq system-type 'darwin))
(defconst is-linux (eq system-type 'gnu/linux))
(defconst is-bsd (memq system-type '(darwin gnu/kfreebsd)))
(defconst is-windows (memq system-type '(windows-nt ms-dos cygwin)))

;;; packages-diy
(require 'subr-x)
(require 'cl-lib)

(setq package-user-dir (expand-file-name "elpa" user-emacs-directory))
(defvar t-package-queue nil)
(defvar t-package-order nil)
(defvar t-package-status (make-hash-table :test #'equal))
(defvar t-package-meta (make-hash-table :test #'equal))
(defvar t-package-registry nil)
(defvar t-package-conflicts nil)
(defvar t-package-status-buffer "*t-packages*")
(defvar t-package-log-buffer "*t-packages-log*")
(defvar t-package-in-progress nil)
(defvar t-package-active (make-hash-table :test #'equal))
(defvar t-package-max-parallel 13)
(defvar t-package-complete-announced nil)
(defvar t-package-install-complete-hook nil)
(defvar t--reload-in-progress nil)
(defvar t-package-pending-activation nil)
(defvar t-spinner-frames '("|" "/" "-" "\\"))
(defvar t-spinner-index 0)
(defvar t-spinner-timer nil)
(defvar t-package-latest (make-hash-table :test #'equal))
(defvar t-fetch-queue nil)
(defvar t-fetch-active (make-hash-table :test #'equal))
(defvar t-fetch-in-progress nil)

(defun t--repo-url (host repo)
  (concat (pcase host
            ('gh "https://github.com/")
            ('gl "https://gitlab.com/")
            ('cb "https://codeberg.org/")
            ('sav "https://git.savannah.gnu.org/git/")
            (_ (error (concat "Unknown host, got " host))))
          repo))

(defun t--repo-web-url (host repo)
  (let ((clean-repo (string-remove-suffix ".git" repo)))
    (concat (pcase host
              ('gh "https://github.com/")
              ('gl "https://gitlab.com/")
              ('cb "https://codeberg.org/")
              ('sav "https://git.savannah.gnu.org/git/")
              (_ (error (concat "Unknown host, got " host))))
            clean-repo)))

(defun t--repo-commit-url (host repo rev)
  (let ((clean-repo (string-remove-suffix ".git" repo)))
    (pcase host
      ('gh (format "https://github.com/%s/commit/%s" clean-repo rev))
      ('gl (format "https://gitlab.com/%s/-/commit/%s" clean-repo rev))
      ('cb (format "https://codeberg.org/%s/commit/%s" clean-repo rev))
      ('sav (format "https://git.savannah.gnu.org/cgit/%s/commit/?id=%s" repo rev))
      (_ (error (concat "Unknown host, got " host))))))

(defun t--repo-compare-url (host repo rev-from rev-to)
  (let ((clean-repo (string-remove-suffix ".git" repo)))
    (pcase host
      ('gh (format "https://github.com/%s/compare/%s...%s" clean-repo rev-from rev-to))
      ('gl (format "https://gitlab.com/%s/-/compare/%s...%s" clean-repo rev-from rev-to))
      ('cb (format "https://codeberg.org/%s/compare/%s...%s" clean-repo rev-from rev-to))
      ('sav (format "https://cgit.git.savannah.gnu.org/cgit/%s/commit/?id=%s" repo rev-to))
      (_ (error (concat "Unknown host, got " host))))))

(defun t--package-dir (name)
  (expand-file-name (symbol-name name) package-user-dir))

(defun t--package-head-file (pkg-dir)
  (expand-file-name ".pin-rev" pkg-dir))

(defun t--package-up-to-date-p (pkg-dir rev)
  (let ((head-file (t--package-head-file pkg-dir)))
    (and (file-directory-p pkg-dir)
         (file-exists-p head-file)
         (string= (string-trim (with-temp-buffer
                                 (insert-file-contents head-file)
                                 (buffer-string)))
                  rev))))

(defun t--package-outdated-p (pkg-dir rev)
  (let ((head-file (t--package-head-file pkg-dir)))
    (and (file-directory-p pkg-dir)
         (file-exists-p head-file)
         (not (t--package-up-to-date-p pkg-dir rev)))))

(defun t--package-load-dir (name subdir)
  (let* ((pkg-dir (t--package-dir name))
         (lisp-dir (expand-file-name "lisp" pkg-dir))
         (name-dir (expand-file-name (symbol-name name) pkg-dir)))
    (cond
     (subdir (expand-file-name subdir pkg-dir))
     ((file-directory-p name-dir) name-dir)
     ((file-directory-p lisp-dir) lisp-dir)
     (t pkg-dir))))

(defun t--package-add-load-path (name subdir)
  (let* ((pkg-dir (t--package-dir name))
         (load-dir (t--package-load-dir name subdir))
         (ext-dirs (delq nil
                         (list
                          (let ((dir (expand-file-name "extensions" pkg-dir)))
                            (when (file-directory-p dir) dir))
                          (let ((dir (expand-file-name "extensions" load-dir)))
                            (when (file-directory-p dir) dir))))))
    (add-to-list 'load-path load-dir)
    (dolist (dir ext-dirs)
      (add-to-list 'load-path dir))))

(defun t--log-insert (insert-fn)
  "Append to the log buffer via INSERT-FN, keeping any window (and the buffer)
that was already at end-of-buffer pinned to the new end so it keeps following.
Window-point is checked/updated per window, since a non-selected window keeps
its own point independent of the buffer's point."
  (let ((buf (get-buffer-create t-package-log-buffer)))
    (with-current-buffer buf
      (let* ((windows (get-buffer-window-list buf nil t))
             (follow-buffer (= (point) (point-max)))
             (follow-windows (seq-filter (lambda (w) (= (window-point w) (point-max)))
                                         windows)))
        (save-excursion
          (goto-char (point-max))
          (funcall insert-fn))
        (when follow-buffer (goto-char (point-max)))
        (dolist (w follow-windows)
          (set-window-point w (point-max)))))))

(defun t--log (fmt &rest args)
  (t--log-insert (lambda () (insert (apply #'format fmt args) "\n"))))

(defun t--process-output (name output)
  (let* ((prefix (format "[%s] " name))
         (text (replace-regexp-in-string "\r" "\n" output))
         (lines (split-string text "\n")))
    (t--log-insert
     (lambda ()
       (dolist (line lines)
         (unless (string-empty-p line)
           (insert prefix line "\n")))))))

;; Back-compat for any in-flight processes still using the old filter.
(defun t--process-filter (p output)
  (t--process-output
   (or (and (processp p) (process-get p 't-name)) "git")
   output))

(defun t--collect-rows ()
  "Return an ordered list of row plists for the packages buffer.
Each plist has :name :name-text :host :repo :rev :status :meta."
  (let* ((conflicted (mapcar #'car t-package-conflicts))
         top-level rows)
    (dolist (name t-package-order)
      (let* ((meta (gethash name t-package-meta))
             (dep-of (plist-get meta :dep-of)))
        (unless dep-of
          (push name top-level))))
    (setq top-level (sort (nreverse top-level) (lambda (a b) (string< (symbol-name a) (symbol-name b)))))
    (dolist (name top-level)
      (let* ((status (gethash name t-package-status "unknown"))
             (meta (gethash name t-package-meta))
             (in-progress (member status '("cloning" "checking out")))
             (spin (when in-progress (nth t-spinner-index t-spinner-frames)))
             (label (if spin (format "%s %s" spin status) status))
             (host (let ((h (plist-get meta :host))) (if h (symbol-name h) "")))
             (repo (string-remove-suffix ".git" (or (plist-get meta :repo) "")))
             (rev (or (plist-get meta :rev) ""))
             (name-text (symbol-name name))
             (conflict (memq name conflicted)))
        (push (list :name name :name-text name-text :conflict conflict
                    :host host :repo repo :rev rev :status label :meta meta)
              rows))
      (let* ((parent-meta (gethash name t-package-meta))
             (dep-specs (plist-get parent-meta :dep-specs))
             (deps (sort (copy-sequence (plist-get parent-meta :deps))
                         (lambda (a b) (string< (symbol-name a) (symbol-name b))))))
        (dolist (dep deps)
          (let* ((meta (gethash dep t-package-meta))
                 (dep-spec (seq-find (lambda (s) (eq (car s) dep)) dep-specs))
                 (declared-rev (if dep-spec (nth 3 dep-spec) (plist-get meta :rev)))
                 (pkg-dir (t--package-dir dep))
                 (status (cond
                          ((t--package-up-to-date-p pkg-dir declared-rev) "installed")
                          ((t--package-outdated-p pkg-dir declared-rev) "outdated")
                          (t (gethash dep t-package-status "unknown"))))
                 (in-progress (member status '("cloning" "checking out")))
                 (spin (when in-progress (nth t-spinner-index t-spinner-frames)))
                 (label (if spin (format "%s %s" spin status) status))
                 (host (let ((h (plist-get meta :host))) (if h (symbol-name h) "")))
                 (repo (string-remove-suffix ".git" (or (plist-get meta :repo) "")))
                 (rev (or declared-rev ""))
                 (name-text (format "- %s" dep))
                 (conflict (memq dep conflicted)))
            (push (list :name dep :name-text name-text :conflict conflict
                        :host host :repo repo :rev rev :status label :meta meta)
                  rows)))))
    (nreverse rows)))

(defun t--status-render ()
  (let ((buf (get-buffer-create t-package-status-buffer)))
    (with-current-buffer buf
      (let* ((win (get-buffer-window buf))
             (saved-point (when win (window-point win)))
             (saved-start (when win (window-start win))))
        (erase-buffer)
        (insert "-- t packages --\n\n")
        (insert-text-button
         "install queued"
         'action (lambda (_btn) (t-install-queued-packages t))
         'follow-link t
         'help-echo "Install queued packages")
        (insert " ")
        (insert-text-button
         "rescan"
         'action (lambda (_btn) (t-rescan-packages))
         'follow-link t
         'help-echo "Rescan packages")
        (insert " ")
        (insert-text-button
         "fetch latest"
         'action (lambda (_btn) (t-fetch-latest-package-versions))
         'follow-link t
         'help-echo "Fetch latest upstream SHAs for all packages")
        (insert "\n\n")
        (let* ((rows (t--collect-rows))
               ;; Determine which packages have a pending latest SHA (differs from pinned rev)
               (latest-pending
                (lambda (row)
                  (let* ((name (plist-get row :name))
                         (rev (plist-get row :rev))
                         (latest (gethash name t-package-latest)))
                    (and latest (not (string= latest rev))))))
               (show-latest (seq-some latest-pending rows))
               ;; Column widths from content
               (name-w (apply #'max 4 (mapcar (lambda (r)
                                                (+ (length (plist-get r :name-text))
                                                   (if (plist-get r :conflict) 2 0)))
                                              rows)))
               (prov-w (apply #'max 4 (mapcar (lambda (r) (length (plist-get r :host))) rows)))
               (repo-w (apply #'max 4 (mapcar (lambda (r) (length (plist-get r :repo))) rows)))
               (rev-w (apply #'max 3 (mapcar (lambda (r) (length (plist-get r :rev))) rows)))
               (status-w (apply #'max 6 (mapcar (lambda (r) (length (plist-get r :status))) rows)))
               ;; latest-sha-w: width of the SHA cell alone
               (latest-sha-w (when show-latest
                               (apply #'max 0
                                      (mapcar (lambda (r)
                                                (let* ((name (plist-get r :name))
                                                       (rev (plist-get r :rev))
                                                       (latest (gethash name t-package-latest)))
                                                  (if (and latest (not (string= latest rev)))
                                                      (length latest)
                                                    0)))
                                              rows))))
               ;; latest-col-w: full column width = sha + " copy" + " dismiss" + " bump",
               ;; floored at len("latest") so the header always fits
               (latest-col-w (when show-latest
                               (max (length "latest")
                                    (+ latest-sha-w 1 (length "copy") 1 (length "dismiss") 1 (length "bump")))))
               (sep-w (+ name-w 1 prov-w 1 repo-w 1 rev-w 1 status-w
                         (if show-latest (+ 1 latest-col-w) 0))))
          ;; Header
          (insert (format (format "%%-%ds %%-%ds %%-%ds %%-%ds %%-%ds%%s\n"
                                  name-w prov-w repo-w rev-w status-w)
                          "name" "prov" "repo" "rev" "status"
                          (if show-latest (format (format " %%s") "latest") "")))
          (insert (make-string sep-w ?-) "\n")
          ;; Rows
          (dolist (row rows)
            (let* ((name (plist-get row :name))
                   (name-text (plist-get row :name-text))
                   (conflict (plist-get row :conflict))
                   (host-str (plist-get row :host))
                   (repo (plist-get row :repo))
                   (rev (plist-get row :rev))
                   (label (plist-get row :status))
                   (meta (plist-get row :meta))
                   (latest (gethash name t-package-latest))
                   (latest-differs (and latest (not (string= latest rev))))
                   (padded-name (format (format "%%-%ds" (- name-w (if conflict 2 0))) name-text)))
              (insert
               (propertize
                (if conflict
                    (concat padded-name (propertize " !" 'face '(:foreground "red")))
                  padded-name)
                'mouse-face 'highlight
                'help-echo (format "Jump to t-package %s in init.el" name)
                'keymap (let ((map (make-sparse-keymap))
                              (query (format "%s %s \"%s\" \"%s\""
                                             name
                                             (plist-get meta :host)
                                             (plist-get meta :repo)
                                             rev)))
                          (define-key map [mouse-1]
                                      (lambda ()
                                        (interactive)
                                        ;; Open init.el in another window so the
                                        ;; *t-packages* buffer keeps its own window.
                                        (find-file-other-window
                                         (expand-file-name "init.el" user-emacs-directory))
                                        (goto-char (point-min))
                                        (search-forward query nil t)))
                          map)))
              (insert (format (format " %%-%ds %%-%ds" prov-w repo-w) host-str repo))
              ;; Rev: always links to its own commit page
              (if meta
                  (let ((url (t--repo-commit-url (plist-get meta :host)
                                                 (plist-get meta :repo)
                                                 (plist-get meta :rev))))
                    (insert
                     (propertize
                      (format (format " %%-%ds" rev-w) rev)
                      'mouse-face 'highlight
                      'help-echo "Open commit"
                      'keymap (let ((map (make-sparse-keymap)))
                                (define-key map [mouse-1]
                                            (lambda () (interactive) (browse-url url)))
                                map))))
                (insert (format (format " %%-%ds" rev-w) rev)))
              ;; Status column (before latest)
              (insert (format (format " %%-%ds" status-w) label))
              ;; Latest SHA column — every row occupies exactly latest-col-w chars
              (when show-latest
                (insert " ")
                (cond
                 ((not latest-differs)
                  (insert (make-string latest-col-w ? )))
                 ((member latest '("fetching" "error"))
                  (insert (format (format "%%-%ds" latest-col-w) latest)))
                 (t
                  (let* ((host-sym (plist-get meta :host))
                         (supports-compare (memq host-sym '(gh gl cb)))
                         (latest-url (if supports-compare
                                         (t--repo-compare-url host-sym (plist-get meta :repo) rev latest)
                                       (t--repo-commit-url host-sym (plist-get meta :repo) latest))))
                    (insert
                     (propertize
                      (format (format "%%-%ds" latest-sha-w) latest)
                      'mouse-face 'highlight
                      'help-echo (if supports-compare "Compare with installed rev" "Open latest commit")
                      'keymap (let ((map (make-sparse-keymap)))
                                (define-key map [mouse-1]
                                            (lambda () (interactive) (browse-url latest-url)))
                                map))))
                  (insert " ")
                  (insert-text-button
                   "copy"
                   'action (let ((sha latest)) (lambda (_btn) (kill-new sha) (message "Copied %s" sha)))
                   'follow-link t
                   'help-echo (format "Copy %s to clipboard" latest))
                  (insert " ")
                  (insert-text-button
                   "dismiss"
                   'action (let ((pkg name)) (lambda (_btn) (remhash pkg t-package-latest) (t--status-render)))
                   'follow-link t
                   'help-echo "Dismiss this update")
                  (insert " ")
                  (insert-text-button
                   "bump"
                   'action (let ((pkg name) (sha latest))
                             (lambda (_btn)
                               ;; Move to the start of this row first so the
                               ;; cursor position remembered across the rescan
                               ;; redraw is the line start, not the bump button.
                               (forward-line 0)
                               (when (get-buffer-window (current-buffer))
                                 (set-window-point
                                  (get-buffer-window (current-buffer)) (point)))
                               (t-bump-package pkg sha)))
                   'follow-link t
                   'help-echo (format "Update init.el references to %s and rescan" latest)))))
              (insert "\n"))))
        (setq buffer-read-only nil)
        (when (and win saved-point saved-start)
          (set-window-point win saved-point)
          (set-window-start win saved-start t))))
    buf))

(defun t--display-status-buffer ()
  (let ((buf (t--status-render)))
    (unless (get-buffer-window buf t)
      (let ((win (display-buffer
                  buf
                  '((display-buffer-reuse-window display-buffer-pop-up-window)
                    (inhibit-same-window . t)))))
        (when (window-live-p win)
          (with-selected-window win
            (goto-char (point-min))
            (deactivate-mark)))))))

(defun t--display-status-and-log-buffers ()
  (let* ((status-buffer (t--status-render))
         (log-buffer (get-buffer-create t-package-log-buffer)))
    (display-buffer
     status-buffer
     '((display-buffer-reuse-window display-buffer-pop-up-window)
       (inhibit-same-window . t)))
    (display-buffer
     log-buffer
     '((display-buffer-reuse-window display-buffer-pop-up-window)
       (inhibit-same-window . t)))))

(defun t--display-status-and-log-buffers-exclusive ()
  ;; Show the status buffer (reusing its window if already visible) and the
  ;; log in a dedicated bottom side window, without destroying the currently
  ;; active window layout.
  (let ((status-buffer (t--status-render))
        (log-buffer (get-buffer-create t-package-log-buffer)))
    ;; Only surface the status buffer if it isn't already on screen — the user
    ;; is usually already in it (clicked "install queued" there); re-rendering
    ;; above is enough, and displaying it would pop a redundant second window.
    (unless (get-buffer-window status-buffer t)
      (display-buffer
       status-buffer
       '((display-buffer-reuse-window display-buffer-pop-up-window))))
    (display-buffer
     log-buffer
     '((display-buffer-reuse-window display-buffer-in-side-window)
       (side . bottom)
       (slot . 0)
       (window-height . 0.3)))
    (when-let ((win (get-buffer-window log-buffer t)))
      (with-current-buffer log-buffer
        (goto-char (point-max))
        (set-window-point win (point-max))))))

(defun t--spinner-tick ()
  (setq t-spinner-index
        (mod (1+ t-spinner-index) (length t-spinner-frames)))
  (when t-package-in-progress
    (t--status-render)))

(defun t--spinner-start ()
  (unless t-spinner-timer
    (setq t-spinner-index 0)
    (setq t-spinner-timer
          (run-with-timer 0 0.2 #'t--spinner-tick))))

(defun t--spinner-stop ()
  (when t-spinner-timer
    (cancel-timer t-spinner-timer)
    (setq t-spinner-timer nil)))

(defun t--active-add (name)
  (puthash name t t-package-active))

(defun t--active-remove (name)
  (remhash name t-package-active))

(defun t--active-count ()
  (hash-table-count t-package-active))

(defun t--any-processes-running ()
  (seq-some (lambda (p)
              (let ((name (process-name p)))
                (or (string-prefix-p "t-clone-" name)
                    (string-prefix-p "t-checkout-" name))))
            (process-list)))

(defun t--status-set (name status)
  (puthash name status t-package-status)
  (t--status-render))

(defun t--reset-queued-statuses ()
  (dolist (spec t-package-queue)
    (puthash (plist-get spec :name) "queued" t-package-status)))

(defun t--status-register (name)
  (unless (member name t-package-order)
    (setq t-package-order
          (append t-package-order (list name)))))

(defun t--queue-package (spec)
  (let ((name (plist-get spec :name)))
    (unless (gethash name t-package-active)
      (setq t-package-queue
            (append (seq-remove (lambda (item)
                                  (eq (plist-get item :name) name))
                                t-package-queue)
                    (list spec))))))

(defun t--registry-add (spec)
  (let ((name (plist-get spec :name)))
    (setq t-package-registry
          (cons spec
                (seq-remove (lambda (item)
                              (eq (plist-get item :name) name))
                            t-package-registry)))))

(defun t--registry-find (name)
  (seq-find (lambda (item)
              (eq (plist-get item :name) name))
            t-package-registry))

(defun t--activate-package (spec)
  (let* ((name (plist-get spec :name))
         (deps (plist-get spec :deps)))
    (if (t--deps-installed-p deps)
        (progn
          (t--package-add-load-path name (plist-get spec :subdir))
          (when-let ((form (plist-get spec :use-package-form)))
            (eval (copy-tree form))))
      (setq t-package-pending-activation
            (append
             (seq-remove (lambda (item)
                           (eq (plist-get item :name) name))
                         t-package-pending-activation)
             (list spec)))
      (t--status-set name "waiting")
      (t--log "Waiting on deps for %s: %s"
              name (mapconcat #'symbol-name deps ", ")))))

(defun t--deps-installed-p (deps)
  (cl-every (lambda (dep)
              (let* ((meta (gethash dep t-package-meta))
                     (rev (plist-get meta :rev))
                     (pkg-dir (t--package-dir dep)))
                (and meta rev (t--package-up-to-date-p pkg-dir rev))))
            deps))

(defun t--activate-pending-packages ()
  (let ((pending t-package-pending-activation))
    (setq t-package-pending-activation nil)
    (dolist (spec pending)
      (let ((deps (plist-get spec :deps)))
        (if (t--deps-installed-p deps)
            (t--activate-package spec)
          (push spec t-package-pending-activation))))))

(defun t--install-finished (name)
  (t--active-remove name)
  (t--activate-pending-packages)
  (t--install-next-available)
  (when (and (= (t--active-count) 0)
             (null t-package-queue)
             (not (t--any-processes-running)))
    (setq t-package-in-progress nil)
    (t--spinner-stop)
    (unless t-package-complete-announced
      (setq t-package-complete-announced t)
      (message "t: package installs complete.")
      (run-hooks 't-package-install-complete-hook))))

(defun t--install-next-available ()
  (while (and t-package-queue
              (< (t--active-count) t-package-max-parallel))
    (t--install-package (pop t-package-queue))))

(defun t--clone-sentinel (p _event)
  (when (eq (process-status p) 'exit)
    (let* ((name (process-get p 't-name))
           (spec (process-get p 't-spec))
           (rev (process-get p 't-rev))
           (pkg-dir (process-get p 't-pkg-dir))
           (head-file (process-get p 't-head-file)))
      (if (= 0 (process-exit-status p))
          (progn
            (t--status-set name "checking out")
            (let ((checkout-proc
                   (make-process
                    :name (format "t-checkout-%s" name)
                    :filter #'t--process-filter
                    :noquery t
                    :command (list "git" "-C" pkg-dir "checkout" rev)
                    :sentinel #'t--checkout-sentinel)))
              (process-put checkout-proc 't-name name)
              (process-put checkout-proc 't-spec spec)
              (process-put checkout-proc 't-rev rev)
              (process-put checkout-proc 't-head-file head-file)))
        (t--log "Clone failed for %s" name)
        (t--status-set name "failed (clone)")
        (t--install-finished name)))))

(defun t--checkout-sentinel (p _event)
  (when (eq (process-status p) 'exit)
    (let* ((name (process-get p 't-name))
           (spec (process-get p 't-spec))
           (rev (process-get p 't-rev))
           (head-file (process-get p 't-head-file)))
      (if (= 0 (process-exit-status p))
          (progn
            (write-region rev nil head-file)
            (t--log "Installed %s at %s" name rev)
            (t--status-set name "installed")
            (t--activate-package spec))
        (t--log "Checkout failed for %s" name)
        (t--status-set name "failed (checkout)"))
      (t--install-finished name))))

(defun t--ensure-clean-dir (name pkg-dir)
  (when (file-directory-p pkg-dir)
    (condition-case err
        (delete-directory pkg-dir t)
      (error
       (t--log "Failed to remove %s: %s"
               pkg-dir (error-message-string err))
       (t--status-set name "failed (cleanup)")
       (t--install-finished name)
       t))))

(defun t--install-package (spec)
  (let* ((name (plist-get spec :name))
         (host (plist-get spec :host))
         (repo (plist-get spec :repo))
         (rev (plist-get spec :rev))
         (pkg-dir (t--package-dir name))
         (head-file (t--package-head-file pkg-dir))
         (url (t--repo-url host repo)))
    (t--active-add name)
    (t--status-set name "cloning")
    (unless (t--ensure-clean-dir name pkg-dir)
      (t--log "Installing %s from %s..." name url)
      (let ((clone-process
             (make-process
              :name (format "t-clone-%s" name)
              :filter #'t--process-filter
              :noquery t
              :command (list "git" "clone" url pkg-dir)
              :sentinel #'t--clone-sentinel)))
        (process-put clone-process 't-name name)
        (process-put clone-process 't-spec spec)
        (process-put clone-process 't-rev rev)
        (process-put clone-process 't-pkg-dir pkg-dir)
        (process-put clone-process 't-head-file head-file)))))

(defun t--fetch-output-filter (p output)
  (let ((prev (or (process-get p 't-output) "")))
    (process-put p 't-output (concat prev output))))

(defun t--fetch-sentinel (p _event)
  (when (eq (process-status p) 'exit)
    (let* ((name (process-get p 't-name))
           (raw (or (process-get p 't-output) ""))
           ;; `git ls-remote' prints "<40-hex-sha>\tHEAD", but stderr (e.g.
           ;; savannah/gitlab "warning: redirecting to ..." lines) is mixed
           ;; into the output. Match the hex sha explicitly instead of taking
           ;; the first whitespace token, which could be "warning".
           (sha (when (string-match "\\b[0-9a-f]\\{40\\}\\b" raw)
                  (match-string 0 raw))))
      (if (and (= 0 (process-exit-status p)) sha)
          (puthash name (substring sha 0 7) t-package-latest)
        (puthash name "error" t-package-latest))
      (remhash name t-fetch-active)
      (t--status-render)
      (t--fetch-next-available)
      (when (and (= 0 (hash-table-count t-fetch-active))
                 (null t-fetch-queue))
        (setq t-fetch-in-progress nil)
        (message "t: latest SHAs fetched.")))))

(defun t--fetch-one-package (spec)
  (let* ((name (plist-get spec :name))
         (host (plist-get spec :host))
         (repo (plist-get spec :repo))
         (url (t--repo-url host repo)))
    (puthash name "fetching" t-package-latest)
    (puthash name t t-fetch-active)
    (let ((proc (make-process
                 :name (format "t-fetch-%s" name)
                 :filter #'t--fetch-output-filter
                 :noquery t
                 :command (list "git" "ls-remote" url "HEAD")
                 :sentinel #'t--fetch-sentinel)))
      (process-put proc 't-name name))))

(defun t--fetch-next-available ()
  (while (and t-fetch-queue
              (< (hash-table-count t-fetch-active) t-package-max-parallel))
    (t--fetch-one-package (pop t-fetch-queue))))

(defun t-fetch-latest-package-versions ()
  "Fetch the latest HEAD SHA for all registered packages and display in the packages buffer."
  (interactive)
  (clrhash t-package-latest)
  (clrhash t-fetch-active)
  (setq t-fetch-queue (copy-sequence t-package-registry))
  (setq t-fetch-in-progress t)
  (t--status-render)
  (t--fetch-next-available))

(defun t--bump-rev-in-file (repo latest)
  "Replace every rev string following \"REPO\" in init.el with LATEST.
Matches both top-level `t-package' declarations and `:deps' entries,
since both use the form `host \"repo\" \"rev\"'. Returns the number of
references updated."
  (let ((init-file (expand-file-name "init.el" user-emacs-directory))
        (count 0))
    (with-current-buffer (find-file-noselect init-file)
      (save-excursion
        (goto-char (point-min))
        (let ((regex (concat "\"" (regexp-quote repo) "\"[ \t\n]+\"\\([^\"]*\\)\"")))
          (while (re-search-forward regex nil t)
            (unless (string= (match-string 1) latest)
              (replace-match latest t t nil 1))
            (setq count (1+ count)))))
      (save-buffer))
    count))

(defun t--bump-update-memory (name latest)
  "Update the in-memory rev for NAME (and any `:dep-specs' referencing it)
to LATEST so a following rescan reflects the new pinned rev."
  (let ((spec (t--registry-find name)))
    (when spec (plist-put spec :rev latest)))
  (let ((meta (gethash name t-package-meta)))
    (when meta
      (plist-put meta :rev latest)
      (puthash name meta t-package-meta)))
  (maphash
   (lambda (_pkg meta)
     (dolist (dep-spec (plist-get meta :dep-specs))
       (when (and (eq (car dep-spec) name)
                  (nthcdr 3 dep-spec))
         (setcar (nthcdr 3 dep-spec) latest))))
   t-package-meta))

(defun t--emacs-repo-clean-p ()
  "Return non-nil when the `user-emacs-directory' git work tree is clean."
  (let ((default-directory (expand-file-name user-emacs-directory)))
    (with-temp-buffer
      (and (= 0 (process-file "git" nil t nil "status" "--porcelain"))
           (= 0 (buffer-size))))))

(defun t--emacs-repo-commit (message file)
  "Stage FILE and commit it in `user-emacs-directory' with MESSAGE.
Return non-nil on success."
  (let ((default-directory (expand-file-name user-emacs-directory)))
    (and (= 0 (process-file "git" nil nil nil "add" "--" file))
         (= 0 (process-file "git" nil nil nil "commit" "-m" message "--" file)))))

(defun t--refresh-magit-status-buffers ()
  "Refresh all live `magit-status-mode' buffers so a new commit shows up."
  (when (fboundp 'magit-refresh)
    (dolist (buf (buffer-list))
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (when (derived-mode-p 'magit-status-mode)
            (magit-refresh)))))))

(defun t-bump-package (name latest)
  "Bump NAME to the LATEST sha: rewrite every reference to its repo in
init.el (top-level declaration and `:deps' entries alike), save the
buffer, update in-memory state, commit the change, and rescan.
Refuses to run unless the `user-emacs-directory' git work tree is clean."
  (let* ((meta (gethash name t-package-meta))
         (repo (plist-get meta :repo)))
    (cond
     ((not repo)
      (message "t: no repo known for %s, cannot bump." name))
     ((not (t--emacs-repo-clean-p))
      (message "t: %s has uncommitted changes; commit or stash before bumping."
               (abbreviate-file-name (expand-file-name user-emacs-directory))))
     (t
      (let ((n (t--bump-rev-in-file repo latest)))
        (t--bump-update-memory name latest)
        (remhash name t-package-latest)
        (if (t--emacs-repo-commit (format "bump %s to %s" name latest) "init.el")
            (progn
              (t--refresh-magit-status-buffers)
              (message "t: bumped %s to %s (%d reference%s updated) and committed."
                       name latest n (if (= n 1) "" "s")))
          (message "t: bumped %s to %s (%d reference%s updated); commit failed."
                   name latest n (if (= n 1) "" "s")))
        (t-rescan-packages))))))

(defun t-install-queued-packages (&optional force-show)
  "Install queued packages.
When FORCE-SHOW is non-nil (user-initiated via the button or `M-x'),
always (re)surface the status + log windows even if nothing is queued.
On the silent startup-hook path (FORCE-SHOW nil) the windows only appear
when there is actually something to install."
  (interactive (list t))
  (when (and t-package-in-progress
             (= (t--active-count) 0)
             (not (t--any-processes-running)))
    (setq t-package-in-progress nil)
    (t--spinner-stop))
  (unless t-package-in-progress
    (when (and (null t-package-queue)
               t-package-registry)
      (t-rescan-packages t))
    (when (or force-show t-package-queue)
      (t--display-status-and-log-buffers-exclusive))
    (if t-package-queue
        (let* ((names (mapcar (lambda (spec) (plist-get spec :name))
                              t-package-queue))
               (unique (delete-dups (copy-sequence names)))
               (count (length unique))
               (prompt (format "Install %d missing package(s): %s? "
                               count (mapconcat #'symbol-name unique ", "))))
          (when (or noninteractive
                    (yes-or-no-p prompt))
            (setq t-package-in-progress t)
            (setq t-package-complete-announced nil)
            (t--reset-queued-statuses)
            (t--spinner-start)
            (t--install-next-available)))
      (message "t: packages already installed."))))

(defun t-packages-buffer ()
  (interactive)
  (t--display-status-buffer))

(defun t-packages-log ()
  (interactive)
  ;; Show in a dedicated bottom side window so it doesn't restructure the
  ;; currently active window layout (side windows live outside the main
  ;; window tree and restore cleanly when closed).
  (let* ((buf (get-buffer-create t-package-log-buffer))
         (win (display-buffer
               buf
               '((display-buffer-reuse-window display-buffer-in-side-window)
                 (side . bottom)
                 (slot . 0)
                 (window-height . 0.3)))))
    ;; Select the log window and run `end-of-buffer' interactively in it (same
    ;; as pressing M-> there) so the window stays pinned to the bottom and keeps
    ;; following process output redirected there.
    (when (window-live-p win)
      (with-selected-window win
        (call-interactively #'end-of-buffer)))))

(defun t-uninstall-package (name)
  (interactive
   (list
    (intern
     (completing-read
      "Uninstall package: "
      (mapcar (lambda (spec)
                (symbol-name (plist-get spec :name)))
              t-package-registry)
      nil t))))
  (let ((pkg-dir (t--package-dir name)))
    (if (not (file-directory-p pkg-dir))
        (message "t: %s is not installed." name)
      (when (yes-or-no-p (format "Delete %s? " pkg-dir))
        (condition-case err
            (progn
              (delete-directory pkg-dir t)
              (t--status-set name "removed")
              (message "t: removed %s." name))
          (error
           (message "t: failed to remove %s (%s)."
                    name (error-message-string err))))))))

(defun t--check-conflicts ()
  (dolist (conflict t-package-conflicts)
    (user-error "t: package %s declared with different revs: %s vs %s"
                (nth 0 conflict) (nth 1 conflict) (nth 2 conflict))))

(defun t-rescan-packages (&optional no-show)
  (interactive)
  ;; Remember the cursor's line before the redraw and restore it afterwards,
  ;; so rescan (and bump, which calls rescan) doesn't jump the cursor to the
  ;; top. Line-based since the buffer is erased and rebuilt with the same rows.
  (let* ((buf (get-buffer t-package-status-buffer))
         (win (and buf (get-buffer-window buf)))
         (saved-line (and win (with-current-buffer buf
                                (line-number-at-pos (window-point win))))))
    (setq t-package-queue nil)
    (setq t-package-order nil)
    (setq t-package-pending-activation nil)
    (clrhash t-package-status)
    (dolist (spec t-package-registry)
      (let* ((name (plist-get spec :name))
             (pkg-dir (t--package-dir name))
             (rev (plist-get spec :rev)))
        (t--status-register name)
        (cond
         ((t--package-up-to-date-p pkg-dir rev)
          (t--status-set name "installed")
          (t--package-add-load-path name (plist-get spec :subdir)))
         ((t--package-outdated-p pkg-dir rev)
          (t--status-set name "outdated")
          (t--queue-package spec))
         (t
          (t--status-set name "queued")
          (t--queue-package spec)))))
    (unless no-show
      (t--display-status-buffer))
    (t--check-conflicts)
    (when (and win saved-line (window-live-p win) (buffer-live-p buf))
      (with-current-buffer buf
        (goto-char (point-min))
        (forward-line (1- saved-line))
        (set-window-point win (point))))
    (unless no-show
      (message "t: rescan complete."))))

(defun t--register-package (name host repo rev subdir use-package-form &optional deps dep-of dep-specs)
  (let* ((existing (t--registry-find name))
         (existing-rev (and existing (plist-get existing :rev)))
         (existing-dep-of (and existing (plist-get existing :dep-of)))
         (rev-changed (and existing (not (string= existing-rev rev)))))
    (if (and rev-changed (or existing-dep-of dep-of))
        (progn
          (t--log "Duplicate package %s with mismatched revs: %s vs %s"
                  name existing-rev rev)
          (push (list name existing-rev rev) t-package-conflicts))
      (let* ((pkg-dir (t--package-dir name))
             (spec (list :name name
                         :host host
                         :repo repo
                         :rev rev
                         :subdir subdir
                         :deps deps
                         :dep-of dep-of
                         :use-package-form use-package-form)))
        (t--registry-add spec)
        (t--status-register name)
        (puthash name (list :host host :repo repo :rev rev :deps deps :dep-of dep-of :dep-specs dep-specs)
                 t-package-meta)
        (cond
         ((t--package-up-to-date-p pkg-dir rev)
          (t--status-set name "installed")
          (t--package-add-load-path name subdir)
          (when use-package-form
            (eval (copy-tree use-package-form))))
         ((t--package-outdated-p pkg-dir rev)
          (t--status-set name "outdated")
          (t--queue-package spec))
         (t
          (t--status-set name "queued")
          (t--queue-package spec)))))))

(defmacro t-package (name host repo rev &optional subdir &rest use-package-args)
  (declare (indent defun))
  (let (deps filtered)
    (while use-package-args
      (let ((arg (pop use-package-args)))
        (if (eq arg :deps)
            (setq deps (pop use-package-args))
          (push arg filtered))))
    (setq filtered (nreverse filtered))
    (let* ((form (cons 'use-package (cons name filtered)))
           (dep-names (mapcar (lambda (dep) (car dep)) deps))
           (dep-forms
            (mapcar (lambda (dep)
                      (pcase dep
                        (`(,dname ,dhost ,drepo ,drev)
                         `(t--register-package ',dname ',dhost ,drepo ,drev nil nil nil ',name))
                        (`(,dname ,dhost ,drepo ,drev ,dsubdir)
                         `(t--register-package ',dname ',dhost ,drepo ,drev ,dsubdir nil nil ',name))
                        (_ (error "Invalid :deps entry: %S" dep))))
                    deps)))
      `(progn
         ,@dep-forms
         (t--register-package
          ',name ',host ,repo ,rev ,subdir ',form ',dep-names nil ',deps)))))

(add-hook 'emacs-startup-hook #'t-install-queued-packages)
;; / packages-diy

;;; frame title
(setq frame-title-format
      '(:eval
        (let ((project (project-current)))
          (concat "Emacs - "
                  (if project
                      (concat "[p] " (project-name project))
                    (buffer-name))))))

;;; after install pkgs
(add-hook 't-package-install-complete-hook
	        (lambda ()
	          (unless t--reload-in-progress
	            (let ((t--reload-in-progress t))
                (t-rescan-packages t)
		            (load-file user-init-file)
		            (when (and (fboundp 'evil-mode) (not evil-mode))
                  (evil-mode 1))
		            (message "Ready, go.")))))

;;; state dir
(defvar t-state-dir (expand-file-name "state" user-emacs-directory))
(make-directory t-state-dir t)

;;; custom
(setq custom-file (expand-file-name "custom.el" t-state-dir))
(load custom-file)

(setq tramp-persistency-file-name (expand-file-name "tramp" t-state-dir)
      recentf-save-file (expand-file-name "recentf" t-state-dir)
      project-list-file (expand-file-name "projects" t-state-dir)
      ielm-history-file-name (expand-file-name "ielm-history.eld" t-state-dir)
      bookmark-default-file (expand-file-name "bookmarks" t-state-dir)
      abbrev-file-name (expand-file-name "abbrev_defs" t-state-dir))

;;; server
(require 'server)
;; make server dir the same if emacs or open -a Emacs is run
;; emacsclient --socket-name $HOME/.emacs.d/server/server
(let ((dir (expand-file-name "server" user-emacs-directory)))
  (unless (file-directory-p dir)
    (make-directory dir t)
    (set-file-modes dir #o700))
  (setq server-socket-dir dir))
(let ((server-file (expand-file-name server-name server-socket-dir)))
  (unless (server-running-p server-name)
    (when (file-exists-p server-file) (ignore-errors (delete-file server-file)))
    (server-start)))

;;; y/n
(setopt use-short-answers t)

;;; micro state
(defun t/micro-state (quit key fn &rest bindings)
  "Micro state that temporarily overlays a new key map, kinda like hydra.
When 'quit' is set, quits window when any other key is pressed."
  (let ((keymap (make-sparse-keymap)))
    (while key
      (keymap-set keymap key fn)
      (setq key (pop bindings)
            fn (pop bindings)))
    (lambda ()
      (interactive)
      (letrec ((end-in-minibuffer (lambda () (funcall exit)))
               (exit (set-temporary-overlay-map
		                  keymap t
                      (lambda ()
                        (remove-hook 'minibuffer-setup-hook end-in-minibuffer)
                        (when quit (quit-window))))))
        ;; a command of the map that opens a minibuffer, like
        ;; consult-hunks, ends it - its keys would shadow the minibuffer's
        (add-hook 'minibuffer-setup-hook end-in-minibuffer)
        (when quit
          (keymap-set keymap "q" (cmd! (funcall exit))))))))

;;; micro state: read
(defun t/read ()
  (interactive)
  (funcall
   (t/micro-state
    nil
    "p" (cmd!
         (condition-case nil
             (call-interactively 'evil-scroll-up)
           (error
            (when (derived-mode-p 'notmuch-show-mode)
              (notmuch-show-previous-thread-show)))))
    "n" (cmd!
         (condition-case nil
             (call-interactively 'evil-scroll-down)
           (error
            (when (derived-mode-p 'notmuch-show-mode)
              (notmuch-show-next-thread-show))))))))

;;; secrets: refresh cache
(defun t/read-first-secret (&rest args)
  (let ((secret (apply 'auth-source-pick-first-password args)))
    (when (not secret)
      (epa-file-enable)
      (auth-source-forget-all-cached))
    (apply 'auth-source-pick-first-password args)))

;;; kill ring
;; save external clipboard content into the kill ring before overwriting it.
(setq save-interprogram-paste-before-kill t)
;; don't clutter the kill ring with identical entries from repeated kills.
(setq kill-do-not-save-duplicates t)

;;; default binds
(keymap-set global-map "s-a" #'mark-whole-buffer)
(keymap-set global-map "s-c" #'kill-ring-save)
(keymap-set global-map "s-j" #'next-buffer)
(keymap-set global-map "s-k" #'previous-buffer)
(keymap-set global-map "s-n" 'make-frame)
(keymap-set global-map "s-s" #'save-buffer)
(keymap-set global-map "s-v" #'evil-paste-after)
(keymap-set global-map "s-d" (cmd! (split-window-horizontally) (evil-window-right 1)))
(keymap-set global-map "s-D" (cmd! (split-window-vertically) (evil-window-down 1)))
(keymap-set global-map "s-q" #'evil-save-and-quit)

;; Reset package declaration state on each eval so only packages declared
;; below are tracked. This ensures branch switches are handled correctly:
;; evaluating a branch that lacks a package removes it from the registry
;; rather than leaving a stale entry that would show as outdated.
(setq t-package-registry nil
      t-package-order nil
      t-package-queue nil
      t-package-pending-activation nil
      t-package-conflicts nil)
(clrhash t-package-meta)
(clrhash t-package-status)

;;; modeline: sleek
;;(t-package sleek-modeline gh "abidanBrito/sleek-modeline" "e3e2e4a" nil :hook after-init-hook)

;;; s.el
(t-package s gh "magnars/s.el" "d7c04b8" nil)

;;; git project root
(defun t/project-root ()
  "Return git worktree root, even when called from inside .git/."
  (interactive)
  (let* ((dir  (file-name-as-directory (expand-file-name default-directory)))
         (base (if (string-match "/\\.git/" dir)
                   (substring dir 0 (match-beginning 0))
                 dir)))
    (or (with-temp-buffer
          (when (zerop (process-file "git" nil t nil "-C" base "rev-parse" "--show-toplevel"))
            (string-trim-right (buffer-string) "\n")))
        (directory-file-name base))))

;;; dired defuns
(defun t/prefix-arg-universal? ()
  "Check if the function was called with the c-u universal prefix."
  (equal '(4) current-prefix-arg))

(defun t/dired-subtree-tab ()
  (interactive)
  (unless (featurep 'dired-subtree)
    (require 'dired-subtree))
  (cond
   ((and (t/prefix-arg-universal?)
         (dired-subtree--is-expanded-p)) (t/dired-close-recursively))
   ((numberp current-prefix-arg) (t/dired-open-recursively current-prefix-arg))
   ((t/prefix-arg-universal?) (t/dired-open-recursively))
   (t (t/dired-subtree-toggle))))

(defun t/dired-subtree-toggle ()
  (if (eq major-mode 'dired-sidebar-mode)
      (dired-sidebar-subtree-toggle)
    (dired-subtree-toggle)))

(defun t/dired-close-recursively ()
  "Close all directories starting with this directory's path."
  (interactive)
  (let ((path (dired-get-filename)))
    (save-excursion
      (while
          (and
           (not (eq (point) (save-excursion (end-of-buffer) (point))))
           (s-starts-with? path (dired-get-filename)))
        (when (dired-subtree--is-expanded-p)
          (t/dired-subtree-toggle))
        (forward-line)))))

(defun t/dired-open-recursively (&optional depth)
  "Open all directories starting with this directory's path, up to DEPTH levels."
  (interactive)
  (let ((path (dired-get-filename)))
    (save-excursion
      (when (dired-subtree--is-expanded-p) (t/dired-subtree-toggle))
      (t/dired-subtree-toggle)
      (forward-line)
      (t/dired-show-recursively-0 path depth))))

(defvar t-dired-recursive-ignored-directories
  '("node_modules" "target" "build" "dist" "out" ".gradle" ".idea")
  "Directory names `t/dired-open-recursively' does not expand.")

(defun t/dired-ignored? ()
  "Directory under cursor should not be expanded recursively."
  (let ((name (file-name-nondirectory (directory-file-name (dired-get-filename nil t)))))
    (or (member name t-dired-recursive-ignored-directories)
        (member name vc-directory-exclusion-list)
        (and (featurep 'projectile)
             (member name projectile-globally-ignored-directories)))))

(defun t/dired-show-recursively-0 (path &optional max-depth)
  "Open all directories below PATH, up to MAX-DEPTH levels.
Walks the lines after point; inserted subtrees are visited as the walk reaches them."
  (let ((prefix (file-name-as-directory path))
        (done nil))
    (while (not (or done (eobp)))
      (let ((current (dired-get-filename nil t)))
        (when (and current (not (string-prefix-p prefix current)))
          (setq done t))
        (when (and
               (not done)
               current
               (file-directory-p current)
               (not (string-prefix-p "." (file-name-nondirectory current)))
               (not (t/dired-ignored?))
               (or (null max-depth)
                   (< (length (split-string (substring current (length prefix)) "/" t))
                      max-depth)))
          (unless (dired-subtree--is-expanded-p)
            (t/dired-subtree-toggle))))
      (forward-line))))

(defun t/dired-locate-path (path)
  "Locate PATH in a dired listing."
  (unless (featurep 'dired-subtree)
    (require 'dired-subtree))
  (beginning-of-buffer)
  (forward-line)
  (dolist (el path)
    (search-forward el nil t)
    (when (not (dired-subtree--is-expanded-p))
      (dired-subtree-toggle)))
  (dired-move-to-filename))

(defun t/dired-collapse ()
  "Collapse all expanded directories in dired listing."
  (beginning-of-buffer)
  (while (not (eobp))
    (forward-line)
    (when (dired-subtree--is-expanded-p)
      (dired-subtree-toggle)))
  (beginning-of-buffer))

(defun t/dired-locate ()
  "Locate the visited file in dired or t-sidebar."
  (interactive)
  (let* ((path (s-replace (t/project-root) "" (or (buffer-file-name) "")))
         (path (s-split "/" path))
         (path (remove "" path)))
    (let* ((sidebar (concat ":" (t/project-root))))
      (if (t/sidebar-visible?)
          (pop-to-buffer sidebar)
        (t-toggle-sidebar)))
    (when (t/prefix-arg-universal?)
      (t/dired-collapse))
    (t/dired-locate-path path)))

;;; init tweaks
;; faster startup: avoid initializing a heavier major mode in the first buffer.
(setq initial-major-mode 'fundamental-mode
      inhibit-startup-screen t
      initial-scratch-message nil)

;; minibuffer prompt should be read-only and cursor-intangible.
(setq minibuffer-prompt-properties
      '(read-only t intangible t cursor-intangible t face minibuffer-prompt))
(add-hook 'minibuffer-setup-hook #'cursor-intangible-mode)

;; smoother scrolling with fewer expensive recalculations.
(setq fast-but-imprecise-scrolling t)
(setq scroll-conservatively 20)
(setq auto-window-vscroll nil)
(setq scroll-preserve-screen-position t)

;; disable bidirectional display reordering for LTR-only text; big perf win in large files.
(setq-default bidi-display-reordering 'left-to-right
              bidi-paragraph-direction 'left-to-right)
(setq bidi-inhibit-bpa t)

;; don't draw a cursor or paint selections in windows that aren't focused.
(setq cursor-in-non-selected-windows nil)
(setq highlight-nonselected-windows nil)

;; reduce lag while typing in large buffers.
(setq redisplay-skip-fontification-on-input t)

;; defer syntax highlighting until you stop typing, avoiding mid-keystroke stutter.
(setq jit-lock-defer-time 0)

;; no backups, lockfiles, or autosave files.
(setq make-backup-files nil)
(setq create-lockfiles nil)
(setq auto-save-default nil)

;; show columns
(setq column-number-mode t)

;; timers are useful
(put 'list-timers 'disabled nil)

;;; leader key
(defvar t-leader "SPC")
(defvar t-leader-alt "M-SPC")
(defvar t-leader-map (make-sparse-keymap))

(defvar t-leader-g-map (make-sparse-keymap) "git")
(keymap-set t-leader-map "g" t-leader-g-map)

(defun t/bind-leader-maps (&rest maps)
  (dolist (map maps)
    (when (keymapp map)
      (evil-define-key* 'normal map (kbd t-leader) t-leader-map)
      (evil-define-key* 'motion map (kbd t-leader) t-leader-map)
      (evil-define-key* 'normal map (kbd t-leader-alt) t-leader-map)
      (evil-define-key* 'motion map (kbd t-leader-alt) t-leader-map))))

;;; fonts
(setq t-font "Iosevka Nerd Font Mono")
(setq t-font-height (if is-mac 220 150))
(set-face-attribute 'default nil
                    :family "Iosevka Nerd Font Mono"
                    :height t-font-height)
(set-face-attribute 'variable-pitch nil
                    :family "IosevkaTerm Nerd Font Propo"
                    ;; :family "IosevkaTermSlab Nerd Font Propo"
                    :height (- t-font-height 50)
                    ;; :weight 'ultra-light
                    :weight 'light
                    :slant 'normal)
(set-face-attribute 'fixed-pitch nil
                    :family "IosevkaTerm Nerd Font Propo"
                    :height (- t-font-height 20))

(setq t-faces '(default variable-pitch fixed-pitch)
      t-org-faces '(org-block
                    org-code
                    org-verbatim
                    org-table
                    org-formula
                    org-block-begin-line
                    org-block-end-line
                    org-meta-line))
(after! org
  (dolist (face t-org-faces)
    (when (facep face)
      (set-face-attribute face nil :inherit 'fixed-pitch))))

(after! markdown-mode
  (set-face-attribute 'markdown-code-face nil :inherit 'fixed-pitch)
  (set-face-attribute 'markdown-inline-code-face nil :inherit 'fixed-pitch))

(keymap-set global-map "C-+" (cmd! (text-scale-set
				                            (1+ text-scale-mode-amount))))
(keymap-set global-map "C--" (cmd! (text-scale-set
				                            (1- text-scale-mode-amount))))
(keymap-set global-map "C-0" (cmd! (text-scale-set 0)))
(defun t/adjust-font (fn inc)
  (interactive)
  (dolist (face (append t-faces t-org-faces))
    (when (facep face)
      (let ((h (face-attribute face :height)))
        (when (numberp h)
          (set-face-attribute face nil :height (funcall fn h inc)))))))
(defun t/reset-font ()
  (interactive)
  (dolist (face (append t-faces t-org-faces))
    (when (facep face)
      (set-face-attribute face nil :height t-font-height))))
(keymap-set global-map "s-<kp-add>" (cmd! (t/adjust-font '+ 10)))
(keymap-set global-map "s-+" (cmd! (t/adjust-font '+ 10)))
(keymap-set global-map "s--" (cmd! (t/adjust-font '- 10)))
(keymap-set global-map "s-<wheel-down>" (cmd! (t/adjust-font '- 10)))
(keymap-set global-map "s-<wheel-up>" (cmd! (t/adjust-font '+ 10)))
(keymap-set global-map "s-<mouse-2>" #'t/reset-font)
(keymap-set global-map "s-0" #'t/reset-font)

;;; mouse nav
(keymap-set global-map "<mouse-8>" 'previous-buffer)
(keymap-set global-map "<mouse-9>" 'next-buffer)

;;; general
(keymap-set t-leader-map "," (cmd!
			                        (if (t/prefix-arg-universal?)
				                          (call-interactively 'consult-buffer-other-window)
				                        (call-interactively 'consult-buffer)
				                        )))
(keymap-set t-leader-map "RET" #'consult-bookmark)
(keymap-set t-leader-map "u" #'universal-argument)
(keymap-set t-leader-map t-leader #'consult-fd)
;; leader map minibuffer
(let ((maps (list minibuffer-local-map
		              minibuffer-local-ns-map
		              minibuffer-local-completion-map
		              minibuffer-local-must-match-map
		              minibuffer-local-isearch-map)))
  (dolist (map maps)
    (keymap-set map t-leader-alt t-leader-map)))
;; minibuffer map
(after! evil
  (evil-define-key 'insert minibuffer-mode-map (kbd "C-y") #'yank))

;;; utf-8
(modify-coding-system-alist 'file "" 'utf-8)

;;; mac specific
(when is-mac
  ;; dark title bar
  (add-to-list 'default-frame-alist '(ns-transparent-titlebar . t))
  (add-to-list 'default-frame-alist '(ns-appearance . dark))
  ;; (modify-frame-parameters (selected-frame) default-frame-alist)
  (setq
   ;; makes \ not be interpreted as M-/?
   mac-option-modifier 'meta
   mac-right-option-modifier nil
   ;; bind fn to H-
   ns-function-modifier 'hyper
   trash-directory "~/.Trash/emacs"))

;;; t/set-pairs: diy smartparens
(defvar t--pairs-alist nil)

(defun t--apply-pairs (pairs)
  (electric-pair-local-mode 1)
  (let ((seen nil)
	      (combined nil))
    (dolist (pair (append (default-value 'electric-pair-pairs) pairs))
      (unless (member pair seen)
	      (push pair seen)
	      (push pair combined)))
    (setq-local electric-pair-pairs (nreverse combined)))
  (setq-local electric-pair-text-pairs electric-pair-pairs)
  (setq-local electric-pair-inhibit-predicate
	            (lambda (c)
		            (and (not (assoc c pairs))
		                 (funcall #'electric-pair-default-inhibit c)))))

(defun t--apply-pairs-for-mode ()
  (let ((pairs (alist-get major-mode t--pairs-alist)))
    (when pairs
      (t--apply-pairs pairs))))

(defun t/set-pairs (mode pairs)
  (setf (alist-get mode t--pairs-alist) pairs)
  (add-hook (intern (format "%s-hook" mode)) #'t--apply-pairs-for-mode))

(setq display-line-numbers-type 'relative)

;;; toggles
(keymap-set t-leader-map "t d"
            (cmd!
             (set-window-dedicated-p (selected-window)
                                     (not (window-dedicated-p (selected-window))))))
(keymap-set t-leader-map "t D" #'toggle-debug-on-error)
(keymap-set t-leader-map "t e" #'global-emojify-mode)
(keymap-set t-leader-map "t i" (defun t/toggle-images ()
				                         (interactive)
				                         (when (equal major-mode 'eww-mode)
				                           (eww-toggle-images))))
(keymap-set t-leader-map "t l" #'display-line-numbers-mode)
(keymap-set t-leader-map "t h" #'t-idle-highlight-mode)
(keymap-set t-leader-map "t L" (cmd!
				                        (display-line-numbers-mode -1)
				                        (setq display-line-numbers-type
				                              (if (eq t display-line-numbers-type)
					                                'relative
					                              t))
				                        (display-line-numbers-mode 1)))
(keymap-set t-leader-map "t m" #'menu-bar-mode)
(keymap-set t-leader-map "t u" #'toggle-truncate-lines)
(keymap-set t-leader-map "t v" #'visual-line-mode)
(keymap-set t-leader-map "t w" #'whitespace-mode)

(defun t/refresh-vterm-bgs ()
  "Refresh vterm buffer backgrounds after theme change."
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (and (derived-mode-p 'vterm-mode)
                 (boundp 'vterm--term) vterm--term
                 (boundp 'vterm--process) (process-live-p vterm--process))
        (when-let ((win (get-buffer-window buf t)))
          (let* ((inhibit-read-only t)
                 (h (window-body-height win))
                 (w (max vterm-min-window-width
                         (- (window-body-width win)
                            (vterm--get-margin-width)))))
            (when (> h 1)
              (vterm--set-size vterm--term (1- h) w)
              (vterm--set-size vterm--term h w))))))))
(keymap-set t-leader-map "t t" (defun t/nano-theme-rotate ()
                                 "Toggle between nano-light and nano-dark."
                                 (interactive)
                                 (if (eq (frame-parameter nil 'background-mode) 'light)
                                     (nano-dark)
                                   (nano-light))
                                 (t/refresh-vterm-bgs)))
(keymap-set t-leader-map "t T" #'t/transparency)
(keymap-set t-leader-map "t r" (cmd!
                                (buffer-face-mode 'toggle)
                                (when buffer-face-mode (t/read))))

;;; quit
(keymap-set t-leader-map "q r" #'restart-emacs)

;;; buffers
(keymap-set t-leader-map "b b" #'consult-buffer)
(keymap-set t-leader-map "b B" #'persp-switch-to-buffer)
(keymap-set t-leader-map "b i" #'list-buffers)
(keymap-set t-leader-map "b d" #'kill-current-buffer)
(keymap-set t-leader-map "b n" #'evil-buffer-new)
(keymap-set t-leader-map "b O" #'persp-kill-other-buffers)

;;; code, compile
(keymap-set t-leader-map "c c" #'compile)
(keymap-set t-leader-map "c d" #'xref-find-definitions)

;;; m-x using leader
(keymap-set t-leader-map "x" #'execute-extended-command)

;;; org-capture
(keymap-set t-leader-map "X" #'org-capture)
(keymap-set t-leader-map "n p" #'narrow-to-page)
(keymap-set t-leader-map "n d" #'narrow-to-defun)
(keymap-set t-leader-map "n r" #'narrow-to-region)
(keymap-set t-leader-map "n w" #'widen)

;;; magit
(t-package magit gh "magit/magit" "9cb07d8" nil
  :commands (magit-log
	           magit-status
	           magit-file-stage
	           magit-diff-dwim
	           magit-push
	           magit-commit
	           magit-commit-create
	           magit-commit-amend
	           magit-commit-instant-fixup
	           magit-ediff-dwim)
  :deps ((compat   gh "emacs-compat/compat" "3e24d97")
	       (cond-let gh "tarsius/cond-let" "3b88187")
	       (llama    gh "tarsius/llama" "4d40240")
	       (with-editor gh "magit/with-editor" "5021ef6")
	       (transient gh "magit/transient" "0cacc84"))
  :init
  (setq-default magit-display-buffer-function 'magit-display-buffer-same-window-except-diff-v1)
  :config
  (defun t/magit-recenter-top (&rest _) (when (called-interactively-p 'interactive) (recenter 0)))
  (advice-add 'magit-section-forward-sibling :after 't/magit-recenter-top)
  (advice-add 'magit-section-backward-sibling :after 't/magit-recenter-top)

  (add-hook 'magit-revision-mode-hook 'toggle-truncate-lines)
  (add-hook 'magit-post-refresh-hook #'diff-hl-magit-post-refresh)
  (add-hook 'magit-mode-hook 'turn-off-evil-surround-mode)
  (dolist (magit-map (list
		                  magit-diff-mode-map
		                  magit-log-mode-map
		                  magit-process-mode-map
		                  magit-status-mode-map))
    (keymap-set magit-map t-leader t-leader-map))
  (after! evil
    (evil-define-key 'normal magit-status-mode-map "$" 'magit-process-buffer)))

;; magit binds
(keymap-set t-leader-g-map "b" #'magit-blame)
(keymap-set t-leader-g-map "B" #'t/browse-git-repo)
(keymap-set t-leader-g-map "g" #'magit-status)
(keymap-set t-leader-g-map "l" #'magit-log)
(keymap-set t-leader-g-map "d" #'magit-diff-dwim)
(keymap-set t-leader-g-map "e" #'magit-ediff-dwim)
(keymap-set t-leader-g-map "P" #'magit-push)
(keymap-set t-leader-g-map "c a" #'magit-commit-amend)
(keymap-set t-leader-g-map "c c" #'magit-commit-create)
(keymap-set t-leader-g-map "c F" #'magit-commit-instant-fixup)

;; hunk binds
(keymap-set t-leader-g-map "h" (t/micro-state
				                        nil
				                        "h" 'consult-hunks
				                        "H" 'consult-hunks-staged
				                        "b" 'consult-hunks-current-buffer
				                        "B" 'consult-hunks-staged-current-buffer
				                        "a" 'magit-commit-amend
				                        "c" 'magit-commit-create
				                        "f" 'magit-commit-instant-fixup
				                        "?" 'diff-hl-revert-hunk
 				                        "r" 'diff-hl-revert-hunk
				                        "s" 'diff-hl-stage-current-hunk
				                        "p" 'diff-hl-previous-hunk
				                        "n" 'diff-hl-next-hunk
				                        "k" 'diff-hl-previous-hunk
				                        "j" 'diff-hl-next-hunk
				                        ))
(keymap-set t-leader-g-map "S" #'magit-file-stage)
(keymap-set t-leader-g-map "U" #'diff-hl-unstage-file)
(keymap-set t-leader-g-map "r" #'diff-hl-revert-hunk)
(keymap-set t-leader-g-map "n" #'diff-hl-next-hunk)
(keymap-set t-leader-g-map "p" #'diff-hl-previous-hunk)
(keymap-set t-leader-g-map "s" #'diff-hl-stage-current-hunk)

;;; git timetravel
(t-package git-timemachine cb "pidu/git-timemachine" "d1346a7" nil
  :init
  (keymap-set t-leader-map "g T" 'git-timemachine))

;;; ediff
(defvar t-ediff--saved-wconf nil)

(after! ediff
  (setq ediff-diff-options "-w" ; turn off whitespace checking
        ediff-split-window-function #'split-window-horizontally
        ediff-window-setup-function #'ediff-setup-windows-plain
        ediff-use-long-help-message nil)

  (defun t/ediff-save-wconf ()
    (setq t-ediff--saved-wconf (current-window-configuration)))

  (defun t/ediff-restore-wconf ()
    (when (window-configuration-p t-ediff--saved-wconf)
      (set-window-configuration t-ediff--saved-wconf)))

  (add-hook 'ediff-before-setup-hook #'t/ediff-save-wconf)
  (add-hook 'ediff-quit-hook #'t/ediff-restore-wconf 'append)
  (add-hook 'ediff-suspend-hook #'t/ediff-restore-wconf 'append)

  (after! evil
    (t/bind-leader-maps ediff-mode-map)))

;;; search
(defun t/consult-line-dwim (&optional _ignore init)
  "Use `consult-ripgrep-file' when visiting a file, otherwise use `consult-line'."
  (interactive)
  (when (derived-mode-p 'vterm-mode)
    (vterm-copy-mode 1))
  (consult-line init))

(defun t/consult-with-region (fn)
  "Run consult 'fn' with selected region as the query."
  (lambda (arg)
    (interactive "P")
    (let ((region (and (region-active-p)
		                   (buffer-substring-no-properties
			                  (region-beginning) (region-end)))))
      (evil-exit-visual-state)
      (let ((this-command fn)
            (real-this-command fn))
        (funcall fn arg region)))))
(keymap-set t-leader-map "." (t/consult-with-region 'consult-fd))
(keymap-set t-leader-map "s s" (t/consult-with-region 't/consult-line-dwim))
(keymap-set t-leader-map "s S" (t/consult-with-region 'consult-line-multi))
(keymap-set t-leader-map "s p" (t/consult-with-region 'consult-ripgrep))
(keymap-set t-leader-map "s g" (t/consult-with-region 'consult-git-grep))
(keymap-set t-leader-map "s G" (t/consult-with-region 'consult-grep))
(keymap-set t-leader-map "s i" 'consult-imenu)
(keymap-set t-leader-map "s d" (cmd! (dired (read-directory-name "Ripgrep dir: " default-directory nil t))))
(keymap-set t-leader-map "s M" #'evil-show-marks)
(keymap-set t-leader-map "s R" #'evil-show-registers)
(keymap-set t-leader-map "s e" #'emoji-search)
(keymap-set t-leader-map "s u" #'t/sudo-edit)

;;; files
(keymap-set t-leader-map "f f" #'find-file)
(keymap-set t-leader-map "f D" (cmd! (dired (read-directory-name "Dired: "))))
(keymap-set t-leader-map "f r" #'recentf)
(keymap-set t-leader-map "f l" #'t-toggle-sidebar)
(keymap-set t-leader-map "f L" 't/dired-locate)

(keymap-set t-leader-map "f P" (cmd! (consult-find user-emacs-directory "init.el")))

;;; insert
(keymap-set t-leader-map "i e" #'emojify-insert-emoji)
(keymap-set t-leader-map "i u" #'t/insert-unicode)

;;; avy
(t-package avy gh "abo-abo/avy" "933d1f3" nil
  :deps ((cl-lib sav "emacs/elpa.git" "826eda9"))
  :commands (avy-goto-char-2
	           avy-goto-line
	           avy-move-line
	           avy-goto-word-or-subword-1)
  :init
  (defmacro t/avy-all-windows (fn)
    "Make avy search all windows if C-u is given."
    `(lambda (arg)
       (interactive "P")
       (let ((avy-all-windows (equal arg '(4)))
             (current-prefix-arg nil))
         (call-interactively #',fn))))
  (keymap-set t-leader-map "j c" (t/avy-all-windows avy-goto-char-2))
  (keymap-set t-leader-map "j l" (t/avy-all-windows avy-goto-line))
  (keymap-set t-leader-map "j m" (t/avy-all-windows avy-move-line))
  (keymap-set t-leader-map "j w" (t/avy-all-windows avy-goto-word-or-subword-1))
  (setq avy-all-windows nil
	      avy-background t
	      avy-case-fold-search nil
	      avy-highlight-first t
	      avy-style 'at-full
	      avy-timeout-seconds 0.2
        avy-single-candidate-jump nil   ; always specify candidate
        avy-keys '(?j ?f ?d ?k ?s ?a))
  (defun t/setup-avy ()
    (interactive)
    (after! avy
      (let* ((bb (face-background 'default nil t))
	           (b (face-background 'default nil t))
	           (f "DeepPink1"))
	      (set-face-attribute 'avy-background-face nil :foreground "#657")
	      (set-face-attribute 'avy-lead-face   nil :background b :foreground f :weight 'bold)
	      (set-face-attribute 'avy-lead-face-0 nil :background b :foreground f :weight 'bold)
	      (set-face-attribute 'avy-lead-face-1 nil :background b :foreground f :weight 'bold)
	      (set-face-attribute 'avy-lead-face-2 nil :background b :foreground f :weight 'bold)
	      t)))
  (add-hook 'after-change-major-mode-hook 't/setup-avy))

;;; jump to links
(t-package link-hint gh "noctuid/link-hint.el" "8fda5dc" nil
  :deps ((avy gh "abo-abo/avy" "933d1f3"))
  :commands (link-hint-open-link
             link-hint-copy-link)
  :init
  (keymap-set t-leader-map "s l" (t/avy-all-windows link-hint-open-link))
  (keymap-set t-leader-map "s L" #'ffap-menu))

;;; eval
(keymap-set t-leader-map "m e b" #'eval-buffer)
(keymap-set t-leader-map "m e d" #'eval-defun)
(keymap-set t-leader-map "m e r" #'eval-region)
(keymap-set t-leader-map "m e e" #'eval-last-sexp)
(keymap-set t-leader-map "m e :" #'eval-expression)

;;; org search
(keymap-set t-leader-map "m g g" #'consult-org-agenda)
(keymap-set t-leader-map "m g A" (cmd! (consult-org-heading t 'agenda-with-archives)))

;;; project
(defun t--project-dir-name (dir)
  (file-name-nondirectory (directory-file-name dir)))
(defun t--project-persp-name (project)
  (t--project-dir-name (project-root project)))
(defun t--persp-switch-to-project (&optional project)
  (when-let ((proj (or project (project-current))))
    (persp-switch (t--project-persp-name proj))))
(defun t--zoxide-dirs ()
  "Directories known to zoxide (what `j' in zsh uses), most frecent first."
  (when (executable-find "zoxide")
    (mapcar (lambda (d) (file-name-as-directory (abbreviate-file-name d)))
            (process-lines-ignore-status "zoxide" "query" "--list"))))
(defun t--projects-dirs ()
  "Subdirectories of ~/Projects."
  (let ((root (expand-file-name "~/Projects")))
    (when (file-directory-p root)
      (mapcar (lambda (d) (file-name-as-directory (abbreviate-file-name d)))
              (seq-filter #'file-directory-p
                          (directory-files root t "\\`[^.]"))))))
(defun t--project-prompt-dir ()
  "Prompt for a project dir: zoxide dirs by frecency, then remembered projects, then ~/Projects."
  (project--ensure-read-project-list)
  (let* ((dirs (delete-dups (append (t--zoxide-dirs)
                                    (project-known-project-roots)
                                    (t--projects-dirs))))
         (table (lambda (str pred action)
                  (if (eq action 'metadata)
                      '(metadata (category . file)
                                 (display-sort-function . identity)
                                 (cycle-sort-function . identity))
                    (complete-with-action action dirs str pred))))
         (dir (completing-read "Project: " table nil t)))
    (when (executable-find "zoxide")
      (call-process "zoxide" nil 0 nil "add" (expand-file-name dir)))
    dir))
(defun t-project-switch ()
  "Switch to a project in its own perspective, opening magit status.
A dir that is not a git repo opens `project-find-file' instead."
  (interactive)
  (require 'project)
  (let* ((dir (t--project-prompt-dir))
         (default-directory (file-name-as-directory dir))
         (proj (project-current nil default-directory)))
    (persp-switch (t--project-dir-name default-directory))
    (when proj
      (project-remember-project proj))
    (if (and (locate-dominating-file default-directory ".git") (featurep 'magit))
        (magit-status-setup-buffer default-directory)
      (project-find-file))))

;;; highlight stuff
(progn
  (use-package hi-lock
    :init
    (add-hook 'after-init-hook 'global-hi-lock-mode))
  (defun t/hi-lock-face-at-point ()
    (interactive)
    (seq-filter (lambda (f) (string-prefix-p "hi-" (symbol-name f)))
                (ensure-list (get-text-property (point) 'face))))
  (keymap-set t-leader-map "h l r" #'highlight-regexp)
  (keymap-set t-leader-map "h l p" #'highlight-phrase)
  (keymap-set t-leader-map "h l s" #'highlight-symbol-at-point)
  (keymap-set t-leader-map "h l l" (defun t/hi-lock-or-remove ()
                                     (interactive)
                                     (if (t/hi-lock-face-at-point)
                                         (call-interactively 'unhighlight-regexp)
                                       (call-interactively 'highlight-symbol-at-point))))
  (keymap-set t-leader-map "h l k" #'unhighlight-regexp)
  (keymap-set t-leader-map "h l DEL" #'unhighlight-regexp))

;;; describe
(keymap-set t-leader-map "h a" #'apropos)
(keymap-set t-leader-map "h b" #'describe-bindings)
(keymap-set t-leader-map "h c" #'describe-command)
(keymap-set t-leader-map "h C" #'describe-char)
(keymap-set t-leader-map "h e" #'view-echo-area-messages)
(keymap-set t-leader-map "h f" #'describe-function)
(keymap-set t-leader-map "h i" #'consult-info)
(keymap-set t-leader-map "h h" #'consult-man)
(keymap-set t-leader-map "h F" #'describe-face)
(keymap-set t-leader-map "h k" #'describe-key)
(keymap-set t-leader-map "h K" #'Info-goto-emacs-key-command-node)
(keymap-set t-leader-map "h m" #'describe-mode)
(keymap-set t-leader-map "h M" #'describe-keymap)
(keymap-set t-leader-map "h p" #'describe-package)
(keymap-set t-leader-map "h s" #'describe-symbol)
(keymap-set t-leader-map "h v" #'describe-variable)
(keymap-set t-leader-map "h r r" (cmd! (load-file (expand-file-name "init.el" user-emacs-directory))))

;;; project
(keymap-set t-leader-map "p p" #'t-project-switch)
(keymap-set t-leader-map "p r" #'t-rescan-packages)
(keymap-set t-leader-map "p o" (cmd!
                                (shell-command
                                 (format (cond
                                          (is-mac "open -a Finder -- %s")
                                          (is-linux "xdg-open %s")
                                          (t (user-error "Dunno how to open")))
                                         (shell-quote-argument (expand-file-name default-directory))))))

;;; windows
(after! evil
  (keymap-set t-leader-map "w" evil-window-map) ;; elpa/evil/evil-maps.el
  (keymap-set t-leader-map "w d" #'delete-window)
  (keymap-set t-leader-map "w m m" #'delete-other-windows)
  (keymap-set t-leader-map "w t" #'evil-window-rotate-downwards))

;;; window nav
(keymap-set t-leader-map "w L" #'evil-window-move-far-right)
(keymap-set t-leader-map "w H" #'evil-window-move-far-left)
(keymap-set t-leader-map "w K" #'evil-window-move-very-top)
(keymap-set t-leader-map "w J" #'evil-window-move-very-bottom)

(keymap-set global-map "M-s-<up>" #'evil-window-up)
(keymap-set global-map "M-s-<right>" #'evil-window-right)
(keymap-set global-map "M-s-<left>" #'evil-window-left)
(keymap-set global-map "M-s-<down>" #'evil-window-down)

(keymap-set t-leader-map "w M"
	          (t/micro-state nil
			                     "<left>" (cmd! (cond
					                                 ((and (boundp 'olivetti-mode) olivetti-mode)
					                                  (olivetti-shrink))))
			                     "<right>" (cmd! (cond
					                                  ((and (boundp 'olivetti-mode) olivetti-mode)
					                                   (olivetti-expand))))))
(keymap-set t-leader-map "w s"
	          (t/micro-state
	           nil
	           "<left>" (cmd! (cond
			                       ((and (window-in-direction 'right) (window-in-direction 'left))
			                        (evil-resize-window (- (window-width) 8) t))
			                       ((window-in-direction 'left) (evil-resize-window (+ (window-width) 8) t))
			                       ((window-in-direction 'right) (evil-resize-window (- (window-width) 8) t))
			                       (t (execute-kbd-macro "h"))))
	           "<right>" (cmd! (cond
			                        ((and (window-in-direction 'right) (window-in-direction 'left))
			                         (evil-resize-window (+ (window-width) 8) t))
			                        ((window-in-direction 'right) (evil-resize-window (+ (window-width) 8) t))
			                        ((window-in-direction 'left) (evil-resize-window (- (window-width) 8) t))
			                        (t (execute-kbd-macro "l"))))
	           "<up>" (cmd! (cond
			                     ((and (window-in-direction 'up) (window-in-direction 'down))
			                      (evil-resize-window (+ (window-height) 4)))
			                     ((window-in-direction 'down) (evil-resize-window (- (window-height) 4)))
			                     ((window-in-direction 'up) (evil-resize-window (+ (window-height) 4)))
			                     (t (execute-kbd-macro "k"))))
	           "<down>" (cmd! (cond
			                       ((and (window-in-direction 'up) (window-in-direction 'down))
			                        (evil-resize-window (- (window-height) 4)))
			                       ((window-in-direction 'up) (evil-resize-window (- (window-height) 4)))
			                       ((window-in-direction 'down) (evil-resize-window (+ (window-height) 4)))
			                       (t (execute-kbd-macro "j"))))))

;;; undo
(t-package undo-fu gh "emacsmirror/undo-fu" "5684ef2" nil
  :init
  (setq evil-undo-system 'undo-fu))

;;; undo tree
(t-package vundo gh "casouri/vundo" "04caf7e" nil
  :config
  (autoload 'vundo-diff "vundo-diff" nil t)
  (autoload 'vundo-diff-mark "vundo-diff" nil t)
  (autoload 'vundo-diff-unmark "vundo-diff" nil t))

;;; evil
;; Must be set before loading evil or evil-collection.
(setq evil-want-keybinding nil)
(t-package evil gh "emacs-evil/evil" "6a3e1dd" nil
  :init
  (setq evil-want-integration t
	      evil-want-keybinding nil
	      evil-want-C-u-scroll t
        evil-want-Y-yank-to-eol t
	      evil-split-window-right t
	      evil-split-window-below t
	      evil-move-beyond-eol t
	      evil-search-module 'evil-search
	      evil-symbol-word-search t)
  :hook (after-init . evil-mode)
  :config
  (defun t--set-evil-cursors (&optional arg)
    (with-selected-frame (if (framep arg) arg (selected-frame))
      (let ((normal-color (or (face-foreground 'cursor nil t)
			                        (frame-parameter nil 'cursor-color)
			                        (face-foreground 'default nil t))))
	      (setq evil-emacs-state-cursor '(box "gold")
	            evil-normal-state-cursor `(box ,(plist-get t-colors :head)))
	      (evil-refresh-cursor))))
  (add-hook 'after-load-theme-hook #'t--set-evil-cursors)
  (add-hook 'enable-theme-functions #'t--set-evil-cursors)
  (add-hook 'after-make-frame-functions #'t--set-evil-cursors)
  (add-hook 'after-init-hook #'t--set-evil-cursors)
  (t--set-evil-cursors)
  (defun t-move-line-up ()
    "Move the current line up by one."
    (interactive)
    (transpose-lines 1)
    (forward-line -2))
  (defun t-move-line-down ()
    "Move the current line down by one."
    (interactive)
    (forward-line 1)
    (transpose-lines 1)
    (forward-line -1))
  ;; leader
  (keymap-set evil-normal-state-map t-leader t-leader-map)
  (keymap-set evil-motion-state-map t-leader t-leader-map)
  (keymap-set evil-visual-state-map t-leader t-leader-map)
  (keymap-set evil-normal-state-map t-leader-alt t-leader-map)
  (keymap-set evil-motion-state-map t-leader-alt t-leader-map)
  (keymap-set evil-visual-state-map t-leader-alt t-leader-map)
  (keymap-set evil-insert-state-map t-leader-alt t-leader-map)
  (keymap-set evil-emacs-state-map  t-leader-alt t-leader-map)
  ;; scroll
  (keymap-set evil-normal-state-map "C-a" #'evil-beginning-of-line)
  (keymap-set evil-motion-state-map "C-a" #'evil-beginning-of-line)
  (keymap-set evil-insert-state-map "C-a" #'evil-beginning-of-line)
  (keymap-set evil-normal-state-map "C-e" #'evil-end-of-line)
  (keymap-set evil-motion-state-map "C-e" #'evil-end-of-line)
  (keymap-set evil-insert-state-map "C-e" #'evil-end-of-line)
  (keymap-set evil-normal-state-map "C-k" #'kill-line)
  (keymap-set evil-insert-state-map "C-k" #'kill-line)
  ;; org-mode conflicts
  ;;(keymap-set evil-normal-state-map "M-<up>" nil)
  ;;(keymap-set evil-normal-state-map "M-<down>" nil)
  ;;(keymap-set evil-normal-state-map "M-<up>" #'t-move-line-up)
  ;;(keymap-set evil-normal-state-map "M-<down>" #'t-move-line-down)
  (after! evil
    (evil-define-key 'normal Buffer-menu-mode-map (kbd "RET") #'Buffer-menu-select)
    (evil-define-key 'motion Buffer-menu-mode-map (kbd "RET") #'Buffer-menu-select)))


;;; evil-collection
(t-package evil-collection gh "emacs-evil/evil-collection" "783c96b" nil
  :deps ((annalist gh "noctuid/annalist.el" "f83019d")
         (evil gh "emacs-evil/evil" "6a3e1dd"))
  :init
  (setq evil-collection-setup-minibuffer t
        ;; Don't use zz and zq for org src editing
        evil-collection-key-blacklist '("ZZ" "ZQ" "SPC" "M-SPC"))
  :config
  (evil-collection-init))

;;; evil-anzu
(t-package evil-anzu gh "emacsorphanage/evil-anzu" "7309650" nil
  :hook (after-init . global-anzu-mode)
  :deps ((anzu gh "emacsorphanage/anzu" "21cb5ab"))
  :config
  (set-face-attribute 'anzu-mode-line nil :foreground (plist-get t-colors :hl))
  (set-face-attribute 'anzu-mode-line-no-match nil :foreground (plist-get t-colors :head)))

;;; evil-surround
(t-package evil-surround gh "emacs-evil/evil-surround" "e654837" nil
  :hook (after-init . global-evil-surround-mode)
  :config
  (after! evil
    (evil-define-key 'visual evil-surround-mode-map "S" 'evil-substitute)
    (evil-define-key 'visual evil-surround-mode-map "s" 'evil-surround-region)))

;;; evil-escape
(t-package evil-escape gh "syl20bnr/evil-escape" "f4e9116" nil
  :deps ((evil gh "emacs-evil/evil" "6a3e1dd"))
  :init
  (setq evil-escape-key-sequence (kbd "jk"))
  :config
  (evil-escape-mode))

;;; h j, h k: what g j and g k do in the buffer, under one hand
(defvar t-h-chord-delay 0.1
  "Seconds j or k may follow h to count as g j or g k.")

(define-minor-mode t-h-chord-mode
  "Make h j and h k in normal and motion state run what g j and g k run.
Visual lines in a file, sections in magit, errors in compilation - one
binding of h for every mode, h itself still does what the mode has it
do, a moment later."
  :global t)

(defun t/h-chord ()
  "Run what g j or g k runs when j or k follows quickly, otherwise what h runs.
The commands are looked up in the buffer with this mode out of the
way, so h does what the mode has it do - `evil-backward-char',
`magit-dispatch' - and a key that follows is handed on to it."
  (interactive)
  (let* ((event (read-event nil nil t-h-chord-delay))
         (keys (if (memq event '(?j ?k))
                   (vector ?g event)
                 (when event (push event unread-command-events))
                 [?h]))
         (command (let ((t-h-chord-mode nil)) (key-binding keys))))
    (when (commandp command)
      (setq this-command command)
      (call-interactively command))))

(after! evil
  ;; a minor mode key wins over the keys of the major modes, magit's h
  ;; included, and turning the mode off for a moment uncovers them
  (evil-define-minor-mode-key '(normal motion) 't-h-chord-mode "h" #'t/h-chord)
  (t-h-chord-mode 1))

;;; evil-visualstar
(t-package evil-visualstar gh "bling/evil-visualstar" "06c053d" nil
  :config
  (global-evil-visualstar-mode))

;;; evil-commentary
(t-package evil-commentary gh "linktohack/evil-commentary" "c5945f2" nil
  :deps ((evil gh "emacs-evil/evil" "6a3e1dd"))
  :config
  (evil-commentary-mode))

;;; evil-cleverparens
(t-package evil-cleverparens gh "emacs-evil/evil-cleverparens" "4c413a1" nil
  :deps ((evil gh "emacs-evil/evil" "6a3e1dd")
         (paredit gh "emacsmirror/paredit" "af07577")
         (dash gh "magnars/dash.el" "d746dd9")
         (smartparens gh "Fuco1/smartparens" "82d2cf0"))
  :hook ((emacs-lisp-mode . evil-cleverparens-mode)
         (emacs-lisp-mode . enable-paredit-mode)))

;;; evil-goggles
(t-package evil-goggles gh "edkolev/evil-goggles" "34ca276" nil
  :deps ((evil gh "emacs-evil/evil" "6a3e1dd"))
  :hook ((after-init . evil-goggles-mode)
         (after-init . evil-goggles-use-magit-faces)))

;;; evil-snipe with f/F/t/T
(t-package evil-snipe gh "hlissner/evil-snipe" "16317d7" nil
  :hook ((after-init . evil-snipe-mode)
         (after-init . evil-snipe-override-mode)))

;;; info mode
(after! (evil info)
  (t/bind-leader-maps Info-mode-map)
  (evil-define-key 'normal Info-mode-map (kbd "H") #'Info-history-back)
  (evil-define-key 'normal Info-mode-map (kbd "L") #'Info-history-forward)
  (keymap-set Info-mode-map "<mouse-8>" 'Info-history-back)
  (keymap-set Info-mode-map "<mouse-9>" 'Info-history-forward)
  (unbind-key (kbd "h") 'Info-mode-map)
  (unbind-key (kbd "l") 'Info-mode-map)
  ;; (add-hook 'Info-mode-hook 'olivetti-mode)
  (add-hook 'Info-mode-hook 'variable-pitch-mode))

;;; woman mode
(after! (evil woman)
  (t/bind-leader-maps woman-mode-map)
  (evil-define-key 'normal woman-mode-map (kbd "H") #'WoMan-previous-manpage)
  (evil-define-key 'normal woman-mode-map (kbd "L") #'WoMan-next-manpage)
  (keymap-set woman-mode-map "<mouse-8>" 'WoMan-previous-manpage)
  (keymap-set woman-mode-map "<mouse-9>" 'WoMan-next-manpage)
  (unbind-key (kbd "h") 'woman-mode-map)
  (unbind-key (kbd "l") 'woman-mode-map))

;;; help-mode / custom-mode leader
(after! (evil evil-collection)
  (t/bind-leader-maps help-mode-map custom-mode-map))
(keymap-set custom-mode-map "s-s" 'Custom-save)

;;; help-mode
(setq help-window-select t)
(after! (evil evil-collection)
  (evil-define-key 'normal help-mode-map (kbd "H") #'help-go-back)
  (evil-define-key 'normal help-mode-map (kbd "L") #'help-go-forward)
  (t/bind-leader-maps help-mode-map))

;;; image-mode leader
(after! (evil image-mode)
  (t/bind-leader-maps image-mode-map))

;;; debugger-mode
(after! (evil debug)
  (t/bind-leader-maps debugger-mode-map))

;;; t-sidebar
(defvar t-sidebar-buffer-prefix ":")

(defun t--sidebar-width ()
  (let* ((fw (frame-width))
         (div (if (> fw 250) 4 3)))
    (/ fw div)))

(defun t--display-sidebar (buffer alist)
  (let ((win (display-buffer-in-side-window
              buffer
              (append alist
                      `((side . left)
                        (slot . 0)
                        (window-width . ,(t--sidebar-width))
                        (window-parameters . ((no-delete-other-windows . t))))))))
    (when (bufferp win)
      (setq win (get-buffer-window win)))
    (when (window-live-p win)
      (set-window-dedicated-p win t))
    win))

(add-to-list 'display-buffer-alist
             `(,(concat "^" (regexp-quote t-sidebar-buffer-prefix))
               (t--display-sidebar)))

(defun t/sidebar-visible? ()
  (interactive)
  (let* ((sidebar-project (t/project-root))
         (sidebar-name (concat t-sidebar-buffer-prefix sidebar-project))
         (sidebar-buffer (get-buffer sidebar-name)))
    (and sidebar-buffer (get-buffer-window sidebar-buffer))))

(defun t-toggle-sidebar ()
  (interactive)
  (unless (featurep 'dired-subtree)
    (require 'dired-subtree))
  (let* ((sidebar-project (t/project-root))
         (sidebar-name (concat t-sidebar-buffer-prefix sidebar-project))
         (sidebar-buffer (get-buffer sidebar-name)))
    (if (t/sidebar-visible?)
        (delete-window (get-buffer-window sidebar-buffer))
      (when (not sidebar-buffer)
        (with-current-buffer (dired-noselect sidebar-project)
          ;; unadvertise buffer so dired does not consider it on subsequent dired-jump
          (dired-unadvertise (dired-current-directory))
          (rename-buffer sidebar-name)
          (dired-hide-details-mode)))
      (progn
        (pop-to-buffer sidebar-name)
        (with-current-buffer sidebar-name
          (visual-line-mode -1)
          (setq-local truncate-lines t))
        (set-window-dedicated-p (selected-window) t)
        (set-window-parameter (selected-window) 'no-delete-other-windows t)))))

;;; dired icons
;; U+F07B = nf-fa-folder, U+F016 = nf-fa-file-o (NF2 PUA range, safe i in Iosevka)
(defun t/dired-icon (file)
  (if (file-directory-p file)
      (char-to-string #xF07B)
    (char-to-string #xF016)))

(defvar-local t/dired-icons-timer nil)

;; git-ignored entries are dimmed so they stand out from tracked ones.
(defface t/dired-git-ignored '((t :inherit nano-faded))
  "Face for git-ignored files and directories in dired listings.")

(advice-add 'nano-install-theme :after
            (defun t/set-dired-git-ignored-face ()
              "Dim the git-ignored face a step below `nano-faded'."
              (require 'color)
              (set-face-attribute
               't/dired-git-ignored nil
			         :foreground (color-darken-name
                            (face-foreground 'nano-faded nil t) 25))))

(defun t/dired-git-ignored-table (files)
  "Return a hash table of the absolute FILES that git ignores."
  (let* ((ignored (make-hash-table :test #'equal))
         (root (locate-dominating-file default-directory ".git"))
         ;; a single path outside the repo aborts the whole batch with exit
         ;; 128, and `..' is one of those as soon as H unhides entries.
         (files (when root
                  (seq-filter (lambda (file)
                                (file-in-directory-p (expand-file-name file) root))
                              files))))
    (when (and files (executable-find "git"))
      (with-temp-buffer
        (dolist (file files) (insert file "\0"))
        ;; exit 0 means at least one path matched an ignore rule, 1 means none.
        (when (eq 0 (call-process-region (point-min) (point-max) "git" t t nil
                                         "check-ignore" "-z" "--stdin"))
          (dolist (file (split-string (buffer-string) "\0" t))
            (puthash file t ignored)))))
    ignored))

(defun t/dired-icons-do ()
  (remove-overlays (point-min) (point-max) 't/dired-icon t)
  (let (entries)
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (when-let* ((file (dired-get-filename nil t))
                    (pos  (dired-move-to-filename)))
          (push (list pos (line-end-position) file) entries))
        (forward-line 1)))
    (let ((ignored (t/dired-git-ignored-table (mapcar #'caddr entries))))
      (pcase-dolist (`(,pos ,eol ,file) entries)
        (let* ((ignored? (gethash file ignored))
               (ov (make-overlay pos pos)))
          (overlay-put ov 't/dired-icon t)
          (overlay-put ov 'before-string
                       (propertize (concat (t/dired-icon file) " ")
                                   'face (if ignored? 't/dired-git-ignored 'nano-faded)))
          (when ignored?
            ;; dim the name itself, overriding dired's own fontification.
            (let ((ov (make-overlay pos eol)))
              (overlay-put ov 't/dired-icon t)
              (overlay-put ov 'face 't/dired-git-ignored))))))))

(defun t/dired-add-icons ()
  "Debounce icon redraws so rapid hook calls coalesce into one scan."
  (when (timerp t/dired-icons-timer)
    (cancel-timer t/dired-icons-timer))
  (let ((buf (current-buffer)))
    (setq t/dired-icons-timer
          (run-with-idle-timer 0 nil
                               (lambda ()
                                 (when (buffer-live-p buf)
                                   (with-current-buffer buf
                                     (setq t/dired-icons-timer nil)
                                     (t/dired-icons-do))))))))

(add-hook 'dired-after-readin-hook         #'t/dired-add-icons)
(add-hook 'dired-subtree-after-insert-hook #'t/dired-add-icons)
(add-hook 'dired-subtree-after-remove-hook #'t/dired-add-icons)
(add-hook 'dired-mode-hook
          (lambda ()
            (add-hook 'after-change-functions
                      (lambda (&rest _) (t/dired-add-icons))
                      nil t)))

;;; dired
(use-package dired
  :ensure nil
  :init
  (setq dired-auto-revert-buffer t
        dired-listing-switches "-lah --group-directories-first")
  (add-hook 'dired-mode-hook
            (defun t/dired-setup-hidden-files ()
              (dired-omit-mode 1)
              (setq-local dired-omit-files "^\\.")
              ;; Keep sidebar/dired entries on one visual line.
              (visual-line-mode -1)
              (setq-local truncate-lines t))))
(after! '(dired evil)
  (defun t-dired-k ()
    "Kill subdir."
    (interactive)
    (if current-prefix-arg
	      (dired-kill-subdir)
      (dired-previous-line 1)))
  (evil-set-initial-state 'dired-mode 'normal)
  (add-hook 'dired-mode-hook #'dired-hide-details-mode)
  ;; evil-collection binds TAB to `dired-subtree-toggle' once dired-subtree
  ;; loads, clobbering the binding below. Remap it so SPC u TAB still recurses.
  (keymap-set dired-mode-map "<remap> <dired-subtree-toggle>" #'t/dired-subtree-tab)
  (evil-define-key 'normal dired-mode-map
    (kbd t-leader) t-leader-map
    (kbd "H") #'dired-omit-mode
    (kbd "j") #'dired-next-line
    (kbd "k") #'t-dired-k
    (kbd "(") (cmd! (dired-hide-details-mode 1))
    (kbd ")") (cmd! (dired-hide-details-mode 0))
    (kbd "q") #'quit-window
    ;;(kbd "C-u") #'evil-scroll-up
    (kbd "TAB") #'t/dired-subtree-tab
    (kbd "<tab>") #'t/dired-subtree-tab
    (kbd "<follow-link>") nil
    ;; after hold. nil falls through to `mouse-yank-primary', which rings the bell
    (kbd "<mouse-2>") #'ignore
    ;; mouse always togggles folder or opens file
    (kbd "<down-mouse-1>") (cmd! (mouse-set-point last-input-event)
				                         (let ((split-window-preferred-function nil))
				                           (if (dired-subtree--dired-line-is-directory-or-link-p)
				                               (t/dired-subtree-tab)
				                             (find-file (dired-get-filename)))))
    ;; open never split
    (kbd "<return>") (cmd! (if (t/prefix-arg-universal?)
			                         (call-interactively 'dired-find-file)
			                       (let ((split-window-preferred-function nil))
			                         (call-interactively 'dired-find-file))))))

;;; dired subtree
(t-package dired-subtree gh "Fuco1/dired-hacks" "de9336f" nil
  :deps ((dash gh "magnars/dash.el" "d746dd9"))
  :commands (dired-subtree-toggle dired-subtree--dired-line-is-directory-or-link-p))

;;; direnv
(t-package direnv gh "wbolster/emacs-direnv" "c1f38f7" nil
  :hook ((prog-mode-hook . direnv-mode)))

;;; .env files
(use-package conf-mode
  :mode ("\\.env\\..*\\'" "\\.env\\'")
  :init
  (add-to-list 'auto-mode-alist '("\\.env\\'" . conf-mode)))

;;; compilation
(use-package compile
  :init
  (setq compilation-always-kill t
        compilation-scroll-output t
        ansi-color-for-compilation-mode t)
  :config
  (add-hook 'compilation-filter-hook #'ansi-color-compilation-filter))

;; automatically chmod +x any saved file that starts with a shebang line.
(add-hook 'after-save-hook #'executable-make-buffer-file-executable-if-script-p)

;;; highlight TODO
(t-package hl-todo gh "tarsius/hl-todo" "527d545" nil
  :config
  (global-hl-todo-mode))

;;; colors
(t-package rainbow-mode gh "emacsmirror/rainbow-mode" "f7db3b5" nil
  :hook ((css-mode-hook . rainbow-mode)
         (html-mode-hook . rainbow-mode)
         (prog-mode-hook . rainbow-mode))
  :init
  (keymap-set t-leader-map "t c" 'rainbow-mode))

;;; theme synced persp-face
(defun t/sync-persp-face (&optional frame)
  "Make selected workspace font fit the theme."
  (when (facep 'persp-selected-face)
    (with-selected-frame (or frame (selected-frame))
      (set-face-attribute 'persp-selected-face nil
			                    :inherit 'unspecified
			                    :foreground (plist-get t-colors :hl)
			                    :background 'unspecified
			                    :box nil))))
(add-hook 'after-load-theme-hook #'t/sync-persp-face)
(add-hook 'doric-themes-after-load-theme-hook #'t/sync-persp-face)
(add-hook 'after-make-frame-functions #'t/sync-persp-face)
(add-hook 'after-init-hook #'t/sync-persp-face)
(add-hook 'persp-mode-hook #'t/sync-persp-face)

;;; perspectives
(t-package perspective gh "nex3/perspective-el" "62e6f6d" nil
  :init
  (setq persp-state-default-file
	      (expand-file-name "perspective-state.el" t-state-dir)
	      persp-mode-prefix-key nil
	      persp-suppress-no-prefix-key-warning t
	      persp-show-modestring t)
  :config
  (persp-mode 1)
  (t/sync-persp-face)
  (keymap-set t-leader-map "-" #'persp-switch)
  (keymap-set t-leader-map "TAB" 'perspective-map)
  (keymap-set t-leader-map "a n" #'persp-next)
  (keymap-set t-leader-map "a p" #'persp-prev)
  (after! perspective
    (keymap-set perspective-map "k" #'persp-kill)
    (keymap-set perspective-map "s" #'persp-state-save)
    (keymap-set perspective-map "l" #'persp-state-load))
  (after! project
    (add-hook 'project-switch-project-hook #'t--persp-switch-to-project)))


;;; theme: nano
(load-file (expand-file-name "~/.emacs.d/nano.el"))

;;; which-key, built since 30.1
(use-package which-key
  :init
  (which-key-mode))

;;; writing
(t-package olivetti gh "rnkn/olivetti" "d2ccae5" nil
  :commands (olivetti-mode)
  :init
  (defun t/nice-width ()
    (cond ((> (window-width) 175) 0.5)
          (t 0.6)))
  (setq t-nice-width (t/nice-width))
  (add-hook 'olivetti-mode-on-hook (defun t/olivetti-width ()
                                     (setq-local olivetti-body-width t-nice-width)))
  (keymap-set t-leader-map "r o" #'olivetti-mode))

;;; vterm
(t-package vterm gh "akermu/emacs-libvterm" "7092111" nil
  :commands (vterm)
  :init
  (keymap-set t-leader-map "o t" #'vterm)
  (after! evil
    (defun t/vterm-project (&optional arg)
      (interactive "P")
      (let ((vterm-buffer-name (format "*vterm:%s*" (t/project-root))))
        (vterm arg)))
    (dolist (map (list evil-motion-state-map
                       evil-normal-state-map))
      (keymap-set map "s-<return>" #'t/vterm-project)))
  :config
  (setq vterm-shell (or (executable-find "zsh") "/bin/zsh" "/bin/bash"))
  (defun t-vterm-ctrl-d ()
    (interactive)
    (if (and (vterm--at-prompt-p)
             (= (point) (point-max)))
        (if (window-live-p (selected-window))
            (kill-buffer-and-window)
          (kill-buffer))
      (vterm-send-key "d" nil nil t)))
  (defun t-vterm-copy-mode-insert ()
    "Pressing i quits copy mode and goes to prompt."
    (interactive)
    (vterm-copy-mode -1)
    (vterm-reset-cursor-point)
    (evil-insert-state))
  ;; leader
  (keymap-set vterm-copy-mode-map "i" #'t-vterm-copy-mode-insert)
  (after! evil
    (evil-define-key 'insert vterm-mode-map (kbd "C-d") #'t-vterm-ctrl-d)
    ;; exit from e.g. fzf without going to normal mode, like esc
    (evil-define-key 'insert vterm-mode-map (kbd "M-<escape>") #'vterm-send-escape)
    ;; send scrolls through to terminal apps
    (evil-define-key 'insert vterm-mode-map (kbd "<wheel-up>") (cmd! (vterm-send-key "<prior>" nil nil nil)))
    (evil-define-key 'insert vterm-mode-map (kbd "<wheel-down>") (cmd! (vterm-send-key "<next>" nil nil nil)))
    (evil-define-key 'insert vterm-mode-map (kbd "S-<up>") (cmd! (vterm-send-key "<prior>" nil nil nil)))
    (evil-define-key 'insert vterm-mode-map (kbd "S-<down>") (cmd! (vterm-send-key "<next>" nil nil nil)))
    (evil-define-key 'insert vterm-mode-map (kbd "C-x")    (cmd! (vterm-send-key "<x>" nil nil t)))
    ;; send binds to tmux
    (evil-define-key 'insert vterm-mode-map (kbd "C-M-<up>")    (cmd! (vterm-send-key "<up>" nil t t)))
    (evil-define-key 'insert vterm-mode-map (kbd "C-M-<right>") (cmd! (vterm-send-key "<right>" nil t t)))
    (evil-define-key 'insert vterm-mode-map (kbd "C-M-<down>")  (cmd! (vterm-send-key "<down>" nil t t)))
    (evil-define-key 'insert vterm-mode-map (kbd "C-M-<left>")  (cmd! (vterm-send-key "<left>" nil t t)))))

;;; vterm: dired, magit etc follows terminal dir
(after! vterm
  ;; https://github.com/akermu/emacs-libvterm#how-can-i-get-the-directory-tracking-in-a-more-understandable-way
  ;; see dotfiles/source/functions
  (add-to-list
   'vterm-eval-cmds
   '("update-pwd" (lambda (path) (setq default-directory path))))

  (add-to-list
   'vterm-eval-cmds
   '("magit-diff" (lambda (path)
                    (let ((default-directory path))
                      (call-interactively' magit-diff)))))

  (add-to-list
   'vterm-eval-cmds
   '("magit-log" (lambda (path)
                   (let ((default-directory path))
                     (call-interactively' magit-log)))))

  (add-to-list
   'vterm-eval-cmds
   '("magit-status" (lambda (path)
                      (let ((default-directory path))
                        (call-interactively' magit-status))))))

;;; agent-shell
(t-package agent-shell gh "xenodium/agent-shell" "66c9c7e" nil
  :deps ((acp gh "xenodium/acp.el" "3ddfa90")
	       (shell-maker gh "xenodium/shell-maker" "55c383c"))
  ;; :hook ((agent-shell-mode-hook . olivetti-mode))
  :commands (agent-shell)
  :init
  (after! agent-shell
    (setq agent-shell-openai-authentication
	        (agent-shell-openai-make-authentication
	         :codex-api-key
	         (lambda ()
	           (t/read-first-secret :host "api.openai.com")))))
  (setq agent-shell-header-style 'text
	      agent-shell-session-strategy 'prompt
	      agent-shell-screenshot-command (if is-mac nil '("grimshot" "save" "area")))
  (defun t-shell-maker-input-empty-p ()
    "Return non-nil when pending comint input is empty."
    (if-let ((proc (get-buffer-process (current-buffer))))
	      (let ((input (buffer-substring-no-properties
		                  (marker-position (process-mark proc))
		                  (point-max))))
	        (string-empty-p (string-trim input)))
      t))
  (defun t-shell-maker-ctrl-d ()
    (interactive)
    (if (and (eobp)
	           (or (not (fboundp 'shell-maker-point-at-last-prompt-p))
		             (shell-maker-point-at-last-prompt-p))
	           (t-shell-maker-input-empty-p))
	      (if (window-live-p (selected-window))
	          (kill-buffer-and-window)
	        (kill-buffer))
      (if (fboundp 'comint-delchar-or-maybe-eof)
	        (comint-delchar-or-maybe-eof 1)
	      (delete-char 1))))
  (defun t/agent-shell--recenter (&optional &rest _)
    "Recenter comint buffers to a fixed offset after submit."
    (when (derived-mode-p 'comint-mode)
      (when-let ((win (get-buffer-window (current-buffer) t)))
        (with-selected-window win
          (recenter-top-bottom 5)))))
  (advice-add 'shell-maker-submit :after #'t/agent-shell--recenter)
  (advice-add 'agent-shell--start :filter-return
              (defun t/agent-shell--after-start (shell-buffer)
                (with-current-buffer shell-buffer
                  (agent-shell-subscribe-to
                   :shell-buffer shell-buffer
                   :event 'prompt-ready
                   :on-event 't/agent-shell--recenter))
                shell-buffer))
  (keymap-set t-leader-map "a a" #'agent-shell)
  (keymap-set t-leader-map "a i" #'agent-shell)
  (keymap-set t-leader-map "a c" #'agent-shell)
  (after! evil
    (evil-define-key 'insert agent-shell-mode-map (kbd "C-k") #'kill-line)
    (evil-define-key 'insert agent-shell-mode-map (kbd "C-d") #'t-shell-maker-ctrl-d)))

;;; chatgpt-shell
(t-package chatgpt-shell gh "xenodium/chatgpt-shell" "cbad6ff" nil
  :deps ((shell-maker gh "xenodium/shell-maker" "55c383c")
	       (transient gh "magit/transient" "0cacc84"))
  ;; :hook ((chatgpt-shell-mode-hook . olivetti-mode))
  :commands (chatgpt-shell chatgpt-shell-prompt-compose)
  :init
  (add-hook 'chatgpt-shell-mode-hook
	          (defun t/gpt-shell-hook ()
	            (setq chatgpt-shell-system-prompt "KEEP IT BRIEF, DONT MAKE STUFF UP, NO LISTS, SINGLE EXAMPLES ONLY")))
  (setq shell-maker-root-path t-state-dir
        chatgpt-shell-model-version "gpt-5.2"
        chatgpt-shell-anthropic-key
	      (lambda ()
	        (t/read-first-secret :host "anthropic.com"))
	      chatgpt-shell-openai-key
	      (lambda ()
	        (t/read-first-secret :host "api.openai.com")))
  (defun t/chatgpt-shell (beg end)
    "Pop open an org mode buffer with the selection region and an optional prompt
  prepended."
    (interactive (list (and (mark t) (region-beginning))
		                   (and (mark t) (region-end))))
    (let ((reg (when (region-active-p)
		             (buffer-substring beg end)))
	        (major-mode-name (symbol-name major-mode)))
      (if (or (t/prefix-arg-universal?))
	        (chatgpt-shell-prompt-compose nil)
	      (chatgpt-shell))
      (comint-next-prompt 1)
      (run-with-timer "1sec" nil
		                  (lambda (reg)
			                  (save-excursion (when reg (insert "\n\n" reg))))
		                  reg)))
  (after! evil
    (evil-define-key 'insert chatgpt-shell-mode-map (kbd "C-d") #'t-shell-maker-ctrl-d))
  (keymap-set t-leader-map "a s" #'t/chatgpt-shell))

;;; comint
(after! comint
  (keymap-set comint-mode-map "C-a" #'comint-bol)
  (after! evil
    (evil-define-key 'insert comint-mode-map (kbd "C-a") #'comint-bol)))

;;; ripgrep
(setq xref-search-program 'ripgrep)

;;; corfu
(t-package corfu gh "minad/corfu" "5869254" nil
  :init
  (when (require 'corfu-echo) (corfu-echo-mode))
  (when (require 'corfu-info))
  (when (require 'corfu-popupinfo) (corfu-popupinfo-mode))
  (when (require 'corfu-auto))
  (setq corfu-auto nil
	      corfu-auto-delay 0.2
	      corfu-auto-trigger "-" ;; Custom trigger characters
	      corfu-quit-no-match 'separator)
  :config
  (global-corfu-mode)
  (defun corfu-move-to-minibuffer ()
    "Moves completion suggestions over to consult."
    (interactive)
    (pcase completion-in-region--data
      (`(,beg ,end ,table ,pred ,extras)
       (let ((completion-extra-properties extras)
	           completion-cycle-threshold completion-cycling)
	       (consult-completion-in-region beg end table pred)))))
  (keymap-set corfu-map "M-m" #'corfu-move-to-minibuffer)
  (add-to-list 'corfu-continue-commands #'corfu-move-to-minibuffer)
  (keymap-set corfu-map "TAB" 'corfu-move-to-minibuffer)
  (keymap-set corfu-map "<tab>" 'corfu-move-to-minibuffer)
  (keymap-set corfu-map "M-i" 'corfu-info-location)
  (keymap-set corfu-map "C-k" 'kill-line)
  (keymap-set corfu-map "C-h" 'corfu-info-documentation)
  )

;;; vertico
(t-package vertico gh "minad/vertico" "8581ed1" nil
  :custom
  ;; (vertico-scroll-margin 0) ;; Different scroll margin
  ;; (vertico-count 20) ;; Show more candidates
  ;; (vertico-resize t) ;; Grow and shrink the Vertico minibuffer
  (vertico-cycle t) ;; Enable cycling for `vertico-next/previous'
  :init
  (when after-init-time
    (vertico-mode))
  :hook (after-init . vertico-mode)
  :config
  (when (require 'vertico-sort nil t)
    (setq vertico-sort-function #'vertico-sort-history-alpha))
  (keymap-set vertico-map "M-?" #'minibuffer-completion-help)
  (keymap-set vertico-map "M-<return>" #'vertico-exit-input)
  (keymap-set vertico-map "M-TAB" #'minibuffer-complete)
  ;; evil binds C-k to `kill-line' in insert state, which wins over
  ;; `vertico-map', so bind through evil to navigate with C-j/C-k too
  (after! evil
    (evil-define-key '(insert normal) vertico-map
      (kbd "C-j") #'vertico-next
      (kbd "C-k") #'vertico-previous))

  ;; flash the selected candidate when moving wraps around an end of the
  ;; list, so going through a long one, one by one, shows where it starts
  ;; over - the candidates are overlay text, out of reach of pulsar, so
  ;; the face of the selected one is remapped for a moment instead
  (defvar t--vertico-flash nil
    "Buffer, face remapping cookie and timer of a running flash.")
  (defun t/vertico-flash-stop ()
    "Stop the running flash of the selected candidate."
    (pcase-let ((`(,buffer ,cookie ,timer) t--vertico-flash))
      (setq t--vertico-flash nil)
      (when timer (cancel-timer timer))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer (face-remap-remove-relative cookie)))))
  (defun t/vertico-flash ()
    "Flash the selected candidate in the color of pulsar."
    (t/vertico-flash-stop)
    (setq t--vertico-flash
          (list (current-buffer)
                (face-remap-add-relative 'vertico-current
                                         :background (plist-get t-colors :head))
                (run-at-time 0.3 nil #'t/vertico-flash-stop))))
  (define-advice vertico-next (:around (fn &optional n) t-flash-on-wrap)
    ;; `vertico-previous' moves by calling this with a negative N
    (let ((before vertico--index))
      (funcall fn n)
      (when (and (> vertico--total 1) (>= before 0)
                 (if (< (or n 1) 0)
                     (> vertico--index before)
                   (< vertico--index before)))
        (t/vertico-flash))))
  (keymap-set global-map "C-<SPC>" #'completion-at-point)
  (keymap-set global-map "C-<tab>" #'completion-at-point)
  (keymap-set global-map "C-TAB" #'completion-at-point)
  (keymap-set global-map "C-," #'embark-act))

;;; minibuffer history vertico
(use-package savehist
  :init
  (setq savehist-file (expand-file-name "history" t-state-dir))
  ;; Persist minibuffer history for Vertico and other completions.
  (savehist-mode)
  ;; also persist the kill ring so clipboard history survives Emacs restarts.
  (setq savehist-additional-variables '(kill-ring search-ring regexp-search-ring)))

;;; window undo redo
(use-package winner
  :hook ((after-init . winner-mode))
  :init
  (keymap-set t-leader-map "w u" #'winner-undo)
  (keymap-set t-leader-map "w r" #'winner-redo))


(setq-default truncate-lines t
              ;;truncate-partial-width-windows nil
              )

;; Pay for wrap prefixes only in buffers that actually soft-wrap.
(add-hook 'visual-line-mode-hook
          (defun t/visual-wrap-with-visual-line ()
            (visual-wrap-prefix-mode (if visual-line-mode 1 -1))))
;;; emacs
(use-package emacs
  :hook (
         (after-init . t/exec-path-from-shell)
         ;; enable arrow at end of line when wrapping
	       ;; (after-init . global-visual-line-mode)
	       ;; indent soft wraps -- enabled per-buffer from `visual-line-mode'
	       ;; below, not globally: it registers a `jit-lock' function that runs
	       ;; on every edit, costing ~100ms/edit even though `truncate-lines'
	       ;; is t by default and nothing ever wraps.
         ;; open .gz files automatically
         (after-init . auto-compression-mode)
	       ;; always revert
	       (after-init . global-auto-revert-mode))
  :init
  (setq-default fill-column 90 ;; prevents breaks of 89 filled paragraphs
                indent-tabs-mode nil
                tab-width 2
                standard-indent 2
                word-wrap t)
  (setq c-basic-offset 2
        js-indent-level 2
        typescript-indent-level 2
        python-indent-offset 2
        rust-indent-offset 2
        sh-basic-offset 2
        css-indent-offset 2
        web-mode-markup-indent-offset 2
        web-mode-code-indent-offset 2
        web-mode-css-indent-offset 2
        yaml-indent-offset 2)
  (add-hook 'after-init-hook (cmd! (menu-bar-mode -1)))
  (add-hook 'after-init-hook (cmd! (tool-bar-mode -1)))
  (keymap-set global-map "C-M-<left>" 'tab-bar-switch-to-prev-tab)
  (keymap-set global-map "C-M-<right>" 'tab-bar-switch-to-next-tab)
  (keymap-set t-leader-map "t b b" #'tab-bar-mode)
  (keymap-set t-leader-map "t b w" #'tab-bar-close-tab)
  (keymap-set t-leader-map "t b t" #'tab-bar-new-tab)
  (keymap-set t-leader-map "t b n" #'tab-bar-switch-to-next-tab)
  (keymap-set t-leader-map "t b p" #'tab-bar-switch-to-prev-tab)
  (keymap-set t-leader-map "t b r" #'tab-bar-rename-tab)
  :custom
  ;; vertico shows context menu in `vertico-multiform-mode'
  (context-menu-mode t)
  ;; enable indentation+completion using the tab key.
  ;; (`completion-at-point' is often bound to M-TAB.)
  ;; twice TAB opens minibuffer
  (tab-always-indent 'complete)
  ;; opening minibuffers from inside existing minibuffers.
  (enable-recursive-minibuffers t)
  ;; hide commands in M-x which do not work in the current mode.
  (read-extended-command-predicate #'command-completion-default-include-p)
  ;; do not allow the cursor in the minibuffer prompt
  ;;(minibuffer-prompt-properties '(read-only t cursor-intangible t face minibuffer-prompt))
  )

;;; orderless
(t-package orderless gh "oantolin/orderless" "51f677f" nil
  :custom
  ;; Configure a custom style dispatcher (see the Consult wiki)
  ;; (orderless-style-dispatchers '(+orderless-consult-dispatch orderless-affix-dispatch))
  (orderless-component-separator #'orderless-escapable-split-on-space)
  ;; Orderless matches space-separated components in any order; basic is a fallback.
  (completion-styles '(orderless basic))
  ;; Files use partial completion (path segments) instead of orderless.
  (completion-category-overrides '((file (styles partial-completion))))
  (completion-category-defaults nil) ;; Disable defaults, use our settings
  (completion-pcm-leading-wildcard t)
  (progn
    (setq orderless-matching-styles
	        '(orderless-literal     ;; default exact substring match
	          ;; orderless-initialism
	          ;; orderless-regexp
	          ;; orderless-flex
	          ))

    (setq orderless-style-dispatchers
          '(initialism-dispatcher ;; suffix search with ,
            flex-dispatcher       ;; suffix search with .
            regexp-dispatcher     ;; suffix search with ~
            or-regexp             ;; regex search with foo|bar
            ))

    (defun regexp-dispatcher (pattern _index _total)
      "Matches regexp."
      (when (string-suffix-p "~" pattern)
	      `(orderless-regexp . ,(substring pattern 0 -1))))

    (defun flex-dispatcher (pattern _index _total)
      "Matches using any group in any order."
      (when (string-suffix-p "." pattern)
	      `(orderless-flex . ,(substring pattern 0 -1))))

    (defun or-regexp (pattern index _total)
      "foo|bar"
      (cond
       ((string-suffix-p "|" pattern)
	      `(orderless-regexp . ,(concat "\\(" (concat (s-replace "|" "\\|" (substring pattern 0 -1)) "\\)"))))
       ((string-match-p "|" pattern)
	      `(orderless-regexp . ,(concat "\\(" (concat (s-replace "|" "\\|" pattern) "\\)"))))))

    (defun literal-dispatcher (pattern _index _total)
      "Literal style dispatcher using the equals sign as a suffix."
      (when (string-suffix-p "=" pattern)
	      `(orderless-literal . ,(substring pattern 0 -1))))

    ;;;###autoload
    (defun initialism-dispatcher (pattern _index _total)
      "Matches leading on words in order
E.g.
#fun#gjp, ha,
(defun t/js2-get-json-path (&optional hardcoded-array-index))
 ^^^^^       ^   ^    ^               ^         ^
#fun#gjp, hi,
Would not match the above as no leading words start h then another word starting with i
"
      (when (string-suffix-p "," pattern)
	      `(orderless-strict-initialism . ,(substring pattern 0 -1))))

    (defun orderless-strict-initialism (component)
      "Match a COMPONENT as a strict initialism, optionally ANCHORED.
The characters in COMPONENT must occur in the candidate in that
order at the beginning of subsequent words comprised of letters.
Only non-letters can be in between the words that start with the
initials.

If ANCHORED is `start' require that the first initial appear in
the first word of the candidate.  If ANCHORED is `both' require
that the first and last initials appear in the first and last
words of the candidate, respectively."
      (orderless--separated-by
          '(seq (zero-or-more alpha) word-end (zero-or-more (not alpha)))
	      (cl-loop for char across component collect `(seq word-start ,char)))))
  )

;;; consult
(defvar t-consult-preview 'top
  "Where the line a consult preview jumps to ends up in its window.
`center' puts it in the middle of the window, `top' at the top.")

(t-package consult gh "minad/consult" "1b217ca" nil
  :commands (consult-buffer
	           consult-line
	           consult-line-multi
	           consult-ripgrep
	           consult-git-grep
	           consult-grep
	           consult-find
	           consult-fd
	           consult-man
	           consult-completion-in-region
	           consult-org-agenda
	           consult-org-heading
	           consult-bookmark
	           consult-info
	           consult-imenu
	           consult-buffer-other-window)
  :config
  (after! consult
    (require 'consult-org)
    (require 'consult-info)
    (require 'consult-imenu)

    (defun t/consult-preview-recenter ()
      "Scroll to put the line consult jumped to where `t-consult-preview' asks."
      (recenter (and (eq t-consult-preview 'top) 10)))

    ;; consult calls `recenter' after every jump and preview, this keeps
    ;; the call and lets `t-consult-preview' say where the line lands -
    ;; the side by side view of consult-hunks runs the hook as well, so
    ;; both of its windows scroll the same way
    (setq consult-after-jump-hook (list #'t/consult-preview-recenter))))

;;; consult-lines, complete the current line by lines in the project
(add-to-list 'load-path (expand-file-name "site-lisp/consult-lines" user-emacs-directory))
(autoload 'consult-lines "consult-lines" "Complete the current line by lines found in the project." t)
(keymap-set t-leader-map "c l" #'consult-lines)

;;; consult-hunks, browse, stage, unstage and kill git hunks
(add-to-list 'load-path (expand-file-name "site-lisp/consult-hunks" user-emacs-directory))
(autoload 'consult-hunks "consult-hunks" "Browse the unstaged hunks of the project." t)
(autoload 'consult-hunks-current-buffer "consult-hunks" "Browse the unstaged hunks of the current buffer." t)
(autoload 'consult-hunks-staged "consult-hunks" "Browse the staged hunks of the project." t)
(autoload 'consult-hunks-staged-current-buffer "consult-hunks" "Browse the staged hunks of the current buffer." t)
(autoload 'consult-hunks-in-commit "consult-hunks" "Browse the hunks of a commit." t)

;;; git-repos, status of the git repositories in a directory
(add-to-list 'load-path (expand-file-name "site-lisp/git-repos" user-emacs-directory))
(autoload 'git-repos-status "git-repos" "List the status of the git repositories in a directory." t)
(keymap-set t-leader-g-map "R" #'git-repos-status)

;;; nxml-eldoc, show the path to the xml element at point in eldoc
(add-to-list 'load-path (expand-file-name "site-lisp/nxml-eldoc" user-emacs-directory))
(autoload 'nxml-eldoc-mode "nxml-eldoc" "Show the path to the XML element point is in in the eldoc echo area." t)
(autoload 'nxml-eldoc-path "nxml-eldoc" "Show the path to the XML element point is in, and copy it." t)
(add-hook 'nxml-mode-hook #'nxml-eldoc-mode)

;;; json-path-eldoc, show the path to the json value at point in eldoc
(add-to-list 'load-path (expand-file-name "site-lisp/json-path-eldoc" user-emacs-directory))
(autoload 'json-path-eldoc-mode "json-path-eldoc" "Show the path to the JSON value point is in in the eldoc echo area." t)
(autoload 'json-path-eldoc-path "json-path-eldoc" "Show the path to the JSON value point is in, and copy it." t)
(add-hook 'json-ts-mode-hook #'json-path-eldoc-mode)

;;; marginalia
(t-package marginalia gh "minad/marginalia" "c5d0139" nil
  :config
  (marginalia-mode 1))

;;; embark
(t-package embark gh "oantolin/embark" "87e5382" nil
  :commands (embark-act)
  :deps ((compat gh "emacs-compat/compat" "3e24d97"))
  :init
  (progn
    ;; recenter after skipping with gj in embark export
    (setq next-error-recenter 6)))

;;; wgrep
(t-package wgrep gh "mhayashi1120/Emacs-wgrep" "49f09ab" nil)
(evil-define-key 'normal grep-mode-map (kbd "gj") #'next-error-no-select)
(evil-define-key 'normal grep-mode-map (kbd "gk") #'previous-error-no-select)

;;; pulsar
(t-package pulsar gh "protesilaos/pulsar" "b82c595" nil
  :commands (pulsar-pulse-line pulsar-pulse-region)
  :init
  (defun t/pulsar-pulse-after (&rest fns)
    (dolist (fn fns) (advice-add fn :after (lambda (&rest _args) (pulsar-pulse-line)))))
  (t/pulsar-pulse-after 'comint-next-prompt 'comint-previous-prompt)
  (after! evil
    (t/pulsar-pulse-after 'evil-window-right 'evil-window-bottom 'evil-window-left 'evil-window-up))
  (after! avy
    (t/pulsar-pulse-after 'avy-goto-line 'avy-goto-char-2 'avy-goto-word-or-subword-1 'avy-move-line))
  :config
  (set-face-attribute 'pulsar-generic nil :background (plist-get t-colors :head))
  (setq pulsar-pulse-on-window-change t)
  (pulsar-global-mode 1))

;; pulse with uniform colors
(with-eval-after-load 'pulse
  (set-face-attribute 'pulse-highlight-start-face nil :background (plist-get t-colors :head))
  (set-face-attribute 'pulse-highlight-face nil :background (plist-get t-colors :head)))
(set-face-attribute 'next-error nil :background (plist-get t-colors :head))

;;; smooth scroll, even over images
(t-package ultra-scroll gh "jdtsmith/ultra-scroll" "8aa8e74" nil
  :config
  (ultra-scroll-mode 1))

;;; spacious-padding
(t-package spacious-padding gh "protesilaos/spacious-padding" "03d4758" nil
  :config
  (setq spacious-padding-widths
        '( :internal-border-width 16
           :header-line-width 4
           :mode-line-width 6
           :right-divider-width 30
           :scroll-bar-width 8
           :fringe-width 8))
  ;; (spacious-padding-modify-frame-parameters)
  :hook (after-init . spacious-padding-mode))

(defun t/spacious-padding-restore-header-line (&rest _)
  "Re-apply nano face styling after spacious-padding resets it."
  (interactive)
  (let* ((bg (face-background 'nano-default))
         (ml-width (or (plist-get spacious-padding-widths :mode-line-width) 6)))
    ;; spacious-padding styles `header-line-inactive' on its own, deriving
    ;; its box color from `shadow' instead of matching the background like
    ;; `header-line' — without this it leaves a visible box around every
    ;; non-selected window.
    (dolist (face '(header-line header-line-active header-line-inactive))
      (when (facep face)
        (set-face-attribute face nil
                            :box `(:line-width ,ml-width :color ,bg :style nil)
                            :inherit 'nano-subtle)))
    ;; `nano-install-theme' gives the mode line an explicit background, which
    ;; wins over `:inherit nano-subtle' — clear it so the subtle background
    ;; shows, and color the box to match so the padding is part of the bar.
    (let ((subtle (or (face-background 'nano-subtle nil t) bg)))
      (dolist (face '(mode-line mode-line-active mode-line-inactive))
        (when (facep face)
          (set-face-attribute face nil
                              :background 'unspecified
                              :inherit 'nano-subtle
                              :box `(:line-width ,ml-width :color ,subtle :style nil)))))
    (set-fringe-bitmap-face 'left-curly-arrow  'nano-truncation)
    (set-fringe-bitmap-face 'right-curly-arrow 'nano-truncation)))

;; nano-install-theme doesn't call enable-theme, so spacious-padding's
;; enable-theme-functions hook never fires on theme rotation.
(advice-add 'nano-install-theme :after #'spacious-padding-set-faces)
(advice-add 'spacious-padding-set-faces :after #'t/spacious-padding-restore-header-line)
(advice-add 'nano-install-theme :after #'t/refresh-vterm-bgs)

;;; git gutter
(t-package diff-hl gh "dgutov/diff-hl" "3d9552c" nil
  :deps ((cl-lib sav "emacs/elpa.git" "826eda9"))
  :init
  (setq diff-hl-show-staged-changes nil)
  :config
  (autoload 'diff-hl-show-hunk "diff-hl-show-hunk" nil t)
  (autoload 'diff-hl-show-hunk-next "diff-hl-show-hunk" nil t)
  (autoload 'diff-hl-show-hunk-previous "diff-hl-show-hunk" nil t)
  (global-diff-hl-mode))

;;; emojis :rocket:
(t-package emojify gh "iqbalansari/emacs-emojify" "1b72641" nil
  :commands (global-emojify-mode emojify-insert-emoji)
  :deps ((dash gh "magnars/dash.el" "d746dd9")
         (ht gh "Wilfred/ht.el" "1c49aad")))

;;; apps
(keymap-set t-leader-map "o c" #'calendar)
(keymap-set t-leader-map "o a a" #'org-agenda)
(keymap-set t-leader-map "o w" #'eww)
(keymap-set t-leader-map "o o" (cmd! (let ((default-directory (t/org-file)))
				                               (call-interactively 'find-file))))
(keymap-set t-leader-map "o h" #'hnreader-news)
(keymap-set t-leader-map "r r" 't/read)

;;; hackernews
(t-package hnreader gh "thanhvg/emacs-hnreader" "3a1ad5f" nil
  :deps ((request gh "tkf/emacs-request" "c22e3c2")
         (promise gh "chuntaro/emacs-promise" "cec51fe"))
  :commands (hnreader-news)
  :config
  (defun t/hn-hl-quotes (&optional &rest args)
    "Highlight from a line starting with \">\"up to the next blank line."
    (interactive)
    (unless (derived-mode-p 'org-mode) (user-error "Not in org-mode"))
    (setq-local font-lock-multiline t)
    (font-lock-add-keywords
     nil
     `(((lambda (limit)
          (when (re-search-forward "^>" limit t)
            (let* ((beg (match-beginning 0))
                   (end (or (save-excursion
                              (goto-char beg)
                              (when (re-search-forward "\n[ \t]*\n" nil t)
                                (match-beginning 0)))
                            (point-max))))
              (set-match-data (list beg end))
              (put-text-property beg end 'font-lock-multiline t)
              (goto-char end)
              t)))
        0 (if (facep 'nano-salient) 'nano-salient 'shadow) prepend))
     'append)
    (font-lock-flush))
  (advice-add 'hnreader--print-comments :after (defun t/hn-hl-quotes-later (&optional &rest args)
                                                 (run-at-time "5 sec" nil 't/hn-hl-quotes))))

;;; eww browser
(use-package eww
  :config
  (after! evil
    (t/bind-leader-maps eww-mode-map))
  (keymap-set eww-mode-map "<triple-wheel-left>" 'eww-back-url)
  (keymap-set eww-mode-map "<triple-wheel-right>" 'eww-forward-url)
  (keymap-set eww-mode-map "<mouse-8>" 'eww-back-url)
  (keymap-set eww-mode-map "<mouse-9>" 'eww-forward-url)
  (add-hook 'eww-after-render-hook (cmd! (call-interactively 'eww-readable)))
  ;; (add-hook 'eww-after-render-hook 'olivetti-mode)
  (remove-hook 'eww-after-render-hook 'olivetti-mode)
  )

;;; eglot
(use-package eglot)

;; default read buffer is 64KB; LSP servers routinely send multi-MB responses.
(setq read-process-output-max (* 4 1024 1024))

(after! eglot
  (setq eglot-connect-timeout (* 60 20)
        ;; don't block while waiting, defaults to 3
        eglot-sync-connect nil)
  ;; defined before use in cl-typep below, which is inlined at compile time
  (defclass eglot-deno (eglot-lsp-server) () :documentation "A custom class for deno lsp.")
  ;; typescript-language-server (unlike deno, see below) reads tsserver's
  ;; native flat preference names for inlay hints, not vscode's nested ones.
  ;; eglot-workspace-configuration is defvar-local, so it must be set with
  ;; setq-default here or it only becomes buffer-local in whatever buffer
  ;; happens to be current while init.el loads.
  (setq-default eglot-workspace-configuration
                (lambda (server)
                  (unless (cl-typep server 'eglot-deno)
                    (let ((inlay-hints '(:includeInlayParameterNameHints "all"
                                                                         :includeInlayParameterNameHintsWhenArgumentMatchesName :json-false
                                                                         :includeInlayFunctionParameterTypeHints t
                                                                         :includeInlayVariableTypeHints t
                                                                         :includeInlayVariableTypeHintsWhenTypeMatchesName :json-false
                                                                         :includeInlayPropertyDeclarationTypeHints t
                                                                         :includeInlayFunctionLikeReturnTypeHints t
                                                                         :includeInlayEnumMemberValueHints t)))
                      (list :typescript (list :inlayHints inlay-hints)
                            :javascript (list :inlayHints inlay-hints)))))))

;;; apheleia
(t-package apheleia gh "radian-software/apheleia" "d97806b" nil
  :config
  (apheleia-global-mode +1))

;;; org
(use-package org
  :hook ((org-mode . org-indent-mode)
         ;; (org-mode . olivetti-mode)
         )
  :init
  (defun t/org-file (&optional file)
    (concat (expand-file-name (or (and (boundp 't-org-file-path) t-org-file-path) "~/Dropbox/org")) "/" file))
  (add-hook 'org-mode-hook (defun t/load-babel-extensions ()
                             (unless (featurep 'ob-dot) (require 'ob-dot))))
  (setq org-directory (t/org-file)
	      org-agenda-files (list org-directory)
	      org-agenda-file-regexp "\\`[^.].*\\.org\\(\\.gpg\\)?\\'"
	      org-archive-location "%s_archive.gpg::" ; so files are encrypted automatically
	      org-attach-directory (t/org-file "attachments/")
        org-tags-column -55
	      org-id-method 'ts               ; 'uuid is default
	      org-special-ctrl-k t            ; don't clear tags, etc
	      org-special-ctrl-a/e t          ; don't move past ellipsis on c-e
	      org-log-done 'time              ; log when todos are completed
	      org-log-redeadline 'time        ; log when deadline changes
	      org-log-reschedule 'time        ; log when schedule changes
	      org-reverse-note-order t        ; newest notes first
        org-todo-keywords '((sequence "TODO(t)" "STARTED(s)" "NEXT(n)" "|" "DONE(d)" "CANCELLED(c)"))
	      org-default-notes-file (t/org-file "tasks.org")
        org-capture-templates
        `(("t" "Task" entry (file+olp org-default-notes-file "tasks") "* TODO %? \n\n%i\n\n" :prepend t :empty-lines-after 1)
          ("d" "Da" entry (file+olp ,(t/org-file "da.org.gpg") "Tasks") "* TODO %? \n\n%i" :prepend t :empty-lines-after 1)
          ("b" "Bekk" entry (file+olp ,(t/org-file "bekk.org.gpg") "Tasks") "* TODO %? \n\n%i" :prepend t :empty-lines-after 1)
          ("f" "File/item (or elfeed)" entry (file+olp org-default-notes-file "Tasks") "* TODO %? %^G\n\n%i%a\n\n" :prepend t :empty-lines-after 1)
          ("l" "Link (eww, mu4e, etc)" entry (file+olp org-default-notes-file "Tasks") (function t/org-capture-link-template) :prepend t :empty-lines-after 1)
          ("c" "Chrome location" entry (file+olp org-default-notes-file "Tasks") (function t/org-capture-chrome-link-template) :prepend t :empty-lines-after 1)
          ("p" "Post" entry (file+olp "~/Code/posts/content-org/blog.org" "Drafts") (function org-hugo-new-subtree-post-capture-template))))
  ;; org refile shows all agenda files and full path in match
  (setq org-refile-targets '((org-agenda-files :maxlevel . 3))
        org-refile-use-outline-path 'file
        org-outline-path-complete-in-steps nil)
  (defun t/org-double-mouse-1 (event)
    "Toggle heading visibility when double-clicking an Org heading."
    (interactive "e")
    (mouse-set-point event)
    (when (org-at-heading-p)
      (org-cycle)))
  :config
  (keymap-set org-mode-map "<double-mouse-1>" #'t/org-double-mouse-1)
  (t/set-pairs 'org-mode '((?~ . ?~) (?= . ?=) (?` . ?') (?< . ?>) (?/ . ?/) (?« . ?») (?_ . ?_)))
  (after! evil
    (evil-define-key '(normal motion visual) org-mode-map (kbd (concat t-leader " m h")) #'org-toggle-heading)
    (evil-define-key '(normal motion visual) org-mode-map (kbd (concat t-leader " m t i")) #'org-toggle-inline-images)
    (evil-define-key '(normal motion visual) org-mode-map (kbd (concat t-leader " m i t")) #'org-toggle-inline-images)
    (evil-define-key '(normal motion visual) org-mode-map (kbd (concat t-leader " m c i")) #'org-clock-in)
    (evil-define-key '(normal motion visual) org-mode-map (kbd (concat t-leader " m c o")) #'org-clock-out)
    (evil-define-key '(normal motion visual) org-mode-map (kbd (concat t-leader " m l l")) #'org-insert-link)
    (evil-define-key '(normal motion visual) org-mode-map (kbd (concat t-leader " m l t")) #'org-toggle-link-display)
    (evil-define-key '(normal motion visual) org-mode-map (kbd (concat t-leader " n b")) #'org-narrow-to-block)
    (evil-define-key '(normal motion visual) org-mode-map (kbd (concat t-leader " n e")) #'org-narrow-to-element)
    (evil-define-key '(normal motion visual) org-mode-map (kbd (concat t-leader " n t")) #'org-narrow-to-subtree)
    (keymap-set org-mode-map "<double-mouse-1>" (defun t/org-double-click (e)
                                                  (interactive "e")
                                                  (mouse-set-point e)
                                                  (cond
                                                   ((org-at-item-checkbox-p) (org-toggle-checkbox))
                                                   ((org-at-heading-p) (org-cycle))
                                                   (t (org-open-at-point))))))
  (after! evil
    (evil-set-initial-state 'org-agenda-mode 'motion)
    ;; narrow
    (evil-define-key '(normal motion visual) org-mode-map (kbd "zn") #'org-narrow-to-subtree)
    (evil-define-key '(normal motion visual) org-mode-map (kbd "zN") #'widen)
    ;; in insert state, M-left/right move by word like elsewhere, not promote/demote
    (evil-define-key 'insert org-mode-map (kbd "M-<left>") #'backward-word)
    (evil-define-key 'insert org-mode-map (kbd "M-<right>") #'forward-word))
  (after! (evil org-agenda)
    (evil-define-key '(normal motion) org-agenda-keymap (kbd "RET") #'org-agenda-show)
    (evil-define-key '(normal motion) org-agenda-keymap (kbd "H") #'org-agenda-earlier)
    (evil-define-key '(normal motion) org-agenda-keymap (kbd "L") #'org-agenda-later)
    (evil-define-key '(normal motion) org-agenda-keymap (kbd "l") #'org-agenda-log-mode)
    (evil-define-key '(normal motion) org-agenda-keymap (kbd "d") #'org-agenda-day-view)
    (evil-define-key '(normal motion) org-agenda-keymap (kbd "w") #'org-agenda-week-view)
    (evil-define-key '(normal motion) org-agenda-keymap (kbd "y") #'org-agenda-year-view)
    (evil-define-key '(normal motion) org-agenda-keymap (kbd "m") #'org-agenda-month-view)
    (evil-define-key '(normal motion visual) org-agenda-keymap (kbd "r") #'org-agenda-redo)
    (evil-define-key '(normal motion visual) org-agenda-keymap (kbd "s-s") #'org-save-all-org-buffers))
  ;; colors and heights
  (defun t/set-org-faces ()
    (interactive)
    (set-face-attribute 'org-todo nil :foreground (plist-get t-colors :hl))
    (set-face-attribute 'org-document-title nil :foreground (plist-get t-colors :head))
    (set-face-attribute 'org-link nil :underline t)
    (set-face-attribute 'org-meta-line nil :inherit 'org-document-info-keyword)
    (dolist (face '((org-level-1 . 1.35)
                    (org-level-2 . 1.3)
                    (org-level-3 . 1.2)
                    (org-level-4 . 1.1)
                    (org-level-5 . 1.1)
                    (org-level-6 . 1.1)
                    (org-level-7 . 1.1)
                    (org-level-8 . 1.1)))
      (set-face-attribute (car face) nil :font t-font :weight 'bold :height (cdr face)))
    (set-face-attribute 'org-document-title nil :font t-font :weight 'bold :height 1.8)
    (let* ((bg (face-background 'default))
           (base (face-background 'nano-subtle))
           (dark-p (eq 'dark (frame-parameter nil 'background-mode)))
           (done-fg (if dark-p ;; see amount, below
                        (color-lighten-name base 0)
                      (color-darken-name base 0))))
      (set-face-attribute 'org-done nil :foreground done-fg :strike-through t)
      (set-face-attribute 'org-headline-done nil :foreground done-fg :strike-through t)
      (dolist (face '(org-hide org-indent))
        (when (facep face)
          (set-face-attribute face nil :foreground bg)))
      (cl-loop for face in '(org-level-1 org-level-2 org-level-3 org-level-4 org-level-5 org-level-6 org-level-7 org-level-8)
               for amount in '(50 42 34 26 18 14 10 8)
               do (set-face-attribute face nil
                                      :background bg
                                      :foreground (if dark-p
                                                      (color-lighten-name base amount)
                                                    (color-darken-name base amount))))))
  (t/set-org-faces)
  (add-hook 'after-load-theme-hook #'t/set-org-faces)
  (advice-add 'nano-install-theme :after #'t/set-org-faces)
  ;; templates
  (after! org
    (dolist (cell (list
                   (cons "ss" "src")
                   (cons "se" "src emacs-lisp")
                   (cons "sp" "src python")
                   (cons "sn" "src nix")
                   (cons "sj" "src javascript")
                   (cons "sh" "src sh")
                   (cons "d" "description")))
      (add-to-list 'org-structure-template-alist cell))))

;;; epa encrypt org - auth-source-forget-all-cached
(after! auth-source (setq auth-sources '("~/.authinfo.gpg")))
(after! epa
  (setq-default epa-file-encrypt-to '("torgeir@keybase.io"))
  ;; https://irreal.org/blog/?p=11827
  (fset 'epg-wait-for-status 'ignore))

;;; age, show what an agenix secret holds
(defvar t-age-identity nil
  "1password reference to the private key age decrypts with, op://vault/item/field.
Asked for on first use and kept for the session, so it stays out of here.")

(defun t/age-decrypt (file)
  "Decrypt the age FILE and show what it holds in a read-only buffer.
The private key is read by `op' and piped straight into age, so it never
touches the disk.  FILE is the visited file, the file at point in dired,
or asked for.  Quitting the buffer kills it."
  (interactive
   (list (or (and (derived-mode-p 'dired-mode) (dired-get-filename nil t))
             (and buffer-file-name (string-suffix-p ".age" buffer-file-name)
                  buffer-file-name)
             (read-file-name "Decrypt: " nil nil t nil
                             (lambda (f) (or (file-directory-p f)
                                             (string-suffix-p ".age" f)))))))
  (unless t-age-identity
    ;; a copied reference may come with quotes around it
    (setq t-age-identity (string-trim (read-string "1password reference to the age key (op://...): ")
                                      "[\"' \t\n]+" "[\"' \t\n]+")))
  (let ((buffer (get-buffer-create (format "*age %s*" (file-name-nondirectory file))))
        (stderr (make-temp-file "age-stderr"))
        (command (format "op read %s | %s -d -i - %s"
                         (shell-quote-argument t-age-identity)
                         (if (executable-find "age") "age" "nix run nixpkgs#age --")
                         (shell-quote-argument (expand-file-name file)))))
    (unwind-protect
        (with-current-buffer buffer
          (let ((inhibit-read-only t))
            (erase-buffer)
            (unless (zerop (call-process-shell-command command nil (list t stderr)))
              (kill-buffer)
              (user-error "age: %s" (string-trim (with-temp-buffer
                                                   (insert-file-contents stderr)
                                                   (buffer-string))))))
          (goto-char (point-min))
          ;; q kills the buffer instead of burying it, with the secret in it
          (view-mode-enter nil #'kill-buffer))
      (delete-file stderr))
    (pop-to-buffer buffer)))

;;; pomodoro
(t-package org-pomodoro gh "marcinkoziej/org-pomodoro" "3f5bcfb" nil
  :commands (org-pomodoro)
  :deps ((alert gh "jwiegley/alert" "31fc568")
         (cl-lib sav "emacs/elpa.git" "826eda9")))

;;; alerts
(t-package org-alert gh "spegoraro/org-alert" "0bc04ce" nil
  :commands (org-alert-enable org-alert-disable org-alert-deadlines)
  :deps ((alert gh "jwiegley/alert" "31fc568")
	       (cl-lib sav "emacs/elpa.git" "826eda9"))
  :init
  (setq alert-default-style (if is-mac 'osx-notifier 'libnotify))
  (setq org-alert-interval (* 5 60)
	      org-alert-notify-cutoff 5
	      org-alert-notify-after-event-cutoff 5
	      org-alert-time-match-string "\\(?:SCHEDULED\\|DEADLINE\\):.*?<.*?\\([0-9]\\{2\\}:[0-9]\\{2\\}\\).*>")
  :config
  (org-alert-enable))

;;; mail
(t-package notmuch gh "notmuch/notmuch" "f5e58cd" "emacs"
  :commands (notmuch)
  :init
  (after! notmuch
    (require 'notmuch-address)
    ;; address completion in common recipient headers
    (dolist (h '("To" "Cc" "Bcc"))
      (add-to-list 'message-completion-alist (cons h #'notmuch-address-expand-name)))
    ;; file outgoing mail
    (setq notmuch-fcc-dirs "sent +sent -inbox"))
  (setq notmuch-identities '(("Torgeir Thoresen <torgeir.thoresen@gmail.com>")))
  (setq notmuch-show-logo nil
	      notmuch-hello-auto-refresh t
	      notmuch-search-oldest-first nil
	      notmuch-show-empty-saved-searches t
	      notmuch-saved-searches
        `((:name "📥 inbox"
		             :query "tag:inbox"
		             :sort-order newest-first
		             :key ,(kbd "i"))
          (:name " inbox today"
		             :query "date:today"
		             :sort-order newest-first
		             :key ,(kbd "t"))
          (:name "✉️ all unread (inbox)"
		             :query "tag:unread and tag:inbox"
		             :sort-order newest-first
		             :key ,(kbd "u"))))
  (setq notmuch-archive-tags nil ; dont archive email
	      notmuch-show-text/html-blocked-images "." ; block everything
        notmuch-message-replied-tags '("+replied")
        notmuch-message-forwarded-tags '("+forwarded")
        notmuch-show-mark-read-tags '("-unread")
        notmuch-draft-tags '("+draft")
        notmuch-draft-folder "drafts"
        notmuch-draft-save-plaintext 'ask)
  ;; (add-hook 'notmuch-show-mode-hook 'olivetti-mode)
  (add-hook 'notmuch-show-mode-hook 't/read)
  ;; (add-hook 'notmuch-search-mode-hook 'olivetti-mode)
  (add-hook 'notmuch-search-mode-hook (cmd!
                                       (visual-line-mode -1)
                                       (setq-local truncate-lines t)))
  (keymap-set t-leader-map "o m" 'notmuch)
  (keymap-set t-leader-map "o M" (cmd! (notmuch) (t/fetch-mail))))

(setq user-full-name "Torgeir Thoresen"
      user-mail-address "torgeir.thoresen@gmail.com")

(setq sendmail-program (executable-find "msmtp")
      send-mail-function #'smtpmail-send-it
      message-sendmail-f-is-evil t
      message-send-mail-function #'message-send-mail-with-sendmail)

(defun t/fetch-mail ()
  (interactive)
  (epa-file-enable)
  (auth-source-forget-all-cached)
  (notmuch-poll))

(add-to-list
 'display-buffer-alist '("^\\*t-notmuch-out\\*$"
                         (display-buffer-no-window)
                         (allow-no-window . t)))

;;; rainbows
(defun t/rainbow ()
  (interactive)
  ;; Show paren match face
  (set-face-attribute 'show-paren-match nil :background 'unspecified :foreground "SpringGreen" :weight 'bold)
  ;; Rainbow delimiters faces
  (let ((colors '("DeepPink4" "DeepPink3" "DeepPink2" "DeepPink1"
		              "maroon4" "maroon3" "maroon2" "maroon1"
		              "VioletRed3"))
	      (face-fmt "rainbow-delimiters-depth-%d-face"))
    (dotimes (i (length colors))
      (set-face-attribute (intern (format face-fmt (1+ i))) nil :foreground (nth i colors) :overline nil :underline nil)))
  (set-face-attribute 'rainbow-delimiters-unmatched-face nil :foreground "Red" :bold t :overline nil :underline t)
  (set-face-attribute 'rainbow-delimiters-mismatched-face nil :foreground "Cyan" :bold t :overline nil :underline t))

(t-package rainbow-delimiters gh "Fanael/rainbow-delimiters" "f40ece5" nil
  :hook (;;(after-change-major-mode . rainbow-delimiters-mode)
	       (prog-mode . rainbow-delimiters-mode))
  :init
  (require 'rainbow-delimiters)
  :config
  (t/rainbow))

;;; transparency
(defun t/transparency (&optional v)
  "Sets the transparency of the frame window. 0=transparent/100=opaque."
  (interactive)
  (let* ((f (window-frame (selected-window)))
         (v (or (and (boundp 'v) v)
                (string-to-number
                 (read-string (format "Opacity is %s. Enter a value from 0 - 100, or press enter for 100: "
                                      (frame-parameter f 'alpha))
                              nil nil "100")))))
    (set-frame-parameter f 'alpha v)
    (message "Remember to run m-x redraw-display.")))

;;; org-clock-in/org-clock-out
(defun t/org-clock-start (&optional &rest args)
  (interactive)
  (when (not (featurep 'org-pomodoro))
    (require 'org-pomodoro))
  (org-todo "STARTED"))
(defun t/org-clock-stop (&optional &rest args)
  (interactive)
  (when (not (featurep 'org-pomodoro))
    (require 'org-pomodoro))
  (when (not (org-pomodoro-active-p))
    (org-clock-jump-to-current-clock)
    (org-todo)))
(advice-remove 'org-clock-in 't/org-clock-start)
(advice-remove 'org-clock-out 't/org-clock-stop)
(advice-add 'org-clock-in :after 't/org-clock-start)
(advice-add 'org-clock-out :after 't/org-clock-stop)

;;; org-mode copy markdown
(after! org
  (keymap-set org-mode-map "C-c m"
              (defun t/org-copy-to-markdown-clipboard ()
                "Export org region (or buffer) to Markdown and copy to clipboard.
With no active region, exports the whole buffer."
                (interactive)
                (require 'ox-md)
                (let* ((text (if (use-region-p)
                                 (buffer-substring-no-properties (region-beginning)
                                                                 (region-end))
                               (buffer-substring-no-properties (point-min) (point-max))))
                       (md (org-export-string-as text 'md t '(:with-toc nil
                                                                        :with-author nil
                                                                        :with-date nil
                                                                        :with-title nil))))
                  (kill-new md)
                  (message "Markdown copied (%d chars)" (length md))))))

;;; remaining tasks.org in the modeline
(defun t/tasks-left ()
  (interactive)
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line mouse-1] (cmd! (find-file org-default-notes-file)))
    (define-key map [header-line mouse-1] (cmd! (find-file org-default-notes-file)))
    (propertize
     (condition-case err
         (with-current-buffer "tasks.org"
           (let ((count 0))
             ;; for each heading
             (org-map-entries
              (lambda (&optional heading)
                (when (and (org-entry-is-todo-p)
                           (not (org-entry-is-done-p)))
                  (setq count (1+ count))))
              ;; all headlines
              t
              'file)
             ;; needs to be string
             (propertize (format "%s" count) 'face 'nano-salient)))
       (error "-"))
     'mouse-face 'mode-line-highlight
     'help-echo (concat "mouse-1: " org-default-notes-file)
     'local-map map)))

;;; evil: registers camelCase snake_case
(after! evil
  (evil-set-register ?c [?: ?s ?/ ?\\ ?\( ?\[ ?a ?- ?z ?0 ?- ?9 ?\] ?\\ ?\) ?\\ ?\( ?\[ ?A ?- ?Z ?0 ?- ?9 ?\] ?\\ ?\) ?/ ?\\ ?1 ?_ ?\\ ?l ?\\ ?2 ?/ ?g])
  (evil-set-register ?s [?: ?s ?/ ?\\ ?\( ?\[ ?a ?- ?z ?0 ?- ?9 ?\] ?\\ ?\) ?_ ?\\ ?\( ?\[ ?a ?- ?z ?0 ?- ?9 ?\] ?\\ ?\) ?/ ?\\ ?1 ?\\ ?u ?\\ ?2 ?/ ?g]))

;;; goto next error/flymake
(keymap-set t-leader-map "e l" #'flymake-show-buffer-diagnostics)
(keymap-set t-leader-map "e n" #'flymake-goto-next-error)
(keymap-set t-leader-map "e p" #'flymake-goto-prev-error)
(after! flymake
  (setq flymake-show-diagnostics-at-end-of-line t)
  (evil-define-key 'normal flymake-diagnostics-buffer-mode-map (kbd "gj") #'next-error-this-buffer-no-select)
  (evil-define-key 'normal flymake-diagnostics-buffer-mode-map (kbd "gk") #'previous-error-this-buffer-no-select))

;;; -- stuff not brought over --
;;; org mode + heading functions + eldoc ping

;;; snippets
(use-package abbrev
  :ensure nil
  :custom
  (save-abbrevs nil)
  :config
  (define-abbrev-table 'global-abbrev-table
	  '(("todo"  "TODO:")
	    ("fixme" "FIXME:")
	    ("note"  "NOTE:")
	    ("hack"  "HACK:")
      ("log" "console.log(@);" (lambda () (search-backward "@") (delete-char 1)))
      ("warn" "console.warn(@);" (lambda () (search-backward "@") (delete-char 1)))
      ("err" "console.err(@);" (lambda () (search-backward "@") (delete-char 1)))
      ("defun" "(defun @ () )" (lambda () (search-backward "@") (delete-char 1)))
      ("lambda" "(lambda (&optional @) )" (lambda () (search-backward "@") (delete-char 1)))
      ("fn" "function () { @ }" (lambda () (search-backward "@") (delete-char 1)))
      ))
  (keymap-set global-map "M-/" nil) ;; default dabbrev-expand
  (define-key global-map [remap indent-for-tab-command]
              (defun t/tab ()
                (interactive)
                (or (expand-abbrev)
                    (indent-for-tab-command)))))

;;; sudo edit
(defun t/sudo-edit (&optional arg)
  "Edit currently visited file as root."
  (interactive "P")
  (let ((fmt "/sudo:root@localhost:%s" ))
    (if (or arg (not buffer-file-name))
        (find-file (format fmt (read-file-name "Find file (as root): ")))
      (find-alternate-file (format fmt buffer-file-name)))))

;;; lang: prog
(add-hook 'prog-mode-hook 'editorconfig-mode)

;;; lang: elisp
(t/set-pairs 'emacs-lisp-mode '((?` . ?')))
(add-hook 'inferior-emacs-lisp-mode-hook 'enable-paredit-mode)
(add-hook 'emacs-lisp-mode-hook 'outline-minor-mode)

;;; lang: nix
(t-package nix-ts-mode gh "nix-community/nix-ts-mode" "09c8988" nil
  :mode (("\\.nix\\'" . nix-ts-mode)))

;;; lang: kotlin
;; https://gitlab.com/bricka/emacs-kotlin-ts-mode/-/commit/8b909743d2f6e72a8ad3b52e3a5ee412bf7cc4b2
(t-package kotlin-ts-mode gl "bricka/emacs-kotlin-ts-mode" "292c9a0" nil
  :mode (("\\.kts?\\'" . kotlin-ts-mode))
  :config
  (defun t/fix-kotlin-ts-null-literal ()
    "fix kotlin-ts-mode string/constant queries for tree-sitter-kotlin 0.24.6 node renames"
    ;; Grammar 0.24.6 renamed interpolation delimiter node types from named
    ;; (interpolation_{identifier,expression}_{start,end}) to anonymous ("$"/"${"/"}").
    ;; The string feature query errors on those missing types, killing all highlighting.
    (when (derived-mode-p 'kotlin-ts-mode)
      (setq-local kotlin-ts-mode--string-node-child-no-fontify
                  '("interpolated_expression" "interpolated_identifier" "$" "${" "}"))
      (let ((fixed-string
             (treesit-font-lock-rules
              :language 'kotlin
              :feature 'string
              '((character_literal) @font-lock-string-face
                (string_literal) @kotlin-ts-mode--fontify-string
                (string_literal ["$" "${" "}"] @font-lock-builtin-face))))
            (fixed-constant
             (treesit-font-lock-rules
              :language 'kotlin
              :feature 'constant
              :override t
              '(["null" (boolean_literal)] @font-lock-constant-face
                ((simple_identifier) @font-lock-constant-face
                 (:match "^[A-Z_][A-Z_0-9]*$" @font-lock-constant-face))))))
        (setq-local treesit-font-lock-settings
                    (mapcar (lambda (entry)
                              (cond
                               ((eq (nth 2 entry) 'string)   (car fixed-string))
                               ((eq (nth 2 entry) 'constant) (car fixed-constant))
                               (t entry)))
                            treesit-font-lock-settings))
        (treesit-font-lock-recompute-features))))
  (advice-add 'kotlin-ts-mode :after #'t/fix-kotlin-ts-null-literal))

;;; lang: markdown
(t-package markdown-mode gh "jrblevin/markdown-mode" "76cb4ff" nil
  :commands markdown-mode
  :mode (("\\.md\\'" . markdown-mode))
  :hook ((markdown-mode-hook . outline-minor-mode))
  :config (comment markdown-toggle-url-hiding))

;;; lang: xml
(use-package nxml-mode
  :mode "\\.xml\\'")

;;; lang: nginx
(t-package nginx-mode gh "ajc/nginx-mode" "c4ac5de" nil
  :mode (("\\.conf\\.template\\'" . nginx-mode)
         ("\\.conf\\'" . nginx-mode)))

;;; tree-sitter: setup
(use-package treesit
  :init
  (add-to-list
   'treesit-extra-load-path
   (expand-file-name "tree-sitter" (or (getenv "XDG_DATA_HOME")
                                       (expand-file-name "~/.local/share")))))

;;; tree-sitter: docker
(use-package dockerfile-ts-mode
  :mode ("\\Dockerfile\\'"
         "\\Containerfile\\'")
  :init
  (add-to-list 'major-mode-remap-alist '(dockerfile-mode . dockerfile-ts-mode)))

;;; tree-sitter: ts
(use-package typescript-ts-mode
  :mode ("\\.ts\\'"
         "\\.mts\\'")
  :init
  (progn
    (add-to-list 'major-mode-remap-alist '(typescript-mode . typescript-ts-mode))
    (after! evil
      (evil-define-key 'normal typescript-ts-map (kbd "M-RET") 'eglot-code-actions))))

;;; tree-sitter: tsx
(use-package tsx-ts-mode
  :mode "\\.tsx\\'"
  :init
  (progn
    (add-to-list 'major-mode-remap-alist '(js-jsx-mode . tsx-ts-mode))
    (after! evil
      (evil-define-key 'normal tsx-ts-mode-map (kbd "M-RET") 'eglot-code-actions))))

;;; tree-sitter: js
(use-package js-ts-mode
  :mode (("\\.js\\'" . js-ts-mode)
         ("\\.mjs\\'" . js-ts-mode)
         ("\\.jsx\\'" . tsx-ts-mode))
  :init
  (add-to-list 'major-mode-remap-alist '(js-mode . js-ts-mode)))

;;; tree-sitter: json
(use-package json-ts-mode
  :mode "\\.json\\'"
  :init
  (add-to-list 'major-mode-remap-alist '(json-mode . json-ts-mode)))

;;; tree-sitter: html
(use-package html-ts-mode
  :mode "\\.html\\'"
  :init
  (add-to-list 'major-mode-remap-alist '(html-mode . html-ts-mode)))

;;; tree-sitter: css
(use-package css-ts-mode
  :mode (("\\.css\\'" . css-ts-mode)
         ("\\.less\\'" . css-ts-mode))
  :init
  (add-to-list 'major-mode-remap-alist '(css-mode . css-ts-mode)))

;;; tree-sitter: python
(use-package python-ts-mode
  :mode "\\.py\\'"
  :init
  (add-to-list 'major-mode-remap-alist '(python-mode . python-ts-mode)))

;;; tree-sitter: bash
(use-package bash-ts-mode
  :mode "\\.sh\\'"
  :init
  (add-to-list 'major-mode-remap-alist '(sh-mode . bash-ts-mode)))

;;; tree-sitter: yaml
(use-package yaml-ts-mode
  :mode "\\.ya?ml\\'"
  :init
  (add-to-list 'major-mode-remap-alist '(yaml-mode . yaml-ts-mode)))

;;; pdf tools
(t-package pdf-tools gh "vedang/pdf-tools" "365f882" nil
  :mode (("\\.pdf\\'" . pdf-view-mode))
  :config
  (after! evil
    (t/bind-leader-maps pdf-view-mode-map)
    (evil-define-key 'normal pdf-view-mode-map (kbd "p") 'pdf-view-previous-page)
    (evil-define-key 'normal pdf-view-mode-map (kbd "n") 'pdf-view-next-page)))

;;; tramp
;; https://coredumped.dev/2025/06/18/making-tramp-go-brrrr./
(after! tramp
  (setq tramp-verbose 2
        tramp-copy-size-limit (* 2 1024 1024) ;; 2MB
        tramp-use-scp-direct-remote-copying t
        remote-file-name-inhibit-locks t
        remote-file-name-inhibit-auto-save-visited t))
(connection-local-set-profile-variables
 'remote-direct-async-process '((tramp-direct-async-process . t)))

(connection-local-set-profiles
 '(:application tramp :protocol "scp") 'remote-direct-async-process)

(declare-function tramp-compile-disable-ssh-controlmaster-options "")
(after! (tramp compile)
  (remove-hook 'compilation-mode-hook #'tramp-compile-disable-ssh-controlmaster-options))

(setq magit-tramp-pipe-stty-settings 'pty)

;; stop project-try-vc from probing remote paths up the remote filesystem on every redisplay cycle (webdav)
(setq vc-ignore-dir-regexp
      (format "%s\\|%s" vc-ignore-dir-regexp tramp-file-name-regexp))

;; quick preview of the diff of what you're asked to save.
(add-to-list 'save-some-buffers-action-alist
             (list "d"
                   (lambda (buffer) (diff-buffer-with-file (buffer-file-name buffer)))
                   "show diff between the buffer and its file"))

;;; fold: treesit-fold
(t-package treesit-fold gh "emacs-tree-sitter/treesit-fold" "cc1003b" nil
  :hook
  ((kotlin-ts-mode     . treesit-fold-mode)
   (typescript-ts-mode . treesit-fold-mode)
   (js-ts-mode         . treesit-fold-mode)
   (tsx-ts-mode        . treesit-fold-mode)
   (bash-ts-mode       . treesit-fold-mode)
   (nix-ts-mode        . treesit-fold-mode)
   (python-ts-mode     . treesit-fold-mode)
   (rust-ts-mode       . treesit-fold-mode)
   (go-ts-mode         . treesit-fold-mode)
   (json-ts-mode       . treesit-fold-mode)
   (css-ts-mode        . treesit-fold-mode)
   (html-ts-mode       . treesit-fold-mode)
   (toml-ts-mode       . treesit-fold-mode)
   (dockerfile-ts-mode . treesit-fold-mode)
   ))

;;; fold: outline-indent
(t-package outline-indent gh "jamescherti/outline-indent.el" "41b5065" nil
  :init
  (setq outline-indent-ellipsis "..."
        outline-minor-mode-use-buttons nil)
  :commands (outline-indent-minor-mode)
  :hook
  ((yaml-ts-mode        . outline-indent-minor-mode)
   (python-mode-hook    . outline-indent-minor-mode)
   (python-ts-mode-hook . outline-indent-minor-mode)
   (yaml-mode-hook      . outline-indent-minor-mode)
   (yaml-ts-mode-hook   . outline-indent-minor-mode)))

;;; fold: kirigami
(t-package kirigami gh "jamescherti/kirigami.el" "64af455" nil
  :commands (kirigami-toggle-fold
             kirigami-open-fold-rec
             kirigami-open-fold
             kirigami-open-folds
             kirigami-close-fold
             kirigami-close-folds)
  :init
  (after! evil
    (keymap-set evil-normal-state-map "z a" #'kirigami-toggle-fold)
    (keymap-set evil-normal-state-map "z A" #'kirigami-open-fold-rec)
    (keymap-set evil-normal-state-map "z c" #'kirigami-close-fold)
    (keymap-set evil-normal-state-map "z o" #'kirigami-open-fold)
    (keymap-set evil-normal-state-map "z r" #'kirigami-open-folds)
    (keymap-set evil-normal-state-map "z m" #'kirigami-close-folds))
  ;; double click on a heading toggles its fold. `kirigami-toggle-fold' handles
  ;; any backend kirigami drives (outline, org, treesit-fold, hideshow, ...).
  (defun t/fold-double-click (event)
    "Toggle the fold at the clicked heading."
    (interactive "e")
    (mouse-set-point event)
    (call-interactively #'kirigami-toggle-fold))
  (defun t/fold-bind-mouse (map)
    "Bind double click folding in keymap MAP."
    (define-key map [double-mouse-1] #'t/fold-double-click))
  (after! outline
    (t/fold-bind-mouse outline-minor-mode-map))
  (after! org
    (t/fold-bind-mouse org-mode-map))
  (after! treesit-fold
    (t/fold-bind-mouse treesit-fold-mode-map)))

;;; modeline: time
(setq display-time-format " %H:%M"
      display-time-default-load-average nil
      display-time-mail-file 'none)
(add-hook 'after-init-hook 'display-time-mode)

(t--check-conflicts)

;;; supernote
(defun t/supernote--resolve-date (&optional date)
  "Return DATE (YYYYMMDD) or the closest org timestamp date at point, or today's date."
  (or
   date
   (when-let* ((closest-heading-pos (org-element-begin
                                     (org-element-lineage (org-element-at-point) '(headline) 'with-self)))
               (timestamp-cons (let ((pos (point)))
                                 (if (re-search-backward "\\[[0-9]" closest-heading-pos t 1)
                                     (save-excursion (org-element-timestamp-parser))
                                   nil)))
               (timestamp (cadr timestamp-cons)))
     (let* ((y (plist-get timestamp :year-start))
            (m (plist-get timestamp :month-start))
            (d (plist-get timestamp :day-start)))
       (format "%s%02d%02d" y m d)))
   (format-time-string "txt %Y%m%d" nil "Europe/Oslo")))

(defun t/supernote (&optional search-date)
  "Search for supernote exports, using `consult-fd', from the resolved date."
  (interactive)
  (after! embark
    (add-to-list 'embark-default-action-overrides '(file . find-file)))
  (consult-fd
   (concat (getenv "HOME") "/Dropbox/Supernote")
   (concat (t/supernote--resolve-date search-date))))

(defun t/insert-supernote-link (&optional date)
  "Insert an org link that runs `t/supernote' for DATE (YYYYMMDD)."
  (interactive)
  (let* ((d (t/supernote--resolve-date date)))
    (insert (format "[[elisp:(t/supernote %S)][Notes %s]]" d d))))

;;; browse pr's
(t-package f gh "rejeep/f.el" "931b6d0" nil)
(t-package browse-at-remote gh "rmuslimov/browse-at-remote" "38e5ffd" nil
  :deps ((dash gh "magnars/dash.el" "d746dd9")
         (f gh "rejeep/f.el" "931b6d0")
         (s gh "magnars/s.el" "d7c04b8")
         (cl-lib sav "emacs/elpa.git" "826eda9"))
  :init
  (keymap-set t-leader-g-map "o o" #'browse-at-remote)
  :config
  (progn ;; after! browse-at-remote
    (add-to-list 'browse-at-remote-remote-type-regexps
                 '(:host "^personal$" :type "github" :actual-host "github.com"))
    (add-to-list 'browse-at-remote-remote-type-regexps
                 '(:host "^work$" :type "github" :actual-host "github.com"))))

(defun t/visit-git-link-pulls ()
  "Navigate to /pulls for the current git repo."
  (interactive)
  (require 'browse-at-remote)
  (let* ((origin (magit-get "remote" (or (magit-get-remote "main")
                                         (magit-get-remote "master")) "url"))
         (url (replace-regexp-in-string ".+:\\(.+\\)\\.git" "\\1" origin)))
    (let* ((burl (browse-at-remote--get-url-from-remote url))
           (found (not (plist-get burl :unresolved-host))))
      (browse-url (if found
                      (format "%s/pulls" (plist-get burl :url))
                    (format "https://github.com/%s/pulls" url))))))

;;; diminish diy
(progn
  (require 'cl-lib)
  (defvar mode-line-cleaner-alist
    `((auto-complete-mode . " α")
      (anzu-mode . "")
      (apheleia-mode . " A")
      (apheleia-global-mode . " A")
      (eldoc-mode . " e")
      (global-eldoc-mode . " E")
      (outline-mode . " O")
      (outline-minor-mode . " o")
      (evil-collection-unimpaired-mode . "u")
      (yas/minor-mode . " υ")
      (markdown-mode . " md")
      (rainbow-mode . " r")
      (paredit-mode . " π"))
    "Alist for `clean-mode-line'.")

  (defun t/clean-mode-line ()
    (interactive)
    (cl-loop for (mode . mode-str) in mode-line-cleaner-alist
             do (let ((cell (assq mode minor-mode-alist)))
                  (when cell
                    (setcdr cell (list mode-str))))
             when (eq mode major-mode)
             do (setq mode-name mode-str)))

  (add-hook 'after-change-major-mode-hook #'t/clean-mode-line))

;;; open in intellij
(defun t/open-in-intellij ()
  "Opens current file in IntelliJ IDEA."
  (interactive)
  (let* ((cmd "/Applications/IntelliJ\\ IDEA.app/Contents/MacOS/idea %s")
         (args " --line %d --column %d %s")
         (root (t/project-root))
         (file-name (buffer-file-name))
         (command
          (if file-name
              (format (concat cmd args)
                      root
                      (line-number-at-pos)
                      (current-column)
                      (shell-quote-argument file-name))
            (format cmd root))))
    (start-process-shell-command "intellij" nil command)
    (t/osascript-activate "IntelliJ IDEA")))

;;; indent-bars
(t-package indent-bars gh "jdtsmith/indent-bars" "7733b4b" nil
  :config
  (keymap-set t-leader-map "t g" #'indent-bars-mode))
(defun t/jira-insert ()
  (interactive)
  (insert (shell-command-to-string "va")))

;;; calendar
(t-package calendar-norway gh "unhammer/calendar-norway.el" "0db0ea6" nil)
(after! calendar
  (setq calendar-date-style 'iso
        calendar-week-start-day 1
        calendar-mark-holidays-flag t
        calendar-today-marker 'calendar-today
        )
  (add-hook 'calendar-today-visible-hook #'calendar-mark-today)
  (t/bind-leader-maps calendar-mode-map)
  (when (require 'calendar-norway nil t)
    (add-hook 'calendar-initial-window-hook
              (defun t/calendar-initial-window-hook ()
                (after! evil
                  (evil-define-key 'normal calendar-mode-map (kbd "L") #'calendar-scroll-left-three-months)
                  (evil-define-key 'normal calendar-mode-map (kbd "H") #'calendar-scroll-right-three-months))
                (setq  calendar-intermonth-header '(propertize "w" 'font-lock-face 'font-lock-warning-face)
                       calendar-intermonth-text '(propertize
                                                  (format "%2d" (car
                                                                 (calendar-iso-from-absolute
                                                                  (calendar-absolute-from-gregorian
                                                                   (list month day year)))))
                                                  'font-lock-face
                                                  'font-lock-warning-face))
                (set-face-attribute 'calendar-today nil :inherit 'font-lock-string-face :weight 'bold :underline nil
                                    :background 'unspecified :foreground (plist-get t-colors :hl))
                (set-face-attribute 'holiday nil :inherit 'font-lock-comment-face :background 'unspecified)
                (setq calendar-day-header-array ["sø" "ma" "ti" "on" "to" "fr" "lø"]
                      calendar-day-name-array ["Søndag" "Mandag" "Tirsdag" "Onsdag" "Torsdag" "Fredag" "Lørdag"]
                      solar-n-hemi-seasons '("Vårjevndøgn" "Sommersolverv" "Høstjevndøgn" "Vintersolverv")
                      calendar-holidays (append
                                         calendar-norway-raude-dagar
                                         calendar-norway-andre-merkedagar
                                         calendar-norway-dst))
                (calendar-redraw)))))

;;; deno

(define-derived-mode deno-ts-mode typescript-ts-mode "Deno" "Major mode for Deno." :group 'deno-ts-mode)
(define-derived-mode deno-tsx-ts-mode tsx-ts-mode "Deno[TSX]" "Major mode for TSX and JSX with Deno." :group 'deno-ts-mode)
;; required for Deno's color output.
(add-hook 'compilation-filter-hook 'ansi-color-compilation-filter)

(after! evil-textobj-tree-sitter
  (pushnew! evil-textobj-tree-sitter-major-mode-language-alist '(deno-ts-mode . "typescript"))
  (pushnew! evil-textobj-tree-sitter-major-mode-language-alist '(deno-tsx-ts-mode . "tsx")))

(after! tree-sitter
  (pushnew! tree-sitter-major-mode-language-alist '(deno-ts-mode . typescript))
  (pushnew! tree-sitter-major-mode-language-alist '(deno-tsx-ts-mode . tsx)))

(after! eglot
  (keymap-set t-leader-map "e h" 'eglot-inlay-hints-mode)
  (cl-defmethod eglot-initialization-options ((server eglot-deno))
    "Passes through required deno initialization options"
    '(:enable t :lint t :unstable t))
  ;; insane hack as i cannot make the default workspace configuration
  ;; to work with the deno server
  (cl-defmethod eglot-handle-request
    ((server eglot-deno) (_method (eql workspace/configuration)) &key items)
    "Handle workspace/configuration requests from Deno LSP."
    (apply #'vector
           (mapcar
            (lambda (item)
              (let ((section (plist-get item :section)))
                (pcase section
                  ("deno" '(:enable t :lint t :unstable t))
                  ("typescript"
                   `(:inlayHints (:parameterNames (:enabled "all" :suppressWhenArgumentMatchesName t)
                                                  :parameterTypes (:enabled t)
                                                  :variableTypes (:enabled t :suppressWhenTypeMatchesName t)
                                                  :propertyDeclarationTypes (:enabled t)
                                                  :functionLikeReturnTypes (:enabled t)
                                                  :enumMemberValues (:enabled t))))
                  (_ nil))))
            items)))
  (add-to-list 'eglot-server-programs
               '(((deno-ts-mode :language-id "typescript")
                  (deno-tsx-ts-mode :language-id "typescriptreact")) . (eglot-deno "deno" "lsp"))))

(defun t/deno-or-ts ()
  "Load deno tsx, deno ts, tsx or ts mode."
  (interactive)
  (let ((looks-like-deno (or (find-up "deno.json") (find-up "deno.jsonc")))
        (is-tsx (string-equal (file-name-extension (buffer-file-name)) "tsx")))
    (if looks-like-deno
        (progn
          (if is-tsx (deno-tsx-ts-mode) (deno-ts-mode))
          (message "Looked like deno, switched to it 🦕"))
      (if is-tsx (tsx-ts-mode) (typescript-ts-mode)))))

(after! apheleia
  (add-to-list 'apheleia-mode-alist '(deno-ts-mode . denofmt-ts))
  (add-to-list 'apheleia-mode-alist '(deno-tsx-ts-mode . denofmt-tsx)))

;; FIXME
;; (map!
;;  :after deno-ts-mode
;;  :map (deno-ts-mode-map deno-tsx-ts-mode-hook)
;;  :g "M-<return>" #'eglot-code-actions)

(after! emmet-mode
  (add-to-list 'emmet-jsx-major-modes 'deno-ts-mode)
  (add-to-list 'emmet-jsx-major-modes 'deno-tsx-ts-mode))

;; none of these auto-start eglot on their own; connect explicitly.
(dolist (hook '(typescript-ts-mode-hook tsx-ts-mode-hook
                                        deno-ts-mode-hook deno-tsx-ts-mode-hook))
  (add-hook hook #'eglot-ensure))

(add-to-list 'auto-mode-alist '("\\.ts\\'" . t/deno-or-ts))
(add-to-list 'auto-mode-alist '("\\.tsx\\'" . t/deno-or-ts))

;;; t idle highlight mode
(defvar t-idle-highlight-idle-time 0.3
  "Time before idle highlight kicks in.")

(defvar t-idle-highlight-flash-duration 1.5
  "Time of idle highlight flash duration.")

(defvar t-idle-highlight--timer nil
  "Idle timer that triggers the highlight when user is idle.")

(define-minor-mode t-idle-highlight-mode
  "Minor mode that will highlight symbol at point when emacs is idle."
  :init-value nil
  :global t
  :lighter " t-idle-highlight"
  (if t-idle-highlight-mode
      (progn
        (add-hook 'pre-command-hook 't/unhighlight-in-all-buffers)
        (setq t-idle-highlight--timer
              (run-with-idle-timer
               t-idle-highlight-idle-time
               t
               't/highlight-in-all-buffers)))
    (progn
      (remove-hook 'pre-command-hook 't/unhighlight-in-all-buffers)
      (when t-idle-highlight--timer
        (cancel-timer t-idle-highlight--timer)
        (setq t-idle-highlight--timer nil)
        (t/unhighlight-in-all-buffers)))))

(defface t-idle-highlight-face
  '((t (:weight bold :inherit nano-popout)))
  "Idle highlighting face.")

(defface t-idle-highlight-face-loud
  '((t (:weight bold :background "#f0a" :foreground "#dadada")))
  "Idle highlighting face, loud.")

(defun t/flash-in-all-buffers ()
  "Highlight symbol at point across all buffers temporarily."
  (interactive)
  (t/highlight-in-all-buffers 't-idle-highlight-face-loud)
  (run-at-time (format "%d sec" t-idle-highlight-flash-duration) nil 't/unhighlight-in-all-buffers))

(defun t/highlight-with-all-buffers (fn)
  (if-let ((symbol
            (if (use-region-p)
                ;; +1 for evil
                (buffer-substring-no-properties (region-beginning) (+ 1 (region-end)))
              (thing-at-point 'symbol t))))
      (save-excursion
        (let ((tail (buffer-list)))
          (while tail
            (let ((buffer (car tail)))
              (set-buffer buffer)
              (funcall fn symbol)
              (setq tail (cdr tail))))))))

(defvar-local t-highlight-overlays nil)

(defun t/highlight-in-all-buffers (&optional face)
  "Highlight region text (if active) or symbol at point in all buffers."
  (interactive)
  (t/highlight-with-all-buffers
   (lambda (text)
     (unless (and (stringp text) (> (length text) 0))
       (user-error "No text to highlight"))
     (let ((f (or face 't-idle-highlight-face)))
       (mapc #'delete-overlay t-highlight-overlays)
       (setq t-highlight-overlays nil)
       (save-excursion
         (goto-char (point-min))
         (while (search-forward text nil t)
           (let ((ov (make-overlay (match-beginning 0) (match-end 0) nil t t)))
             (overlay-put ov 'face f)
             (push ov t-highlight-overlays))))))))

(defun t/unhighlight-in-all-buffers ()
  "Remove all symbol/text highlights in all buffers."
  (interactive)
  (t/highlight-with-all-buffers
   (lambda (_text)
     (mapc #'delete-overlay t-highlight-overlays)
     (setq t-highlight-overlays nil))))

;;; insert unicode
(defun t/insert-unicode (name)
  "Insert unicode by name. Query for name when interactive."
  (interactive
   (let* ((table (ucs-names))
          (completion-extra-properties
           `(:annotation-function
             ,(lambda (cand)
                (let* ((cp (gethash cand table))
                       (ch (and cp (char-to-string cp))))
                  (if cp (format "  %s  U+%04X" ch cp) "")))
             :categoryunicode-name)))
     (list (completing-read "Unicode: " table nil t))))
  (insert-char (gethash name (ucs-names))))

(defun t/va ()
  (interactive)
  (let ((op (if (t/prefix-arg-universal?) 'identity 'insert)))
    (insert
     (with-current-buffer (find-file-noselect (t/org-file "da.org.gpg"))
       (goto-char (point-min))
       (let ((case-fold-search t) found)
         (when (re-search-forward "^\\* Tasks\\b" nil t)
           (org-back-to-heading)
           (org-map-entries
            (lambda ()
              (let ((heading (org-get-heading t t t t)))
                (when (string-match "va-[0-9]+" heading)
                  (setq found (substring-no-properties (match-string 0 heading))))))
            nil (quote tree)))
         found)))))
;;; filter dired by glob
(defun t/dired-filter (glob)
  "Show only folders under the current dir leading to files matching GLOB."
  (interactive "sFile glob: ")
  (unless (featurep 'dired-subtree) (require 'dired-subtree))
  (unless (featurep 'dired-hacks-utils) (require 'dired-hacks-utils))
  (let* ((root (file-name-as-directory (expand-file-name default-directory)))
         (files (mapcar (lambda (f) (expand-file-name f root))
                        (process-lines-ignore-status "rg" "--files" "--glob" glob)))
         (keep (make-hash-table :test #'equal))
         (dirs '())
         (was-dedicated (window-dedicated-p)))
    (when was-dedicated (t/toggle-dedicated-window))
    ;; Keep every match plus each ancestor dir up to ROOT.
    (dolist (f files)
      (puthash f t keep)
      (let ((d (file-name-directory f)))
        (while (and (string-prefix-p root d) (not (string= d root)))
          (let ((dn (directory-file-name d)))
            (unless (gethash dn keep)
              (puthash dn t keep)
              (push dn dirs))
            (setq d (file-name-directory dn))))))
    (dired root)
    (revert-buffer)
    ;; Parents sort before children, so each dir line exists when reached.
    (dolist (d (sort dirs #'string<))
      (when (dired-utils-goto-line d)
        (dired-subtree-insert)))
    (dired-unmark-all-marks)
    (dired-mark-if (let ((f (dired-get-filename nil t)))
                     (and f (not (gethash f keep))))
                   "unmatched")
    (dired-do-kill-lines)
    (dired-subtree--cleanup-overlays)
    (goto-char (point-min))
    ;;(when was-dedicated (t/toggle-dedicated-window))
    (message "%d matches" (length files))))

;;; t-defuns :: run a shell command, return output minus the trailing newline
(defun t/shell-command-to-string (cmd)
  "Run `CMD' as shell command, trim trailing newlines."
  (t/trim-final-newline (shell-command-to-string cmd)))

;;; t-defuns :: run a command async, call back with its output lines
(defun t/async-shell-command (name cmd &optional fn)
  "Execute `CMD' async, call `FN' with the result string."
  (let*
      ((fn fn)
       (buf-name (format "*%s*" name))
       (_ (when (get-buffer-create buf-name)
            (with-current-buffer buf-name (erase-buffer))))
       (p (start-process-shell-command name buf-name cmd)))
    (prog1 p
      (when fn
        (set-process-sentinel p (lambda (process event)
                                  (with-current-buffer buf-name
                                    (let ((res (buffer-substring-no-properties (point-min) (point-max))))
                                      (apply fn (list process
                                                      event
                                                      (split-string res "\r?\n")))))))))))

;;; t-defuns :: kill the value of the CSS property on this line
(defun t/css-kill-value ()
  "kills the attribute of a css property."
  (interactive)
  (let ((pos (point)))
    (move-beginning-of-line 1)
    (if (search-forward-regexp ": ?")
        (progn
          (when (not (looking-at-p ";"))
            (kill-word 1)
            (just-one-space)))
      (move-to-column pos))))

;;; t-defuns :: copy text to the system clipboard
(defun t/copy-to-clipboard (text &optional push)
  "Copy text to os clipboard. Cygwin uses cygutils-extra's `putclip`. Mac uses builtin pbcopy."
  (let* ((process-connection-type nil)
         (copy-cmd (cond (is-mac "pbcopy")
                         ((executable-find "wl-copy") "wl-copy")
                         ((executable-find "xclip") "xclip")
                         (t "putclip")))
         (proc (start-process copy-cmd "*Messages*" copy-cmd)))
    (process-send-string proc text)
    (process-send-eof proc))
  text)

;;; t-defuns :: hippie-expand, case-sensitive
(defun t/hippie-expand-no-case-fold ()
  (interactive)
  (let ((case-fold-search nil))
    (hippie-expand nil)))

;;; t-defuns :: hippie-expand whole lines from all buffers
(defun t/hippie-expand-lines ()
  (interactive)
  (let ((hippie-expand-try-functions-list '(try-expand-line-all-buffers)))
    (end-of-line)
    (hippie-expand nil)))

;;; t-defuns :: untabify whole buffer
(defun t/untabify-buffer ()
  "Remove tabs in buffer."
  (interactive)
  (untabify (point-min) (point-max)))

;;; t-defuns :: indent whole buffer
(defun t/indent-buffer ()
  "Correctly indent a buffer."
  (interactive)
  (indent-region (point-min) (point-max)))

;;; t-defuns :: untabify + whitespace-cleanup + indent buffer
(defun t/cleanup-buffer-whitespace-and-indent ()
  "Perform a bunch of operations on the whitespace content of a buffer.
Including indent-buffer, which should not be called automatically on save."
  (interactive)
  (t/untabify-buffer)
  (when (fboundp 'whitespace-cleanup) (whitespace-cleanup))
  (t/indent-buffer))

;;; t-defuns :: replace preceding sexp with its evaluated value
(defun t/eval-and-replace ()
  "Evaluate and replace the preceding sexp with its value."
  (interactive)
  (if (and (eq major-mode 'clojure-mode)
           (fboundp 'cider-eval-last-sexp-and-replace))
      (cider-eval-last-sexp-and-replace)
    (progn
      (backward-kill-sexp)
      (condition-case nil
          (prin1 (eval (read (current-kill 0)))
                 (current-buffer))
        (error (message "Invalid expression")
               (insert (current-kill 0)))))))

;;; t-defuns :: skeleton that inserts lorem ipsum text
;; run it with M-x lorem
(define-skeleton lorem
  "Insert a lorem ipsum."
  nil
  "Lorem ipsum dolor sit amet, consectetur adipisicing elit, sed do eiusmod tempor incididunt ut labore et dolore magna aliqua. Ut enim ad minim veniam, quis nostrud exercitation ullamco laboris nisi ut aliquip ex ea commodo consequat. Duis aute irure dolor in reprehenderit in voluptate velit esse cillum dolore eu fugiat nulla pariatur. Excepteur sint occaecat cupidatat non proident, sunt in culpa qui officia deserunt mollit anim id est laborum.")

;;; t-defuns :: delete window, else frame, else hide
(defun t/delete-window-or-frame-or-hide ()
  "Delete selected window or frame.
If its the last window in the frame, delete the frame. If its the last frame,
hide it (on mac)."
  (interactive)
  (condition-case err
      (delete-window)
    (error
     (if (length= (visible-frame-list) 1)
         (when is-mac
           ;; Only macOS can hide the last frame; elsewhere do nothing rather
           ;; than killing Emacs out from under the user.
           (ns-do-hide-emacs))
       (condition-case errr
           (delete-frame)
         (error (save-buffers-kill-emacs)))))))

;;; t-defuns :: copy full path of dired file or buffer
(defun t/copy-file-full-name ()
  "Copy the file full name into the kill ring, from the dired file at point or
the current buffer."
  (interactive)
  (let ((filename (cond ((equal major-mode 'dired-mode) (dired-get-filename))
                        (t (buffer-file-name)))))
    (when filename
      (kill-new filename)
      (message "Copied buffer full name '%s'" filename))))

;;; t-defuns :: copy just the file name
(defun t/copy-buffer-file-name ()
  "Copy the current buffer file name into the kill ring."
  (interactive)
  (let ((filename (file-name-nondirectory (buffer-file-name))))
    (when filename
      (kill-new filename)
      (message "Copied buffer file name '%s'" filename))))

;;; t-defuns :: copy just the directory path
(defun t/copy-buffer-file-path ()
  "Copy the full path to the current file into the kill ring."
  (interactive)
  (let ((filename (file-name-directory (buffer-file-name))))
    (when filename
      (kill-new filename)
      (message "Copied buffer file path '%s'" filename))))

;;; t-defuns :: echo/return a buffer's major mode
(defun t/buffer-mode (&optional buffer-or-string)
  "Returns the major mode associated with a buffer."
  (interactive)
  (let ((mode (with-current-buffer (or buffer-or-string (current-buffer))
                major-mode)))
    (message "major mode: %s" mode)
    mode))

;;; t-defuns :: split right and move focus there
(defun t/split-window-right-and-move-there-dammit ()
  (interactive)
  (when (bound-and-true-p centered-window-mode) (centered-window-mode -1))
  (split-window-right)
  (windmove-right))

;;; t-defuns :: split below and move focus there
(defun t/split-window-below-and-move-there-dammit ()
  (interactive)
  (when (bound-and-true-p centered-window-mode) (centered-window-mode -1))
  (split-window-below)
  (windmove-down))

;;; t-defuns :: get a face's background colour
(defun t/face-color-b (&optional face)
  "Get `:background' color of `FACE'."
  (interactive)
  (face-attribute (or face (face-at-point)) :background))

;;; t-defuns :: get a face's foreground colour
(defun t/face-color-f (&optional face)
  "Get `:foreground' color of `FACE'."
  (interactive)
  (face-attribute (or face (face-at-point)) :foreground))

;;; t-defuns :: truncate a comint buffer to nothing
(defun t/comint-clear-buffer ()
  (interactive)
  (let ((comint-buffer-maximum-size 0))
    (comint-truncate-buffer)))

;;; t-defuns :: ISO 8601 UTC timestamp, inserts it with c-u
(defun t/isodate ()
  "Return iso date time string, insert it if c-u is given."
  (interactive)
  (let ((time (format-time-string "%Y-%m-%dT%H:%M:%S.%3NZ" nil "UTC")))
    (if (called-interactively-p 'interactive)
        (insert time)
      time)))

;;; t-defuns :: return ISO 8601 datetime with offset
(defun t/date-time ()
  "Insert current date-time string in full ISO 8601 format.
Example: 2010-11-29T23:23:35-08:00"
  (concat
   (format-time-string "%Y-%m-%dT%T")
   ((lambda (x) (concat (substring x 0 3) ":" (substring x 3 5)))
    (format-time-string "%z"))))

;;; t-defuns :: ISO datetime with colons as dots, safe for filenames
(defun t/date-time-for-filename ()
  "Return date-time iso 8601 string suitable for filename."
  (replace-regexp-in-string ":" "." (t/date-time)))

;;; t-defuns :: return/insert today's date with a separator
(defun t/date (&optional separator)
  (interactive)
  (let* ((sep (or separator "-"))
         (date (replace-regexp-in-string
                "-" sep (format-time-string "%Y-%m-%d" nil "UTC"))))
    (if (called-interactively-p 'interactive)
        (insert date)
      date)))

;;; t-defuns :: kill buffer without any confirmation
(defun t/volatile-kill-buffer ()
  "Kill current buffer unconditionally."
  (interactive)
  (setq-local kill-buffer-query-functions
              (remq 'process-kill-buffer-query-function
                    kill-buffer-query-functions))
  (set-buffer-modified-p nil)
  (kill-current-buffer))

;;; t-defuns :: kill buffer+window without confirmation, evil-aware
(defun t/volatile-kill-buffer-and-window ()
  "Kill current buffer and the window unconditionally."
  (interactive)
  (if (or
       (or (looking-back "\\$ " 1) ; eshell
           (= (pos-bol) (pos-eol)))
       (= (save-excursion (goto-char (point-max)))
          (point)))
      (progn
        (setq-local kill-buffer-query-functions
                    (remq 'process-kill-buffer-query-function
                          kill-buffer-query-functions))
        (set-buffer-modified-p nil)
        (kill-buffer-and-window))
    (progn ;;(message "her %s" (called-interactively-p))
      (when (and
             ;; TODO when is this
             ;;(not (called-interactively-p))
             (eq evil-state 'insert))
        (delete-char 1)))))

;;; t-defuns :: strip newlines from a string
(defun t/remove-newlines (str)
  (replace-regexp-in-string "[\r\n]+" "" str))

;;; t-defuns :: grab the frontmost chrome tab's url (applescript)
(defun t/grab-chrome-url ()
  "Grab the frontmost url out of chrome using `org-mac-grab-link'."
  (interactive)
  (t/remove-newlines
   (shell-command-to-string
    "osascript -l JavaScript -e 'Application(\"Google Chrome\").windows.at(0).activeTab.url()'")))

;;; t-defuns :: diary sexp: is DATE the last weekday of the month?
(defun t/last-weekday-of-month-p ()
  (let* ((day-of-week (calendar-day-of-week date))
         (month (calendar-extract-month date))
         (year (calendar-extract-year date))
         (last-month-day (calendar-last-day-of-month month year))
         (month-day (cadr date)))

    (or
     ;; it's the last day of the month & it is a weekday
     (and (eq month-day last-month-day)
          (memq day-of-week '(1 2 3 4 5)))

     ;; it's a friday, and it's the last-but-one or last-but-two day
     ;; of the month
     (and (eq day-of-week 5)
          (or (eq month-day (1- last-month-day))
              (eq month-day (1- (1- last-month-day))))))))

;;; t-defuns :: echo the face at point
(defun t/face-at-point (pos)
  "Echo the face at POS point."
  (interactive "d")
  (let ((face (or (get-char-property (point) 'read-face-name)
                  (get-char-property (point) 'face))))
    (if face (message "Face: %s" face) (message "No face at %d" pos))))

;;; t-defuns :: run an applescript snippet, return its output
(defun t/run-osascript (s &optional discard-output)
  "Run applescript."
  (let ((b-stderr "*osascript-err*")
        (b-stdout "*osascript*"))
    (t/kill-buffer b-stderr)
    (t/kill-buffer b-stdout)
    (with-current-buffer (get-buffer-create b-stdout)
      (shell-command (format "/usr/bin/osascript -e '%s'" s) b-stdout (get-buffer-create b-stderr))
      (buffer-string))))

;;; t-defuns :: kill a buffer if it exists
(defun t/kill-buffer (b)
  (when (get-buffer b) (kill-buffer b)))

;;; t-defuns :: bring a macOS app to the front via applescript
(defun t/osascript-activate (app)
  "Run applescript to activate application."
  (t/run-osascript (format "tell application \"%s\" to activate" app) t))

;;; t-defuns :: make a string read-only
(defun t/propertize-read-only (str)
  (propertize str
              'read-only t
              'front-sticky 'read-only
              'rear-nonsticky 'read-only))

;;; t-defuns :: all first-group regex matches in a string
(defun t/re-seq (regexp string)
  "Get a list of all REGEXP matches (from the first group) in a STRING."
  (save-match-data
    (let ((pos 0)
          matches)
      (while (string-match regexp string pos)
        (push (match-string 1 string) matches)
        (setq pos (match-end 0)))
      matches)))

;;; t-defuns :: collect regex matches from a file in the emacs dir
(defun t/re-seq-in-file (regex file)
  "Collect REGEX matches in FILE, resolved against `user-emacs-directory'."
  (t/re-seq regex (t/read-file (expand-file-name file user-emacs-directory))))

;;; t-defuns :: has the buffer's process finished?
(defun t/buffer-finished-p (b)
  "Return non-nil value if the buffer B has an ended process."
  (string-match-p
   "^Process .* \\(finished\\|exited\\).*$"
   (car (last
         (split-string
          (with-current-buffer b
            (let ((len (length (buffer-string))))
              (if (> len 0)
                  (buffer-substring-no-properties 1 len)
                "")))
          "\n")))))

;;; t-defuns :: kill a term buffer once its process ends
(defun t/term-quit-if-finished (&optional else)
  (interactive)
  (if (t/buffer-finished-p (current-buffer))
      (t/volatile-kill-buffer)
    (when (functionp else)
      (call-interactively else))))

;;; t-defuns :: kill term buffer + window once process ends
(defun t/term-kill-if-finished (&optional else)
  (interactive)
  (if (t/buffer-finished-p (current-buffer))
      (t/volatile-kill-buffer-and-window)
    (when (functionp else)
      (call-interactively else))))

;;; t-defuns :: fmakunbound/makunbound depending on symbol type
(defun t/unbind (fn-or-s)
  "Unbind FN-OR-S, a symbol or a list of symbols.
Clears the function cell when there is one, otherwise the value cell.
`t/unbind' is always unbound last, so handing it a list that contains
itself does not kill the loop partway through."
  (interactive "SSymbol to unbind: ")
  (let* ((syms (if (proper-list-p fn-or-s) fn-or-s (list fn-or-s)))
         (self (memq 't/unbind syms))
         (syms (append (remq 't/unbind syms) (when self '(t/unbind)))))
    (dolist (s syms)
      (cond ((fboundp s) (fmakunbound s))
            ((symbolp s) (makunbound s))
            (t (message "Can't unbind %s, not a fboundp or symbolp" s))))))

;;; t-defuns :: clone a GitHub repo into your projects dir
(defun t/clone (repo)
  "Clone a github REPO to `~/Projects/<repo-name>'."
  (interactive "sClone repository: ")
  (require 'magit)
  (when-let* ((repo-name (or (and (s-starts-with? "https://github." repo)
                                  (replace-regexp-in-string "https://github\\.\\(?:com\\|dev\\)/\\([^/]+\\)/\\([^/]+\\)/?.*?$" "\\1/\\2" repo))
                             (and (s-ends-with? ".git" repo)
                                  (replace-regexp-in-string "git@github.com:\\(.+\\).git" "\\1" repo)))))
    (let*
        ((dir (expand-file-name (format "~/Projects/%s/" repo-name)))
         (cmd (concat "git " "clone " (format "git@github.com:%s.git" repo-name)))
         (msg (concat "Cloning " repo-name ".. ok.")))
      (if (file-exists-p dir)
          (dired dir)
        (progn
          (message "Cloning %s.." repo repo-name)
          (t/shell-command-to-string (concat "mkdir -p" " " dir))
          (t/async-shell-command (format "*git-clone %s*" repo-name)
                                 (concat cmd " " (magit-convert-filename-for-git dir))
                                 (lambda (&optional &rest args)
                                   (dired dir)
                                   (message msg)
                                   (revert-buffer))))))))

;;; t-defuns :: run a function in every window
(defun t/in-all-windows (fn)
  (interactive)
  (dolist (w (window-list))
    (with-selected-window w
      (funcall fn w))))

;;; t-defuns :: run a function in every buffer
(defun t/in-all-buffers (fn)
  (interactive)
  (dolist (b (buffer-list))
    (with-current-buffer b
      (funcall fn b))))

;;; t-defuns :: fake centering by setting a big fringe
(defun t/centered ()
  (interactive)
  (if (and (boundp 'fringe-mode) fringe-mode)
      (set-fringe-mode nil)
    (set-fringe-mode
     (/ (- (frame-pixel-width)
           (* 110 (frame-char-width)))
        2))))

;;; t-defuns :: variable holding the margin pair
(defvar *t-window-margins* '(nil nil))

;;; t-defuns :: set window margins interactively
(defun t/margin (l &optional r)
  (interactive (list (read-string "Width: ")))
  (let ((l (if (string= "nil" l)
               nil
             (string-to-number l))))
    (setq *t-window-margins* (list l l)))

  ;; Apply to new windows and buffers
  (add-hook 'window-configuration-change-hook 't/update-margins nil t)
  (add-hook 'buffer-list-update-hook 't/update-margins nil t))

;;; t-defuns :: apply the stored margins to the current window
(defun t/update-margins ()
  "Set left and right margins for the current window."
  (set-window-margins nil (car *t-window-margins*) (cadr *t-window-margins*)))

;;; t-defuns :: toggle image loading in eww
(defun t/eww-toggle-images ()
  "Toggle whether images are loaded and reload the current page fro cache."
  (interactive)
  (eww-toggle-images)
  (message "Images are now %s" (if shr-inhibit-images "off" "on")))

;;; t-defuns :: return the word under cursor
(defun t/word-at-point ()
  "Return word under cursor."
  (thing-at-point 'word t))

;;; t-defuns :: show and copy your public IP
(defun t/ip ()
  (interactive)
  (let ((ip (-> "curl -s 'https://duckduckgo.com/?q=whats+my+ip&ia=answer' | grep -oE 'Your IP address is [^ ]+ ' | grep -oE '[0-9]+\.[0-9]+\.[0-9]+\.[0-9]+'" shell-command-to-string s-trim)))
    (message ip)
    (kill-new ip)))

;;; t-defuns :: clone the repo shown in the frontmost Chrome tab
(defun t/clone-github-repo-from-chrome ()
  "Clones the github repo of the currently visisble chrome tab."
  (interactive)
  (t/clone (t/grab-chrome-url)))

;;; t-defuns :: in ediff, take A then B into C
(defun t/ediff-use-both ()
  (interactive)
  (ediff-copy-diff ediff-current-difference nil 'C nil
                   (concat
                    (ediff-get-region-contents ediff-current-difference 'A ediff-control-buffer)
                    (ediff-get-region-contents ediff-current-difference 'B ediff-control-buffer))))

;;; t-defuns :: find which keymaps bind a key
(defun t/lookup-key (key)
  "Search for KEY in all known keymaps."
  (mapatoms
   (lambda (ob)
     (when (and (boundp ob) (keymapp (symbol-value ob)))
       (when (functionp (lookup-key (symbol-value ob) key))
         (message "%S" ob))))
   obarray))

;;; t-defuns :: find which keymaps use a key as a prefix
(defun t/lookup-key-prefix (key)
  "Search for KEY as prefix in all known keymaps."
  (mapatoms
   (lambda (ob)
     (when (and (boundp ob) (keymapp (symbol-value ob)))
       (when (let ((m (lookup-key (symbol-value ob) key)))
               (and m (or (symbolp m) (keymapp m))))
         (message "%S" ob))))
   obarray))

;;; t-defuns :: list all functions
(defun t/fns ()
  "List functions."
  (let ((l))
    (mapatoms (lambda (a)
                (when (functionp a)
                  (push a l))))
    l))

;;; t-defuns :: list all interactive commands
(defun t/interactive-fns ()
  "List interactive functions."
  (-filter 'commandp
           (t/fns)))

;;; t-defuns :: hide cursor in this buffer
(defun t/locally-disable-cursor ()
  "Locally disable cursor in buffer."
  (interactive)
  (make-local-variable 'cursor-type)
  (setq-local cursor-type 'nil)
  (setq-local evil-normal-state-cursor 'nil))

;;; t-defuns :: restore cursor in this buffer
(defun t/locally-enable-cursor ()
  "Enable locally disabled cursor in buffer."
  (interactive)
  (kill-local-variable 'cursor-type)
  (setq-local evil-normal-state-cursor 'box))

;;; t-defuns :: jump to a random line
(defun t/random-line ()
  "Goto a random line in the buffer. Useful trying out a random package."
  (interactive)
  (push-mark)
  (goto-char (point-min))
  (forward-line (random (count-lines (point-min) (point-max)))))

;;; t-defuns :: echo frame width
(defun t/frame-width ()
  (interactive)
  (let ((w (frame-width (selected-frame))))
    (message "width: %s" w)
    w))

;;; t-defuns :: echo frame height
(defun t/frame-height ()
  (interactive)
  (let ((h (frame-height (selected-frame))))
    (message "height: %s" h)
    h))

;;; t-defuns :: shrink the frame horizontally
(defun t/decrease-frame-width ()
  "Decrease Emacs frame size horizontally."
  (interactive)
  (let ((frame (selected-frame)))
    (set-frame-width frame (- (frame-width frame) 10))))

;;; t-defuns :: grow the frame horizontally
(defun t/increase-frame-width ()
  "Increase Emacs frame size horizontally."
  (interactive)
  (let ((frame (selected-frame)))
    (set-frame-width frame (+ (frame-width frame) 10))))

;;; t-defuns :: shrink the frame vertically
(defun t/decrease-frame-height ()
  "Decrease Emacs frame size vertically."
  (interactive)
  (let ((frame (selected-frame)))
    (set-frame-height frame (- (frame-height frame) 10))))

;;; t-defuns :: grow the frame vertically
(defun t/increase-frame-height ()
  "Increase Emacs frame size vertically."
  (interactive)
  (let ((frame (selected-frame)))
    (set-frame-height frame (+ (frame-height frame) 10))))

;;; t-defuns :: nudge the frame right
(defun t/move-frame-right ()
  "Move Emacs frame right."
  (interactive)
  (let* ((frame (selected-frame))
         (left (frame-parameter frame 'left)))
    (set-frame-parameter frame 'left (+ left 40))))

;;; t-defuns :: nudge the frame left
(defun t/move-frame-left ()
  "Move Emacs frame left."
  (interactive)
  (let* ((frame (selected-frame))
         (left (frame-parameter frame 'left)))
    (set-frame-parameter frame 'left (- left 40))))

;;; t-defuns :: nudge the frame up
(defun t/move-frame-up ()
  "Move Emacs frame up."
  (interactive)
  (let* ((frame (selected-frame))
         (top (frame-parameter frame 'top)))
    (set-frame-parameter frame 'top (- top 40))))

;;; t-defuns :: nudge the frame down
(defun t/move-frame-down ()
  "Move Emacs frame down."
  (interactive)
  (let* ((frame (selected-frame))
         (top (frame-parameter frame 'top)))
    (set-frame-parameter frame 'top (+ top 40))))

;;; t-defuns :: search cheat.sh
(defun t/search-cheat-sh (&optional input)
  "Search `http://cheat.sh/' for help on commands and code."
  (interactive)
  ;; (interactive "sCommand or Topic: ")
  (message "this does not work any longer

  curl http://cheat.sh/:list lists all commands

  (eww (concat  http://cheat.sh/  input)) can show them
  ?T&q params give text only, no twitter buttons
  "))

;;; t-defuns :: toggle whether the selected window is dedicated
(defun t/toggle-dedicated-window (&optional &rest params)
  (interactive)
  (let ((dedicated (if (> (length params) 0)
                       (car params)
                     (not (window-dedicated-p (selected-window))))))
    (set-window-dedicated-p (selected-window) dedicated)
    (set-window-parameter (selected-window) 'no-delete-other-windows dedicated)
    (message (if dedicated "Window dedicated." "Window not dedicated."))))

;;; t-defuns :: compile in a prompted directory
(defun t/compile (dir)
  (interactive "DCompile in directory: ")
  (let ((default-directory (expand-file-name dir)))
    (compile "make")))

;;; t-defuns :: gradle build at the project root
(defun t/gradle-build ()
  (interactive)
  (let ((default-directory (t/project-root)))
    (compile (if (t/prefix-arg-universal?)
                 "gw clean build"
               "gw build"))))

;;; t-defuns :: gradle detekt with auto-correct
(defun t/gradle-detekt-auto-correct ()
  (interactive)
  (let ((default-directory (t/project-root)))
    (compile "gw detekt --auto-correct")))

;;; t-defuns :: show current position via an xref popup
(defun t/where-am-i ()
  (interactive)
  (require 'xref)
  (let ((l (xref-location-marker
            (xref-make-file-location
             (buffer-file-name)
             (line-number-at-pos)
             (current-column)))))
    (xref--show-pos-in-buf l (marker-buffer l))))

;;; t-defuns :: reformat buffer with xmllint
(defun t/format-xml ()
  "Reformat and replace buffer content using xmllint. Install on macos using `brew install libxml2`."
  (interactive)
  (shell-command-on-region
   (point-min)
   (point-max)
   "xmllint --format -"
   (current-buffer) t))

;;; t-defuns :: drop one trailing newline from a string
(defun t/trim-final-newline (string)
  (let ((len (length string)))
    (cond
     ((and (> len 0) (eql (aref string (- len 1)) ?\n))
      (substring string 0 (- len 1)))
     (t string))))

;;; t-defuns :: read a file into a string, trimming the final newline
(defun t/read-file (file)
  "File to string function"
  (with-temp-buffer
    (insert-file-contents file)
    (t/trim-final-newline (buffer-string))))

;;; t-defuns :: toggle cursor visibility in this window
(defun t/toggle-window-cursor ()
  "Toggle cursor visibility in the window of the current buffer."
  (interactive)
  (internal-show-cursor (get-buffer-window (current-buffer))
                        (not (internal-show-cursor-p))))

;;; t-defuns :: commit and push the blog repo
(defun t/deploy-torgeir.dev ()
  (interactive)
  (let ((b "*t-deploy-torgeir_dev*"))
    (shell-command "cd ~/Projects/posts && git st && git df" b b)
    (pop-to-buffer b)
    (if (yes-or-no-p "Deploy changes?")
        (progn
          (shell-command
           (concat
            "cd ~/Projects/posts \
  && git add . \
  && git ci -m \"" (t/isodate) "\" \
  && git push") b b)
          (message "Deploy done."))
      (progn
        (with-current-buffer b (kill-buffer))
        (message "Cancelled.")))))

;;; t-defuns :: speak a string aloud (macOS)
(defun t/say (text)
  "Speak TEXT using macos 'say' command."
  (if is-mac
      (shell-command (concat "say -v 'Karen' -r 250 "
                             (shell-quote-argument text)))
    (error "'say' command not found")))

;;; t-defuns :: speak the region aloud (macOS)
(defun t/speak-region (beg end)
  "Speak selected text using macos 'say' command."
  (interactive "r")
  (if is-mac
      (shell-command-on-region beg end "say -v 'Karen' -r 250")
    (error "'say' command not found")))

;;; t-defuns :: return the current org heading text
(defun t/org-heading ()
  "Fetch the org heading where the point is at."
  (interactive)
  (car (last (butlast (org-heading-components) 1))))

;;; t-defuns :: set EXPORT_FILE_NAME from the org heading
(defun t/insert-ox-hugo-slug ()
  "Insert a ox-hugo slug for the current org heading. Replace every
  non-letter-and-number with -, and remove double --."
  (interactive)
  (org-set-property
   "EXPORT_FILE_NAME"
   (s-replace-regexp
    "-+" "-"
    (s-replace-regexp
     "[^a-z0-9]" "-"
     (s-replace-all '((" a " . "-"))
                    (downcase (t/org-heading)))))))

;;; t-defuns :: apply nano-dark or nano-light to match the desktop appearance
(defun t/load-system-theme ()
  "Apply the nano theme matching the desktop's light/dark preference.
Falls back to dark when nothing expresses a preference, as `nano.el' does."
  (interactive)
  (if (if is-mac
          (equal "true"
                 (t/trim-final-newline
                  (t/run-osascript
                   "tell application \"System Events\" to get dark mode of appearance preferences")))
        (not (string-match-p
              "prefer-light"
              (shell-command-to-string
               "gsettings get org.gnome.desktop.interface color-scheme 2>/dev/null"))))
      (nano-dark)
    (nano-light))
  (t/refresh-vterm-bgs))

;;; t-defuns :: search upwards from default-directory for a file, stopping at the project root
(defun find-up (file)
  (interactive)
  (let* ((current-dir default-directory)
         (project-root (t/project-root))
         (home-dir (expand-file-name "~/")))
    (if (file-exists-p (expand-file-name file current-dir))
        (expand-file-name file current-dir)
      (while (and (not (file-exists-p (expand-file-name file current-dir)))
                  (not (equal current-dir project-root))
                  (not (equal current-dir home-dir)))
        (setq current-dir (file-name-directory (directory-file-name current-dir)))
        (if (file-exists-p (expand-file-name file current-dir))
            (expand-file-name file current-dir)
          nil)))))

;;; t-defuns :: pick a repo from your gitrepos list, open it on github
(defun t/browse-git-repo ()
  "Browse git repo from ~/.gitrepos."
  (interactive)
  (thread-last
    (shell-command-to-string (format "cat %s/.gitrepos" (expand-file-name "~")))
    (string-trim-right)
    (split-string)
    (funcall (lambda (repos) (completing-read "Open repo: " repos nil t)))
    (funcall (lambda (repo) (format "https://github.com/%s/%s" repo (if (t/prefix-arg-universal?) "pulls" ""))))
    (browse-url)))

;;; t-defuns :: diary sexp: is DATE the last day of the month
(defun t/diary-last-day-of-month (date)
  "Return `t` if DATE is the last day of the month.

  ORG-MODE:  * My Task
  SCHEDULED: <%%(diary-last-day-of-month date)>
  DIARY:  %%(diary-last-day-of-month date) Last Day of the Month

  See also:  (setq org-agenda-include-diary t)
  \(diary-last-day-of-month '(2 28 2017))"

  (require 'org-clock)
  (= (calendar-extract-day date)
     (calendar-last-day-of-month (calendar-extract-month date)
                                 (calendar-extract-year date))))

;;; t-defuns :: diary sexp: is DATE a friday
(defun t/diary-last-day-of-week ()
  "Return `t` if DATE is the last day of the week."
  (require 'org-clock)
  (= 5 ; friday
     (org-day-of-week (calendar-extract-day date)
                      (calendar-extract-month date)
                      (calendar-extract-year date))))

;;; t-defuns :: turn a github commit url into a t-package entry
(defun t/gh-to-package (url)
  "Convert provided `url' to a package installation declaration, and insert it."
  (interactive (list (read-string "GitHub commit url: " (thing-at-point 'url))))
  (unless (string-match "github\\.com/\\([^/]+\\)/\\([^/]+\\)/commit/\\([0-9a-f]+\\)" url) (user-error "Bad URL"))
  (insert
   (format "(t-package %s gh %S %S nil)"
           (match-string 2 url)
           (concat (match-string 1 url) "/" (match-string 2 url))
           (substring (match-string 3 url) 0 7))))

;;; t-defuns :: import env vars from a login zsh, update exec-path
(defun t/exec-path-from-shell ()
  "Import env vars from a login zsh and update `exec-path'."
  (interactive)
  (let ((lines (split-string (shell-command-to-string "zsh -lic 'env'") "\n" t)))
    (dolist (line lines)
      (when (string-match "\\`\\([^=]+\\)=\\(.*\\)\\'" line)
        (setenv (match-string 1 line) (match-string 2 line)))))
  (when-let ((path (getenv "PATH")))
    (setq exec-path (split-string path path-separator t))))

;;; t-defuns :: prefill the commit message in conventional-commit form
(defun t/conventional-commit-msg ()
  "https://www.conventionalcommits.org/en/v1.0.0/"
  (interactive)
  (with-current-buffer "COMMIT_EDITMSG"
    (when (and
           (file-exists-p (concat (t/project-root) "/products")) ;; repo contains ./products
           (looking-at "^$")) ;; empty first line
      (let ((type (completing-read "Type: " (s-split "|" "build|chore|ci|docs|feat|fix|perf|refactor|revert|style|test"))))
        (insert (format "%s: " type))
        (when-let ((paths (t/shell-command-to-string
                           (format "fd build.gradle.kts %s \
                                 | xargs dirname \
                                 | tr '/' '\n' \
                                 | sort -u \
                                 | grep -v '^$'"
                                   (t/project-root))))
                   (module (completing-read "Module: " (s-split "\n" paths))))
          (backward-char 2)
          (insert (format "(%s)" module))
          (end-of-line))
        (when-let* ((branch (t/shell-command-to-string "git branch --show-current"))
                    (_ (string-match "VA-\\([0-9]+\\)" branch))
                    (va (match-string 1 branch)))
          (insert (format "\n\nVA-%s" va))
          (previous-line 2)
          (end-of-line))))))

(add-hook
 'git-commit-setup-hook
 (defun t/insert-conventional-commit-msg ()
   (run-with-timer "0sec" nil 't/conventional-commit-msg)))

;;; t-defuns :: list the branches of the current repository
(defun t/git-branches ()
  "Branches of the current repository, the current one excluded."
  (let ((current (t/shell-command-to-string "git branch --show-current")))
    (seq-remove (lambda (branch)
                  (or (equal branch current)
                      (string-suffix-p "/HEAD" branch)))
                (split-string (t/shell-command-to-string
                               "git for-each-ref --format='%(refname:short)' \
                                  refs/heads refs/remotes")
                              "\n" t))))

;;; t-defuns :: apply the changes of a branch onto this one, unstaged
(defun t/git-apply-branch-changes (branch)
  "Apply everything BRANCH changed onto the current branch, unstaged.
The patch is the diff from the merge base of HEAD and BRANCH to
BRANCH, so a branch of many commits lands as one set of uncommitted
changes and none of its history comes along.  Run it from the main
branch to carry a branch's work over without its commits."
  (interactive
   (list (completing-read (format "Apply changes onto %s, from branch: "
                                  (t/shell-command-to-string "git branch --show-current"))
                          (t/git-branches) nil t)))
  (let* ((default-directory (file-name-as-directory (t/project-root)))
         (branch-arg (shell-quote-argument branch))
         ;; stderr lands in the output of `t/shell-command-to-string', so
         ;; drop it and let an empty result stand for the failure
         (base (t/shell-command-to-string
                (format "git merge-base HEAD %s 2>/dev/null" branch-arg))))
    (when (string-empty-p (t/shell-command-to-string
                           (format "git rev-parse --verify --quiet %s 2>/dev/null" branch-arg)))
      (user-error "No such branch: %s" branch))
    (when (string-empty-p base)
      (user-error "No merge base between HEAD and %s" branch))
    (let* ((range (format "%s %s" (shell-quote-argument base) branch-arg))
           (files (split-string (t/shell-command-to-string
                                 (format "git diff --name-only %s" range))
                                "\n" t))
           ;; --binary so images and the like survive the round trip
           (patch (format "git diff --binary %s" range)))
      (unless files
        (user-error "Nothing changed on %s since the merge base" branch))
      ;; --check first, so a patch that does not apply changes nothing
      (let ((err (t/shell-command-to-string
                  (format "%s | git apply --check - 2>&1" patch))))
        (unless (string-empty-p err)
          (user-error "Changes of %s do not apply: %s" branch err)))
      (let ((err (t/shell-command-to-string (format "%s | git apply - 2>&1" patch))))
        (unless (string-empty-p err)
          (user-error "git apply: %s" err)))
      (dolist (file files)
        (when-let* ((buffer (find-buffer-visiting (expand-file-name file))))
          (with-current-buffer buffer
            (unless (buffer-modified-p)
              (revert-buffer t t t)))))
      (message "Applied %d file%s from %s, unstaged"
               (length files) (if (= 1 (length files)) "" "s") branch))))

;; elisp eval in overlay
;;; t-defuns :: eval last sexp, show the result inline as an overlay
(defun t/eval-last-sexp-overlay (arg)
  "Eval last sexp and show result inline as overlay.
With prefix ARG, insert the result inline instead. =>."
  (interactive "P")
  (let ((arrow " ; => "))
    (if arg
        (let ((value (elisp--eval-last-sexp nil)))
          (insert arrow (format "%S" value)))
      (let* ((value (elisp--eval-last-sexp nil))
             (str (concat arrow (format "%S" value)))
             (ov (make-overlay (point) (point))))
        (when (bound-and-true-p t/eval-last-sexp-overlay--ov)
          (delete-overlay t/eval-last-sexp-overlay--ov))
        (setq-local t/eval-last-sexp-overlay--ov ov)
        (overlay-put ov 'after-string
                     (propertize str 'face 'font-lock-comment-face))
        (run-with-timer 6 nil (lambda (o) (delete-overlay o)) ov)))))
(global-set-key (kbd "C-x C-e") #'t/eval-last-sexp-overlay)

(provide 'init)

;;; init.el ends here
