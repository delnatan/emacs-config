;;; venv-manager.el --- Manage Python virtual environments -*- lexical-binding: t -*-

(require 'pythonic)

(defgroup venv-manager nil
  "Python virtual environment manager for Emacs."
  :group 'python)

(defcustom venv-manager-directories
  (list "~/.virtualenvs")
  "List of directories containing Python virtual environments."
  :type '(repeat directory)
  :group 'venv-manager)

(defcustom venv-manager-preactivate-hook nil
  "Hook run before a virtual environment is activated."
  :type 'hook
  :group 'venv-manager)

(defcustom venv-manager-postactivate-hook nil
  "Hook run after a virtual environment is activated."
  :type 'hook
  :group 'venv-manager)

(defcustom venv-manager-predeactivate-hook nil
  "Hook run before a virtual environment is deactivated."
  :type 'hook
  :group 'venv-manager)

(defcustom venv-manager-postdeactivate-hook nil
  "Hook run after a virtual environment is deactivated."
  :type 'hook
  :group 'venv-manager)

(defcustom venv-manager-auto-activate t
  "When non-nil, automatically use a uv .venv found for a Python buffer's file."
  :type 'boolean
  :group 'venv-manager)

(defcustom venv-manager-python-language-server 'ty
  "Language server `venv-manager-eglot-contact' starts for Python buffers.
Changing it affects servers started afterwards; run `eglot-shutdown' and
reopen a Python file to switch an existing project."
  :type '(choice (const :tag "ty (Astral)" ty)
                 (const :tag "basedpyright" basedpyright))
  :group 'venv-manager)

(defvar venv-manager-current-venv nil
  "Path to currently activated virtual environment.")

(defvar eshell-path-env)
(declare-function project-root "project" (project))

(defun venv-manager--get-bin-path (venv-path)
  "Get the bin directory path for VENV-PATH."
  (expand-file-name "bin" venv-path))

(defun venv-manager--update-paths (venv-path)
  "Update PATH-like variables to include VENV-PATH bin directory."
  (let* ((bin-path (venv-manager--get-bin-path venv-path))
         (path-separator (if (eq system-type 'windows-nt) ";" ":"))
         (path-entries (split-string (getenv "PATH") path-separator)))
    ;; Update exec-path
    (setq exec-path (cons bin-path (delete bin-path exec-path)))
    ;; Update PATH environment variable
    (setenv "PATH" (concat bin-path path-separator
                           (string-join (delete bin-path path-entries) path-separator)))
    ;; Update eshell-path-env
    (setq eshell-path-env (getenv "PATH"))
    ;; Set VIRTUAL_ENV environment variable
    (setenv "VIRTUAL_ENV" venv-path)))

(defun venv-manager--restore-paths (venv-path)
  "Remove VENV-PATH bin directory from PATH-like variables."
  (let* ((bin-path (venv-manager--get-bin-path venv-path))
         (path-separator (if (eq system-type 'windows-nt) ";" ":"))
         (path-entries (split-string (getenv "PATH") path-separator)))
    ;; Remove from exec-path
    (setq exec-path (delete bin-path exec-path))
    ;; Remove from PATH environment variable
    (setenv "PATH" (string-join (delete bin-path path-entries) path-separator))
    ;; Update eshell-path-env
    (setq eshell-path-env (getenv "PATH"))
    ;; Unset VIRTUAL_ENV
    (setenv "VIRTUAL_ENV" nil)))

(defun venv-manager--list-venvs ()
  "Get list of available virtual environments.
Returns an alist where key is the venv name and value is the full path.
Supports both traditional venvs (subdirectories with bin/python)
and uv workspace venvs (subdirectories containing .venv/bin/python)."
  (let ((venvs '()))
    (dolist (dir venv-manager-directories)
      (let ((expanded-dir (expand-file-name dir)))
        (when (file-directory-p expanded-dir)
          (dolist (venv (directory-files expanded-dir nil "^[^.]"))
            (let* ((venv-path (expand-file-name venv expanded-dir))
                   (uv-venv-path (expand-file-name ".venv" venv-path)))
              (when (file-directory-p venv-path)
                (cond
                 ;; Traditional venv: subdir itself contains bin/python
                 ((file-exists-p (expand-file-name "bin/python" venv-path))
                  (push (cons venv venv-path) venvs))
                 ;; UV workspace: subdir contains .venv/bin/python
                 ((file-exists-p (expand-file-name "bin/python" uv-venv-path))
                  (push (cons venv uv-venv-path) venvs)))))))))
    venvs))

;;;###autoload
(defun activate-venv (&optional venv-name)
  "Activate a Python virtual environment using pythonic.
If VENV-NAME is provided, activate that environment directly.
VENV-NAME can be either the name of the environment or its full path."
  (interactive)
  (let* ((venvs (venv-manager--list-venvs))
         (venv-path
          (cond
           ((and venv-name (file-directory-p venv-name)) venv-name)
           (venv-name (or (cdr (assoc venv-name venvs))
                          (error "Environment %s not found" venv-name)))
           (t (cdr (assoc (completing-read "Choose virtual environment: " venvs nil t)
                          venvs))))))
    
    ;; Deactivate current venv if one is active
    (when venv-manager-current-venv
      (deactivate-venv))
    
    ;; Run pre-activation hooks
    (run-hooks 'venv-manager-preactivate-hook)
    
    ;; Set the new environment
    (setq venv-manager-current-venv venv-path)
    (setq python-shell-virtualenv-root venv-path)
    
    ;; Update all path-related variables
    (venv-manager--update-paths venv-path)
    
    ;; Use pythonic for activation
    (pythonic-activate venv-path)
    
    ;; Run post-activation hooks
    (run-hooks 'venv-manager-postactivate-hook)
    
    (message "Activated virtual environment: %s" 
             (if venv-name venv-name (file-name-nondirectory venv-path)))))

;;;###autoload
(defun deactivate-venv ()
  "Deactivate the current virtual environment."
  (interactive)
  (when venv-manager-current-venv
    ;; Run pre-deactivation hooks
    (run-hooks 'venv-manager-predeactivate-hook)
    
    ;; Restore paths
    (venv-manager--restore-paths venv-manager-current-venv)
    
    ;; Use pythonic for deactivation
    (pythonic-deactivate)
    
    ;; Clear variables
    (setq python-shell-virtualenv-root nil)
    (setq venv-manager-current-venv nil)
    
    ;; Run post-deactivation hooks
    (run-hooks 'venv-manager-postdeactivate-hook)
    
    (message "Deactivated virtual environment")))

(defun venv-manager--find-project-venv (file)
  "Find a uv-style .venv for FILE by walking up its directory tree.
Returns the .venv directory path, or nil if none is found."
  (let* ((start-dir (file-name-directory (expand-file-name file)))
         (root (locate-dominating-file
                start-dir
                (lambda (dir)
                  (file-exists-p (expand-file-name ".venv/bin/python" dir))))))
    (when root
      (expand-file-name ".venv" root))))

(defun venv-manager--workspace-members (root)
  "Return the member directories of the uv workspace rooted at ROOT.
Reads `members' from the [tool.uv.workspace] table of ROOT's
pyproject.toml, resolving relative entries and globs against ROOT.
Returns nil if ROOT is not a uv workspace."
  (let ((pyproject (expand-file-name "pyproject.toml" root)))
    (when (file-readable-p pyproject)
      (with-temp-buffer
        (insert-file-contents pyproject)
        (when (re-search-forward "^\\[tool\\.uv\\.workspace\\]" nil t)
          (let ((table-end (save-excursion
                             (if (re-search-forward "^\\[" nil t)
                                 (point)
                               (point-max)))))
            (when (re-search-forward "^members[ \t]*=[ \t]*\\[" table-end t)
              (let ((list-end (save-excursion (search-forward "]" table-end t)))
                    members)
                (while (re-search-forward "[\"']\\([^\"']+\\)[\"']" list-end t)
                  (setq members
                        (nconc members
                               (file-expand-wildcards
                                (expand-file-name (match-string 1) root)))))
                members))))))))

(defun venv-manager--find-workspace-venv (dir)
  "Return the venv of a uv workspace that has DIR inside one of its members.
Only workspaces found by `venv-manager--list-venvs' are considered."
  (let ((dir (file-name-as-directory (file-truename dir))))
    (seq-some
     (lambda (entry)
       (let* ((venv (cdr entry))
              (root (file-name-directory (directory-file-name venv))))
         (when (seq-some (lambda (member)
                           (string-prefix-p
                            (file-name-as-directory (file-truename member)) dir))
                         (venv-manager--workspace-members root))
           venv)))
     (venv-manager--list-venvs))))

(defun venv-manager--project-venv (dir)
  "Return the venv that belongs to the project containing DIR, or nil.
A uv workspace that lists the project as a member wins over the
project's own .venv: members are developed together inside the
workspace, and a member's local .venv is incidental."
  (let ((dir (file-name-as-directory (expand-file-name dir))))
    (or (venv-manager--find-workspace-venv dir)
        (venv-manager--find-project-venv dir))))

(defun venv-manager--venv-for (dir)
  "Return the venv a language server for DIR should analyze against.
See `venv-manager--project-venv'; falls back to the venv activated with
`activate-venv', else nil."
  (or (venv-manager--project-venv dir)
      venv-manager-current-venv))

;;;###autoload
(defun venv-manager-eglot-contact (_interactive project)
  "Return the command eglot runs to start a Python server for PROJECT.
Intended as the contact in `eglot-server-programs'.  Starts
`venv-manager-python-language-server' with VIRTUAL_ENV set to the
project's venv: ty finds its environment only that way (it ignores the
`python.pythonPath' setting sent by
`venv-manager-eglot-workspace-configuration'), and VIRTUAL_ENV takes
precedence over a .venv in the project root."
  (let ((venv (venv-manager--venv-for (project-root project)))
        (server (pcase venv-manager-python-language-server
                  ('ty '("ty" "server"))
                  ('basedpyright '("basedpyright-langserver" "--stdio")))))
    (if venv
        `("env" ,(concat "VIRTUAL_ENV=" (expand-file-name venv)) ,@server)
      server)))

;;;###autoload
(defun venv-manager-eglot-workspace-configuration (_server)
  "Return eglot workspace settings pointing the language server at a venv.
Intended as the global value of `eglot-workspace-configuration'.  Eglot
calls it from a temp buffer whose `default-directory' is the project root
\(or the requesting file's directory), so a buffer-local value would never
be seen.  See `venv-manager--venv-for' for which venv is used."
  (let ((venv (venv-manager--venv-for default-directory)))
    `(:basedpyright (:analysis (:typeCheckingMode "standard"))
      ,@(when venv
          `(:python (:pythonPath ,(expand-file-name "bin/python" venv)))))))

(defun venv-manager-auto-activate-buffer ()
  "Buffer-locally configure the Python interpreter from the project's venv.
See `venv-manager--project-venv' for how the venv is found."
  (when (and venv-manager-auto-activate buffer-file-name)
    (let ((venv (venv-manager--project-venv
                 (file-name-directory buffer-file-name))))
      (when venv
        (setq-local python-shell-virtualenv-root venv)
        (setq-local python-shell-interpreter (expand-file-name "bin/python" venv))
        (setq-local exec-path (cons (expand-file-name "bin" venv) exec-path))))))

(add-hook 'python-mode-hook #'venv-manager-auto-activate-buffer -90)
(add-hook 'python-ts-mode-hook #'venv-manager-auto-activate-buffer -90)

(provide 'venv-manager)
;;; venv-manager.el ends here
