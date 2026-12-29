;; -*- lexical-binding: t -*-

;;; nav.el --- Nav stuff

;;; Commentary:

;;; Code:
(use-package perspective
	:ensure t
	:bind
	(("C-x C-b" . persp-list-buffers)
	 ("C-c k" . persp-kill))
	:custom
	((persp-mode-prefix-key nil)
	 (persp-suppress-no-prefix-key-warning t)
	 (persp-interactive-completion-function 'ivy-completing-read))
	:init
	(persp-mode))

(use-package which-key
  :ensure t
  :config
  (which-key-mode +1))

(use-package projectile
  :ensure t
	:demand t
	:bind (("C-c f" . projectile-find-file)
				 ("C-c s" . my/projectile-rg))
	;; https://github.com/joaotavora/eglot/discussions/1436
	:hook (after-init . projectile-mode))

(defun my/projectile-rg ()
	"Search the current projectile project with ripgrep."
	(interactive)
	(counsel-rg nil (projectile-acquire-root)))

(use-package magit
  :ensure t
  :hook (magit-status-mode . my/magit-register-project))

(defun my/magit-register-project ()
	"Add the repo shown in this magit status buffer to projectile's known projects."
	(when-let* ((root (projectile-project-root)))
		(projectile-add-known-project root)
		(projectile-save-known-projects)
		(recent-projects-refresh)))

;; Syntax-highlighted diffs in magit via the `delta' CLI.
;; Keeps a subtle add/remove tint instead of harsh green/red fills.
(use-package magit-delta
  :ensure t
  :after magit
  :hook (magit-mode . magit-delta-mode)
  :config
  (setq magit-delta-default-dark-faces t
        magit-delta-delta-args
        '("--max-line-distance" "0.6"
          "--true-color" "always"
          "--color-only")))

(use-package magit-todos
	:ensure t
	:after magit
	:config (magit-todos-mode 1))

;; (use-package dashboard
;;   :ensure t
;;   :init
;;   (setq dashboard-projects-backend 'projectile)
;;   :config
;;   (dashboard-setup-startup-hook))

(use-package avy
	:ensure t
	:bind (("C-'" . avy-goto-char-2)))

;; (use-package obsidian
;;   :ensure t
;;   :config
;;   (global-obsidian-mode t)
;;   (obsidian-backlinks-mode t)
;;   :custom
;;   (obsidian-directory "~/Documents/obsidian"))

;; Allow backups, but store away from source code
(setq backup-directory-alist '((".*" . "~/.config/emacs/backups")))
;; Allow lock files, but store in tmp away from source code
(setq lock-file-name-transforms
      '(("\\`/.*/\\([^/]+\\)\\'" "/var/tmp/\\1" t)))

(setq auto-save-file-name-transforms
      '(("\\`/.*/\\([^/]+\\)\\'" "/var/tmp/\\1" t)))

(defun init-config-edit ()
  "Shortcut to edit init.el."
  (interactive)
  (find-file user-init-file))

(defun launch-tidal (&optional file)
	"Launch supercollider with superdirt and launch a tidal server for FILE."
	(interactive)
	(persp-switch "tidal")
	(make-directory "~/projects/tidal/" t)
	(let ((default-directory "~/projects/tidal/")
				(tidal-entrypoint (or file "entry.tidal")))
		(unless (comint-check-proc "*superdirt*")
			(let ((proc (get-buffer-process
									 (make-comint-in-buffer "superdirt" "*superdirt*" "superdirt")))
						(deadline (+ (float-time) 30)))
				(while (and (< (float-time) deadline)
										(not (with-current-buffer "*superdirt*"
													 (save-excursion
														 (goto-char (point-min))
														 (search-forward "SuperDirt: listening" nil t)))))
					(accept-process-output proc 0.5))))

		(find-file tidal-entrypoint)
		(tidal-start-haskell)

		(delete-other-windows)
		(split-window-horizontally)

		;; tidal on left
		(switch-to-buffer tidal-entrypoint)

		;; superdirt top right, tidal server bottom right
		(other-window 1)
		(split-window-vertically)
		(switch-to-buffer "*superdirt*")
		(other-window 1)
		(switch-to-buffer "*tidal*")

		;; back to tidal
		(other-window 1)))

(global-set-key (kbd "C-M-t") 'launch-tidal)

(defun /delete-window (&optional window)
	"Like `delete-window', but also allow deleting a frame's main window
when only side windows would
remain. Normally Emacs refuses to delete the main window in that case
since side windows require one, so this clears the `window-side'
parameter of any side windows first when WINDOW is the main window."
	(interactive)
	(let ((window (or window (selected-window))))
		(when (eq window (window-main-window))
			(dolist (w (window-list nil 'no-minibuf))
				(when (window-parameter w 'window-side)
					(set-window-parameter w 'window-side nil)
					(set-window-parameter w 'window-slot nil))))
		(delete-window window)))

(global-set-key (kbd "C-x 0") #'/delete-window)
(global-set-key (kbd "C-c r") #'split-window-right)
(global-set-key (kbd "C-c b") #'split-window-below)
(global-set-key (kbd "C-c x") #'/delete-window)
(global-set-key (kbd "C-c o") #'delete-other-windows)

(defun /project-git-repo-branch (root)
	"Return (REPO . BRANCH) for git project ROOT, or nil if unknown.
Reads .git and HEAD directly rather than running git, so it is cheap
and works for a worktree whose files are already gone. Remote ROOTs are
only read when their connection is already up."
	(let* ((root (file-name-as-directory (expand-file-name root)))
				 (dotgit (concat root ".git")))
		(when (and (or (not (file-remote-p root)) (file-remote-p root nil t))
							 (file-exists-p dotgit))
			(let* ((linked (not (file-directory-p dotgit)))
						 (gitdir (if linked
												 (with-temp-buffer
													 (insert-file-contents dotgit)
													 (when (re-search-forward "^gitdir: \\(.+\\)$" nil t)
														 (expand-file-name (match-string 1) root)))
											 dotgit))
						 (repo-dir (if linked
													 ;; GITDIR is REPO/.git/worktrees/NAME.
													 (and gitdir (file-name-directory
																				(directory-file-name
																				 (file-name-directory
																					(directory-file-name
																					 (file-name-directory gitdir))))))
												 root))
						 (head (and gitdir (concat (file-name-as-directory gitdir) "HEAD")))
						 (branch (when (and head (file-exists-p head))
											 (with-temp-buffer
												 (insert-file-contents head)
												 (if (looking-at "ref: refs/heads/\\(.+\\)$")
														 (match-string 1)
													 (buffer-substring (point) (min (point-max) (+ (point) 7))))))))
				(when repo-dir
					(cons (file-name-nondirectory (directory-file-name repo-dir)) branch))))))

(defvar /remote-persp-name-cache (make-hash-table :test #'equal)
	"Last `my/project-persp-name' result for each remote root.")

(defun my/project-persp-name (root)
	"Perspective name for project ROOT: [HOST:]REPO[:BRANCH].
HOST is the short host if remote. BRANCH is left off when it is main.
REPO is cut to 12 chars and BRANCH to 7; BRANCH drops any \"prefix/\" first."
	(let* ((host (file-remote-p root 'host))
				 (rb (/project-git-repo-branch root))
				 (repo (and rb (truncate-string-to-width (car rb) 12)))
				 (name (cond
								((not (cdr rb)) (projectile-project-name root))
								((equal (cdr rb) "main") repo)
								(t (format "%s:%s" repo
													 (truncate-string-to-width
														(car (last (split-string (cdr rb) "/"))) 7))))))
		(if host
				(let ((full (format "%s:%s" (car (split-string host "\\.")) name)))
					(when rb
						(puthash (file-name-as-directory root) full /remote-persp-name-cache))
					full)
			name)))

(defun /project-persp-name-offline (root)
	"Like `my/project-persp-name', but never touches a remote ROOT.
Uses the last name computed for ROOT, else HOST:DIRNAME."
	(if-let* ((host (file-remote-p root 'host)))
			(or (gethash (file-name-as-directory root) /remote-persp-name-cache)
					(format "%s:%s" (car (split-string host "\\."))
									(file-name-nondirectory (directory-file-name root))))
		(my/project-persp-name root)))

(defun open-project-sessions (root &optional agent background)
	"Land on project ROOT in a new perspective with an agent.
Opens an agent session in ROOT as the only window via AGENT (a function
called with no arguments, the host's default agent — see
`my/ghostel-default-agent' — by default). Also
records ROOT as a known projectile project. If the current perspective
is still the initial \"main\" one (i.e. this is the first project
launched), renames it to the project name instead of switching to a new
perspective, so launching from the startup projects list doesn't leave
an empty \"main\" perspective cluttering the list.

With BACKGROUND non-nil, set the project's perspective up without
switching to it: the current perspective and window layout are left
untouched, and the new perspective waits in the background to be
switched to later."
	(setq root (file-name-as-directory (expand-file-name root)))
	(projectile-add-known-project root)
	(projectile-save-known-projects)
	(let* ((default-directory root)
				 (name (my/project-persp-name root))
				 (setup (lambda ()
									(let ((default-directory root))
										(funcall (or agent (my/ghostel-agent-fn)))
										(delete-other-windows)))))
		(cond
		 (background
			;; `with-perspective' creates NAME if needed, runs the setup inside
			;; it, then restores the caller's perspective and window layout.
			(with-perspective name (funcall setup)))
		 ((equal (persp-current-name) persp-initial-frame-name)
			(persp-rename name)
			(funcall setup))
		 (t
			(persp-switch name)
			(funcall setup)))))

(defun open-project (&optional project-path)
	"Switch to a project in a new perspective with the default agent
\(see `my/ghostel-default-agent').
If PROJECT-PATH is non-nil, switch directly to that project root;
otherwise prompt among known projectile projects, or any typed path
\(e.g. /ssh:host:/path/to/repo/)."
	(interactive)
	(open-project-sessions
	 (or project-path
			 (completing-read "Switch to project: " projectile-known-projects))))

(defun open-project-claude (&optional project-path)
	"Switch to a project in a new perspective with claude.
If PROJECT-PATH is non-nil, switch directly to that project root;
otherwise prompt among known projectile projects, or any typed path
\(e.g. /ssh:host:/path/to/repo/)."
	(interactive)
	(open-project-sessions
	 (or project-path
			 (completing-read "Switch to project: " projectile-known-projects))
	 #'my/ghostel-claude))

(defun open-project-sessions-magit (root)
	"Land on project ROOT in a new perspective with ghostel + magit.
Opens a ghostel terminal in ROOT in one vertical pane, and `magit-status'
for ROOT in another vertical pane. Also records ROOT as a known
projectile project. If the current perspective is still the initial
\"main\" one (i.e. this is the first project launched), renames it
to the project name instead of switching to a new perspective, so
launching from the startup projects list doesn't leave an empty
\"main\" perspective cluttering the list."
	(setq root (file-name-as-directory (expand-file-name root)))
	(projectile-add-known-project root)
	(projectile-save-known-projects)
	(let ((default-directory root)
				(name (my/project-persp-name root)))
		(if (equal (persp-current-name) persp-initial-frame-name)
				(persp-rename name)
			(persp-switch name))
		(delete-other-windows)
		(ghostel-project)
		(split-window-right)
		(other-window 1)
		(let ((magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1))
			(magit-status root))))

(defun open-project-magit (&optional project-path)
	"Switch to a project in a new perspective with ghostel + magit panes.
If PROJECT-PATH is non-nil, switch directly to that project root;
otherwise prompt among known projectile projects."
	(interactive)
	(open-project-sessions-magit
	 (or project-path
			 (completing-read "Switch to project: " projectile-known-projects nil t))))

(defun open-scratch-workspace (name)
	"Open a new perspective NAME with a scratch buffer and a ghostel shell in ~."
	(interactive
	 (list (read-string "Workspace name: "
											(let ((n 1) (name "scratch"))
												(while (member name (persp-names))
													(setq name (format "scratch<%d>" (cl-incf n))))
												name))))
	(persp-switch name)
	(delete-other-windows)
	(persp-switch-to-scratch-buffer)
	(split-window-right)
	(other-window 1)
	(let ((default-directory (expand-file-name "~/")))
		(ghostel '(4))))

(defvar projectile-worktree-dir-overrides
	'(("~/dev/app/" . "../"))
	"Alist of (PROJECT-ROOT . RELATIVE-DIR) overriding where
`projectile-create-worktree' puts new worktrees for PROJECT-ROOT.
RELATIVE-DIR is resolved against PROJECT-ROOT, so \"../\" makes
worktrees siblings of the project root instead of nesting them in
\"worktrees/\" (the default when a project has no entry here).
E.g.: (add-to-list \\='projectile-worktree-dir-overrides
                    \\='(\"~/projects/foo/\" . \"../\"))")

(defun /project-worktree-dir (root)
	"Return the worktree parent directory (relative to ROOT) for ROOT."
	(or (cdr (assoc root projectile-worktree-dir-overrides #'file-equal-p))
			"worktrees/"))

(defun /ensure-worktrees-gitignored (root)
	"Add a worktrees/ line to ROOT's .gitignore if it isn't already there."
	(let ((gitignore (expand-file-name ".gitignore" root)))
		(unless (and (file-exists-p gitignore)
								 (with-temp-buffer
									 (insert-file-contents gitignore)
									 (goto-char (point-min))
									 (re-search-forward "^worktrees/?$" nil t)))
			(with-temp-buffer
				(when (file-exists-p gitignore)
					(insert-file-contents gitignore))
				(goto-char (point-max))
				(unless (or (bobp) (bolp))
					(insert "\n"))
				(insert "worktrees/\n")
				(write-region (point-min) (point-max) gitignore)))))

(defvar projectile-worktree-script-overrides
	'(("~/dev/app/" "~/dev/app/.claude/setup-worktree.sh" "--frontend"))
	"Alist of (PROJECT-ROOT SCRIPT-PATH EXTRA-ARGS...). When set for a
project, `projectile-create-worktree' runs SCRIPT-PATH with the worktree
name and then EXTRA-ARGS as arguments, instead of running `git worktree
add' directly.
The script is responsible for creating the worktree at the path
`/project-worktree-dir' would compute.
E.g.: (add-to-list \\='projectile-worktree-script-overrides
                    \\='(\"~/dev/app/\" \"~/dev/app/.claude/setup-worktree.sh\" \"--frontend\"))")

(defun /project-worktree-script (root)
	"Return (SCRIPT . EXTRA-ARGS) for ROOT, or nil if it has none.
SCRIPT is absolute. Expands \"~\" because `make-process' runs the command
directly, with no shell. An unexpanded tilde reaches the program as a
literal directory."
	(let ((entry (cdr (assoc root projectile-worktree-script-overrides #'file-equal-p))))
		(and entry (cons (expand-file-name (car entry)) (cdr entry)))))

(defun /project-root ()
	"Resolve the current project root, erroring clearly if there is none.
Retries once after `projectile-invalidate-cache' — a directory visited
before it had a .git (e.g. a brand new project) leaves a stale nil
cached for it, which would otherwise surface as a cryptic
wrong-type-argument deeper in the worktree commands."
	(or (projectile-project-root)
			(progn (projectile-invalidate-cache nil)
						 (projectile-project-root))
			(user-error "Not inside a recognized projectile project")))

(defvar /worktree-setup-buffer-prefix "*worktree-setup"
	"Prefix for buffers collecting output of asynchronous worktree setup.
Each `projectile-create-worktree' call gets its own uniquely named
buffer built from this prefix and the worktree name, so several setups
can run concurrently without clobbering each other.")

(defvar /worktree-setup-nice-prefix '("nice" "-n" "10")
	"Command prefix that lowers the priority of the worktree setup.
Set to nil to run the setup at normal priority. Setup jobs such as
`uv sync' or `npm ci' saturate CPU and disk, which makes the whole
machine feel slow; running them niced keeps the machine usable.")

(defun projectile-create-worktree (&optional root)
	"Create a git worktree for ROOT (default: current project) and open it.
Creates a new branch and worktree named by prompt, under the directory
given by `/project-worktree-dir' (nested \"worktrees/\" by default, or
a per-project override such as \"../\"). When the worktree lands
inside ROOT, also ensures worktrees/ is gitignored there. If
`projectile-worktree-script-overrides' has an entry for ROOT, that
script is run (with NAME and the entry's extra arguments) instead of
`git worktree add'.

Also prompts for an initial PROMPT that is sent to the coding agent so
it can start working right away (leave it empty for none). The agent is
the host's default (see `my/ghostel-default-agent'); with a prefix
argument, prompt to pick a different one.

The setup runs asynchronously, so Emacs stays usable while it works, and
several creates can run concurrently since each gets its own output
buffer (see `/worktree-setup-buffer-prefix'). On success the worktree's
perspective is set up in the background via `open-project-sessions'
without stealing focus; on failure the output buffer is shown."
	(interactive)
	(let* ((root (file-name-as-directory (or root (/project-root))))
				 (name (read-string "Worktree name: "))
				 (prompt (read-string "Initial prompt for agent (empty for none): "))
				 (agent-fn (my/ghostel-agent-fn
											 (and current-prefix-arg
												 (completing-read "Agent: " '("claude" "opencode") nil t
															 nil nil (my/ghostel-default-agent-on-host)))))
				 (worktrees-dir (expand-file-name (/project-worktree-dir root) root))
				 ;; NAME is the branch and may contain slashes (e.g. jr/do-a-thing).
				 ;; The directory uses dashes instead, as setup-worktree.sh does.
				 (wt-path (expand-file-name (replace-regexp-in-string "/" "-" name)
																		worktrees-dir))
				 (script-entry (/project-worktree-script root))
				 (script (car script-entry))
				 (buf-name (generate-new-buffer-name
										(format "%s: %s*" /worktree-setup-buffer-prefix name)))
				 (buffer (get-buffer-create buf-name)))
		(when (string-prefix-p (expand-file-name root) (expand-file-name wt-path))
			(/ensure-worktrees-gitignored root))
		(when (and script (not (file-executable-p script)))
			(user-error "Worktree script %s is not executable" script))
		(let* ((label (if script script "git worktree add"))
					 (command (append /worktree-setup-nice-prefix
														(if script
																(cons (file-local-name script) (cons name (cdr script-entry)))
															(list "git" "worktree" "add" (file-local-name wt-path) "-b" name)))))
			(with-current-buffer buffer
				(let ((inhibit-read-only t))
					(erase-buffer))
				(setq default-directory root)
				(insert (format "$ %s\n" (mapconcat #'shell-quote-argument command " "))))
			;; `make-process' runs in the caller's `default-directory', which
			;; is not ROOT when called from outside the project (e.g. *Projects*).
			(let ((default-directory root))
				(make-process
				 :name "worktree-setup"
				 :buffer buffer
				 :command command
				 :file-handler t
				 :noquery t
				 :connection-type 'pipe
				 :sentinel
				 (lambda (proc _event)
					 (unless (process-live-p proc)
						 (if (and (eq (process-status proc) 'exit)
											(zerop (process-exit-status proc)))
								 (progn
									 (message "Worktree %s ready (in the background)" name)
									 (open-project-sessions
										wt-path
										(lambda () (funcall agent-fn nil prompt))
										t))
							 (message "%s failed (see %s)" label buf-name)
							 (pop-to-buffer (process-buffer proc)))))))
			(message "Creating worktree %s in the background (output in %s)..."
							 name buf-name))))

(defun /project-worktree-list (root)
	"Return git worktree paths for the repo at ROOT, main tree first."
	(let (paths (default-directory root) (remote (or (file-remote-p root) "")))
		(with-temp-buffer
			(process-file "git" nil t nil "worktree" "list" "--porcelain")
			(goto-char (point-min))
			(while (re-search-forward "^worktree \\(.+\\)$" nil t)
				(push (concat remote (match-string 1)) paths)))
		(nreverse paths)))

(defun /project-worktree-split (root)
	"Return (MAIN . OTHERS) for the repo at ROOT.
MAIN is the main working tree. OTHERS are the linked worktrees. All
paths are expanded directory names."
	(let ((all (mapcar (lambda (p) (file-name-as-directory (expand-file-name p)))
										 (/project-worktree-list root))))
		(cons (car all) (cdr all))))

(defun projectile-delete-worktree (&optional root)
	"Remove one of the git worktrees of ROOT (default: current project).
Prompts among worktrees (excluding the main working tree), then deletes
the selected one with `/delete-worktree'."
	(interactive)
	(let* ((split (/project-worktree-split
								 (file-name-as-directory (or root (/project-root)))))
				 (main (car split))
				 (others (cdr split)))
		(unless others
			(user-error "No worktrees to delete for %s" main))
		(/delete-worktree main (completing-read "Delete worktree: " others nil t))))

(defun /delete-worktree (main wt-path)
	"Delete worktree WT-PATH of the repo whose main working tree is MAIN.
Asks for confirmation in the minibuffer first. Removes the worktree via
`git worktree remove --force' (modified and untracked files are
deleted too), deletes its branch if merged, and cleans up its
perspective and known-projects entry.

The removal runs asynchronously (and niced, see
`/worktree-setup-nice-prefix'), so Emacs stays usable while git
deletes the files. Output goes to its own buffer; on failure that
buffer is shown."
	(let ((wt-name (file-name-nondirectory (directory-file-name wt-path))))
		(when (yes-or-no-p (format "Delete worktree %s (uncommitted changes are lost)? " wt-path))
			(let* ((default-directory main)
						 (persp-name (my/project-persp-name wt-path))
						 ;; The branch can differ from the directory name
						 ;; (jr/do-a-thing lives in jr-do-a-thing), so ask git.
						 (branch (string-trim
											(shell-command-to-string
											 (format "git -C %s branch --show-current"
															 (shell-quote-argument (file-local-name wt-path))))))
						 (command (append /worktree-setup-nice-prefix
															(list "git" "worktree" "remove" "--force"
																		(file-local-name wt-path))))
						 (buf-name (generate-new-buffer-name
												(format "*worktree-delete: %s*" wt-name)))
						 (buffer (get-buffer-create buf-name)))
				(with-current-buffer buffer
					(setq default-directory main)
					(insert (format "$ %s\n" (mapconcat #'shell-quote-argument command " "))))
				(make-process
				 :name "worktree-delete"
				 :buffer buffer
				 :command command
				 :file-handler t
				 :noquery t
				 :connection-type 'pipe
				 :sentinel
				 (lambda (proc _event)
					 (unless (process-live-p proc)
						 (if (and (eq (process-status proc) 'exit)
											(zerop (process-exit-status proc)))
								 (let ((default-directory main))
									 (unless (string-empty-p branch)
										 (process-file "git" nil nil nil "branch" "-d" branch))
									 (projectile-remove-known-project
										(file-name-as-directory (abbreviate-file-name wt-path)))
									 (projectile-save-known-projects)
									 (let ((persp persp-name))
										 (when (member persp (persp-names))
											 (persp-kill persp)))
									 (kill-buffer (process-buffer proc))
									 (recent-projects-refresh)
									 (message "Deleted worktree %s" wt-path))
							 (message "git worktree remove failed (see %s)" buf-name)
							 (pop-to-buffer (process-buffer proc))))))
				(message "Deleting worktree %s in the background (output in %s)..."
								 wt-path buf-name)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Recent-projects startup buffer
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar recent-projects-buffer-name "*Projects*")

(define-derived-mode recent-projects-mode special-mode "RecentProjects"
	"Major mode for the recent projects landing buffer."
	(setq-local cursor-type 'box
							truncate-lines t))

(defun recent-projects--open-at-point ()
	"Open the project on the current line with ghostel + magit panes."
	(interactive)
	(let ((path (get-text-property (line-beginning-position) 'project-path)))
		(when path
			(open-project-magit path))))

(defun recent-projects--open-at-point-agent ()
	"Open the project on the current line with the default agent."
	(interactive)
	(let ((path (get-text-property (line-beginning-position) 'project-path)))
		(when path
			(open-project path))))

(defun recent-projects--open-at-point-claude ()
	"Open the project on the current line with claude."
	(interactive)
	(let ((path (get-text-property (line-beginning-position) 'project-path)))
		(when path
			(open-project-claude path))))

(defun recent-projects--delete-worktree-at-point ()
	"Delete the worktree of the project on the current line.
If the project is a linked worktree, delete it directly. If it is a main
working tree, prompt among its worktrees. Asks for confirmation first."
	(interactive)
	(let ((path (get-text-property (line-beginning-position) 'project-path)))
		(unless path
			(user-error "No project on this line"))
		(let* ((path (file-name-as-directory (expand-file-name path)))
					 (main (car (/project-worktree-split path))))
			(unless main
				(user-error "%s is not a git repository" path))
			(if (file-equal-p path main)
					(projectile-delete-worktree path)
				(/delete-worktree main path)))))

(defun recent-projects--create-worktree-at-point ()
	"Create a new worktree for the project on the current line.
If the project is a linked worktree, use its main working tree as the
root, so per-project overrides apply and worktrees do not nest. With a
prefix argument, prompt for the agent (see `projectile-create-worktree')."
	(interactive)
	(let ((path (get-text-property (line-beginning-position) 'project-path)))
		(unless path
			(user-error "No project on this line"))
		(let ((main (car (/project-worktree-split
											(file-name-as-directory (expand-file-name path))))))
			(unless main
				(user-error "%s is not a git repository" path))
			(projectile-create-worktree main))))

(define-key recent-projects-mode-map (kbd "RET") #'recent-projects--open-at-point)
(define-key recent-projects-mode-map (kbd "w")   #'recent-projects--create-worktree-at-point)
(define-key recent-projects-mode-map (kbd "d")   #'recent-projects--delete-worktree-at-point)
(define-key recent-projects-mode-map (kbd "k")   #'recent-projects--delete-worktree-at-point)
(define-key recent-projects-mode-map (kbd "c")   #'recent-projects--open-at-point-claude)
(define-key recent-projects-mode-map (kbd "a")   #'recent-projects--open-at-point-agent)
(define-key recent-projects-mode-map (kbd "n")   #'next-line)
(define-key recent-projects-mode-map (kbd "p")   #'previous-line)
(define-key recent-projects-mode-map (kbd "g")   #'recent-projects-show)
(define-key recent-projects-mode-map (kbd "q")   #'quit-window)

(defun recent-projects-refresh ()
	"Re-render the projects buffer if it exists, keeping point's line."
	(when-let* ((buf (get-buffer recent-projects-buffer-name)))
		(with-current-buffer buf
			(let ((line (line-number-at-pos)))
				(recent-projects--render)
				(goto-char (point-min))
				(forward-line (1- line))))))

(defun recent-projects-show ()
	"Show a buffer listing recent projectile projects.
Point starts on the row of the project containing the current buffer."
	(interactive)
	(let ((dir default-directory))
		(switch-to-buffer (recent-projects--render))
		(recent-projects--goto-project-of dir)))

(defun recent-projects--goto-project-of (dir)
	"Move point to the row whose project path is the longest prefix of DIR.
Compares strings only, so remote paths are never dialed out."
	(let ((norm (lambda (p) (file-name-as-directory
														(if (file-remote-p p) p (expand-file-name p)))))
				best best-len)
		(setq dir (funcall norm dir))
		(save-excursion
			(goto-char (point-min))
			(while (not (eobp))
				(when-let* ((path (get-text-property (point) 'project-path))
										(p (funcall norm path))
										((string-prefix-p p dir))
										((> (length p) (or best-len 0))))
					(setq best (point) best-len (length p)))
				(forward-line 1)))
		(when best (goto-char best))))

(defun recent-projects--project-info (path)
	"Return (REPO LABEL MAINP) for project PATH, for the grouped list.
REPO is the project's repo basename (the grouping key), or the directory
basename as a fallback. LABEL identifies this working tree within the repo:
its branch, the worktree name, or \"main\" for the primary tree. MAINP is
t for the primary working tree, nil for a worktree. Reads local .git only;
remote roots use the cached name and the path, and are never dialed out."
	(if (file-remote-p path 'host)
		(let* ((cached (gethash (file-name-as-directory path)
								/remote-persp-name-cache))
				 (parts (when cached (split-string cached ":")))
				 (lp (file-local-name path))
				 (wt (and (not parts) (string-match "/worktrees/" lp)))
				 (repo (if (and parts (> (length parts) 1)) (nth 1 parts)
						 (if wt (file-name-nondirectory
											 (directory-file-name (substring lp 0 (match-beginning 0))))
									 (file-name-nondirectory (directory-file-name lp)))))
				 (label (if (and parts (> (length parts) 2)) (nth 2 parts)
							 (if wt (file-name-nondirectory
													(directory-file-name (substring lp (match-end 0))))
										 "main")))
				 (mainp (not (or (and parts (> (length parts) 2)) wt))))
			(list repo label mainp))
		(let* ((rb (/project-git-repo-branch path))
				 (repo (or (and rb (car rb))
							 (file-name-nondirectory (directory-file-name path))))
				 (label (or (and rb (cdr rb)) "main"))
				 (mainp (if rb (file-directory-p (concat (file-name-as-directory path) ".git"))
										 t)))
			(list repo label mainp))))

(defun recent-projects--group (paths)
	"Cluster PATHS by project (repo basename), preserving first-seen order.
Returns a list of (REPO . ROWS); ROWS is a list of (LABEL PATH MAINP) with
the primary working tree first, then worktrees alphabetically by LABEL."
	(let ((by-repo (make-hash-table :test 'equal))
			 (order '()))
		(dolist (path paths)
			(let* ((info (recent-projects--project-info path))
					 (repo (nth 0 info)))
				(puthash repo
							 (append (gethash repo by-repo nil)
										 (list (list (nth 1 info) path (nth 2 info))))
							 by-repo)
				(unless (member repo order) (push repo order))))
		(mapcar
		 (lambda (repo)
			(cons repo
					 (sort (copy-sequence (gethash repo by-repo))
						   (lambda (a b)
							 (cond ((and (nth 2 a) (not (nth 2 b))) t)
									 ((and (nth 2 b) (not (nth 2 a))) nil)
									 (t (string< (nth 0 a) (nth 0 b))))))))
		 (nreverse order))))

(defun recent-projects--render ()
	"Fill the projects buffer and return it."
	(require 'projectile)
	;; `projectile-known-projects' is normally loaded when `projectile-mode'
	;; turns on (after-init-hook). This buffer renders earlier than that via
	;; `initial-buffer-choice', so make sure the list is populated.
	(when (fboundp 'projectile-load-known-projects)
		(projectile-load-known-projects))
	(when (fboundp 'projectile-cleanup-known-projects)
		(projectile-cleanup-known-projects))
	(let ((buf (get-buffer-create recent-projects-buffer-name)))
		(with-current-buffer buf
			(let ((inhibit-read-only t))
				(erase-buffer)
				(insert (propertize "Recent projects\n\n"
														 'face '(:height 1.4 :weight bold)))
				(insert (propertize (format "  RET open (ghostel+magit)  ·  a open (default: %s)  ·  c open (claude)  ·  w new worktree  ·  d/k delete worktree  ·  n/p move  ·  g refresh  ·  q quit\n\n"
																			(my/ghostel-default-agent-on-host))
														 'face 'shadow))
				(let ((projects (and (boundp 'projectile-known-projects)
														 projectile-known-projects)))
					(if (null projects)
							(insert "  (no known projects yet — C-M-o to add one)\n")
						(dolist (g (recent-projects--group projects))
							(let* ((repo (car g))
										 (rows (cdr g))
										 (width (apply #'max (mapcar (lambda (r) (length (nth 0 r))) rows))))
								(insert (propertize (format "  %s\n" repo)
																			'face 'font-lock-keyword-face))
								(dolist (row rows)
									(let ((label (nth 0 row))
											 (path (nth 1 row)))
										(insert (propertize
												(concat "    "
														(propertize label 'face 'font-lock-function-name-face)
														(make-string (max 0 (- width (length label))) ? )
														"  "
														(propertize (if (file-remote-p path) path
																				(abbreviate-file-name path))
																				'face 'shadow)
														"\n")
												 'project-path path)))))))))
			(recent-projects-mode)
			(goto-char (point-min))
			(forward-line 3))
		buf))

;; Show the projects buffer at startup instead of *scratch*
(setq initial-buffer-choice
			(lambda ()
				(recent-projects-show)
				(get-buffer recent-projects-buffer-name)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Workspaces sidebar
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar workspaces-sidebar-buffer-name "*Workspaces*")

(defvar workspaces-sidebar-width 25)

(defvar workspaces-sidebar--visible nil
	"Non-nil when the sidebar should be shown in every perspective.")

(defvar workspaces-sidebar-mode-map (make-sparse-keymap))
(define-key workspaces-sidebar-mode-map (kbd "n")   #'next-line)
(define-key workspaces-sidebar-mode-map (kbd "p")   #'previous-line)
(define-key workspaces-sidebar-mode-map (kbd "RET") #'workspaces-sidebar-leave)
(define-key workspaces-sidebar-mode-map (kbd "k")   #'workspaces-sidebar-kill-at-point)
(define-key workspaces-sidebar-mode-map (kbd "c")   #'workspaces-sidebar-close-at-point)
(define-key workspaces-sidebar-mode-map (kbd "g")   #'workspaces-sidebar-refresh)
(define-key workspaces-sidebar-mode-map (kbd "q")   #'workspaces-sidebar-toggle)
(define-key workspaces-sidebar-mode-map (kbd "N")   #'open-scratch-workspace)

(define-derived-mode workspaces-sidebar-mode special-mode "Workspaces"
	"Side pane listing open perspectives. Moving point switches to the one on the line."
	(setq-local cursor-type nil
							truncate-lines t
							mode-line-format nil)
	(setq-local hl-line-sticky-flag nil)
	(hl-line-mode 1)
	(add-hook 'post-command-hook #'workspaces-sidebar--follow-point nil t))

(defvar-local workspaces-sidebar--focus-cookies nil)

(defun workspaces-sidebar--update-focus (&rest _)
	"Use the theme's `region' and `highlight' faces in the sidebar while it is selected."
	(when-let* ((buf (get-buffer workspaces-sidebar-buffer-name)))
		(with-current-buffer buf
			(let ((focused (eq (window-buffer (selected-window)) buf)))
				(unless (eq focused (and workspaces-sidebar--focus-cookies t))
					(mapc #'face-remap-remove-relative workspaces-sidebar--focus-cookies)
					(setq workspaces-sidebar--focus-cookies nil)
					;; solaire's remaps take precedence over ours, so it's off while focused
					(when (fboundp 'solaire-mode)
						(if focused (turn-off-solaire-mode) (turn-on-solaire-mode)))
					(when focused
						(setq workspaces-sidebar--focus-cookies
									(list (face-remap-add-relative 'default 'region)
												(face-remap-add-relative 'hl-line 'highlight)))))))))

(add-hook 'window-selection-change-functions #'workspaces-sidebar--update-focus)

(defun workspaces-sidebar--window ()
	(get-buffer-window workspaces-sidebar-buffer-name))

(defun workspaces-sidebar--render ()
	"Fill the sidebar buffer, put point on the current perspective, return it."
	(let ((buf (get-buffer-create workspaces-sidebar-buffer-name))
				(current (persp-current-name))
				active-pos)
		(with-current-buffer buf
			(unless (derived-mode-p 'workspaces-sidebar-mode)
				(workspaces-sidebar-mode))
			(let ((inhibit-read-only t))
				(erase-buffer)
				(insert (propertize " Workspaces\n" 'face '(:weight bold)))
				(dolist (name (persp-names))
					(let ((activep (equal name current))
								(pending (if (fboundp 'agent-idle-notifications-count)
														 (agent-idle-notifications-count name)
													 0)))
						(when activep (setq active-pos (point)))
						(insert (propertize
										 (concat (if activep " ▶ " "   ")
														 (propertize name 'face (if activep
																												'(:inherit font-lock-keyword-face :weight bold)
																											'default))
														 (if (> pending 0)
																 (propertize (format " ●%d" pending)
																						 'face '(:inherit error :weight bold))
															 "")
														 "\n")
										 'persp-name name)))))
			(goto-char (or active-pos (point-min)))
			(when-let* ((win (get-buffer-window buf t)))
				(set-window-point win (point))))
		buf))

(defun workspaces-sidebar--display ()
	"Show the sidebar in a left side window of the current perspective."
	(display-buffer-in-side-window
	 (workspaces-sidebar--render)
	 `((side . left)
		 (slot . 0)
		 (window-width . ,workspaces-sidebar-width)
		 (preserve-size . (t . nil))
		 (dedicated . t)
		 (window-parameters . ((no-delete-other-windows . t)
													 (no-other-window . t))))))

(defun workspaces-sidebar-refresh ()
	"Re-render the sidebar, and show or hide it to match `workspaces-sidebar--visible'."
	(interactive)
	(let ((win (workspaces-sidebar--window)))
		(cond
		 (workspaces-sidebar--visible (workspaces-sidebar--display))
		 (win (delete-window win)))))

(defun workspaces-sidebar-toggle ()
	"Show the workspaces sidebar and focus it, or hide it if it has focus."
	(interactive)
	(let ((win (workspaces-sidebar--window)))
		(if (and win (eq win (selected-window)))
				(progn (setq workspaces-sidebar--visible nil)
							 (workspaces-sidebar-refresh))
			(setq workspaces-sidebar--visible t)
			(select-window (workspaces-sidebar--display)))))

(defun workspaces-sidebar--main-window ()
	"Most recently used live window outside the side windows."
	(car (sort (seq-remove (lambda (w) (window-parameter w 'window-side))
												 (window-list nil 'nomini))
						 :key #'window-use-time :reverse t)))

(defun workspaces-sidebar-leave ()
	"Move focus from the sidebar to the perspective's main window."
	(interactive)
	(when-let* ((win (workspaces-sidebar--main-window)))
		(select-window win)))

(defun workspaces-sidebar-close-at-point ()
	"Kill the perspective on the current line, keeping its worktree."
	(interactive)
	(when-let* ((name (get-text-property (point) 'persp-name)))
		(when (yes-or-no-p (format "Kill perspective %s? " name))
			(persp-kill name))))

(defun workspaces-sidebar-kill-at-point ()
	"Delete the worktree of the perspective on the current line.
If the perspective is not a linked worktree, kill the perspective instead."
	(interactive)
	(when-let* ((name (get-text-property (point) 'persp-name)))
		(let* ((root (seq-find (lambda (r) (equal (/project-persp-name-offline r) name))
													 projectile-known-projects))
					 (root (and root (file-name-as-directory (expand-file-name root))))
					 (main (and root (car (/project-worktree-split root)))))
			(if (and main (not (file-equal-p root main)))
					(/delete-worktree main root)
				(when (yes-or-no-p (format "Kill perspective %s? " name))
					(persp-kill name))))))

(defun workspaces-sidebar--follow-point ()
	"Switch to the perspective on point's line, keeping focus in the sidebar."
	(let ((name (get-text-property (point) 'persp-name)))
		(cond
		 ((not name)
			(forward-line 1))
		 ((not (equal name (persp-current-name)))
			(persp-switch name)
			(when-let* ((win (workspaces-sidebar--window)))
				(select-window win))))))

(defun workspaces-sidebar--before-switch ()
	"Leave the sidebar before the perspective's window layout is saved."
	(when (eq (selected-window) (workspaces-sidebar--window))
		(workspaces-sidebar-leave)))

(defun workspaces-sidebar--after-change (&rest _)
	(when (or workspaces-sidebar--visible (workspaces-sidebar--window))
		(workspaces-sidebar-refresh)))

(add-hook 'persp-before-switch-hook #'workspaces-sidebar--before-switch)
(add-hook 'persp-activated-hook #'workspaces-sidebar--after-change)
(add-hook 'persp-after-rename-hook #'workspaces-sidebar--after-change)
(advice-add 'persp-kill :after #'workspaces-sidebar--after-change)

(global-set-key (kbd "C-c w") #'workspaces-sidebar-toggle)

(defun revert-buffer-no-confirm ()
  "Revert buffer without confirmation."
  (interactive) (revert-buffer t t))

(global-set-key (kbd "C-M-o") 'open-project)
(global-set-key (kbd "C-c p") 'recent-projects-show)

(global-set-key (kbd "M-t") 'eshell)

(provide 'nav)

;;; nav.el ends here
