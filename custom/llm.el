;; -*- lexical-binding: t -*-

;;; llm.el --- LLM tooling stuff

;;; Commentary:

;; Idle notifications: tags every ghostel-spawned terminal with its
;; perspective and a stable per-buffer id via `ghostel-pre-spawn-hook'. A
;; CLI agent child process inherits these, and bin/claude-idle-notify
;; (registered as a Claude Code `Notification' hook) reads them back and
;; calls `agent-idle-notify' via emacsclient when an agent goes idle.
;;
;; The id (not the buffer name) is what's threaded through: ghostel's title
;; tracking renames the buffer shortly after spawn (e.g. "*emacs-ghostel*"
;; -> "*ghostel: user@host:path*"), so a name captured at spawn time would
;; no longer resolve by the time a notification fires.
;;
;; Setup: register bin/claude-idle-notify as a Claude Code `Notification'
;; hook in ~/.claude/settings.json (adjust the path if this repo lives
;; elsewhere), and ensure it's executable (chmod +x):
;;
;;   {
;;     "hooks": {
;;       "Notification": [
;;         {
;;           "hooks": [
;;             {
;;               "type": "command",
;;               "command": "/home/jack/.config/emacs/bin/claude-idle-notify"
;;             }
;;           ]
;;         }
;;       ]
;;     }
;;   }
;;
;; On macOS, run bin/make-claude-notifier-app once so notifications are sent
;; by a bundle named "Claude (Emacs)" with the Emacs icon; without it they
;; are sent by terminal-notifier and look like they come from a terminal.
;;
;; Also requires `emacsclient' to reach a running Emacs server -- this repo
;; doesn't call `server-start' itself, so start one (M-x server-start, or
;; run Emacs as `emacs --daemon') -- and `jq' on PATH for the hook script
;; to parse its JSON payload.

;;; Code:

(require 'notifications)
(require 'cl-lib)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Editing an agent prompt in Emacs instead of an external editor.
;;
;; A CLI agent that opens its pending prompt in $EDITOR would, inside a
;; ghostel terminal that inherited an $EDITOR of `code' (or none), pop a
;; separate app. Point $EDITOR at `emacsclient' so the prompt opens as an
;; ordinary buffer in the current frame -- and so in the current
;; perspective.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(require 'server)

(defvar llm-emacsclient-program
  (or (let ((sibling (expand-file-name "emacsclient" invocation-directory)))
        (and (file-executable-p sibling) sibling))
      (executable-find "emacsclient")
      "emacsclient")
  "The `emacsclient' to hand to child processes as $EDITOR.
Prefers the one shipped next to the running Emacs, so the version
always matches the server.")

(defun llm--tag-spawn-editor ()
  "Make child processes of a ghostel terminal edit inside this Emacs."
  (setenv "EDITOR" llm-emacsclient-program)
  (setenv "VISUAL" llm-emacsclient-program))

;; Show handed-over files next to the terminal rather than on top of it.
(setq server-window
      (lambda (buffer)
        (pop-to-buffer buffer '((display-buffer-reuse-window
                                 display-buffer-below-selected)
                                (window-height . 0.4)))))

;; Both $EDITOR and the notification hook below need a live server.
(unless (server-running-p)
  (server-start))

(defun my/opencode--read-aws-profile ()
  "Prompt for an AWS profile, completing over ~/.aws/config profiles."
  (let (profiles)
    (when (file-exists-p "~/.aws/config")
      (with-temp-buffer
        (insert-file-contents (expand-file-name "~/.aws/config"))
        (goto-char (point-min))
        (while (re-search-forward "^\\[profile \\(.+\\)\\]" nil t)
          (push (match-string 1) profiles))))
    (completing-read "AWS profile: " (nreverse profiles) nil nil (getenv "AWS_PROFILE"))))

(defvar-local my/ghostel-agent-session nil
  "(AGENT ROOT PROFILE) of the agent running in this ghostel buffer.")

(defvar-local my/ghostel-agent--base-name nil
  "Base name of this agent buffer, without the closing \"*\".")

(defun my/ghostel-agent--buffer-name (title)
  "`ghostel-buffer-name-function' for agent buffers: base name plus TITLE."
  ;; Drop the leading spinner/status glyph agents put in their title.
  (let ((title (and title (replace-regexp-in-string "\\`[^[:ascii:]]+ +" "" title))))
    (cond
     ;; Buffers made before the base name was recorded: keep the name.
     ((null my/ghostel-agent--base-name) nil)
     ((and title (not (string-empty-p title)))
      (format "%s: %s*" my/ghostel-agent--base-name title))
     (t (concat my/ghostel-agent--base-name "*")))))

(defun my/ghostel-agent--find (session)
  "Most recently selected live agent buffer running SESSION, or nil."
  (cl-find-if (lambda (b)
                (and (equal (buffer-local-value 'my/ghostel-agent-session b) session)
                     (get-buffer-process b)))
              (buffer-list)))

(defvar my/ghostel-agent-prefix-overrides
  '(("~/projects/duet-takehome/" "nix" "develop" "--command"))
  "Alist of (PROJECT-ROOT PREFIX...). An agent launched in PROJECT-ROOT, or
in anything under it (e.g. its worktrees), runs as PREFIX... AGENT.")

(defun my/ghostel-agent--prefix (root)
  "PREFIX words from `my/ghostel-agent-prefix-overrides' for ROOT, or nil."
  (cdr (cl-find-if (lambda (entry)
                     (string-prefix-p (expand-file-name (car entry))
                                      (expand-file-name root)))
                   my/ghostel-agent-prefix-overrides)))

(defun my/ghostel-agent (agent &optional profile prompt-args)
  "Launch AGENT in a ghostel terminal for the current project or directory.
AGENT is the command to exec. Unless the selected buffer is already an
AGENT session, pops to the most recent live one for this project instead.
PROFILE, when non-nil, is an AWS profile exported as AWS_PROFILE and
made part of the buffer name, so plain and profiled sessions of the same
project can coexist. PROMPT-ARGS, when non-nil, is a list of extra
command-line arguments (e.g. an initial prompt) appended to AGENT so the
agent starts working right away; it is ignored when re-using a buffer.
AGENT runs behind the prefix `my/ghostel-agent-prefix-overrides' gives
for the project, if any."
  (let* ((root (or (and (fboundp 'projectile-project-root)
                        (projectile-project-root))
                   default-directory))
         (session (list agent root profile))
         (existing (unless (equal (car my/ghostel-agent-session) agent)
                     (my/ghostel-agent--find session))))
    (if existing
        (pop-to-buffer existing)
      ;; `ghostel-exec' is not autoloaded.
      (require 'ghostel)
      (let* ((default-directory root)
             (base (format "*ghostel: %s: %s%s"
                           agent
                           (file-name-nondirectory (directory-file-name root))
                           (if profile (format " (%s)" profile) "")))
             (buf (generate-new-buffer (concat base "*")))
             (process-environment (if profile
                                      (cons (format "AWS_PROFILE=%s" profile)
                                            process-environment)
                                    process-environment)))
        (pop-to-buffer buf)
        ;; Spawn through a login+interactive shell so it sources ~/.zshenv
        ;; etc. `ghostel-exec' execs the program directly (no shell), so
        ;; launching the agent straight would miss DATABRICKS_HOST /
        ;; DATABRICKS_TOKEN / PRISMO_TOKEN and it could not reach its API.
        (let ((cmd (format "exec %s"
                           (mapconcat #'shell-quote-argument
                                      (append (my/ghostel-agent--prefix root)
                                              (cons agent prompt-args))
                                      " "))))
          (if (file-remote-p root)
              ;; Local $SHELL path may not exist remotely; use the remote's.
              (ghostel-exec buf "/bin/sh"
                            (list "-c"
                                  (format "exec \"${SHELL:-/bin/sh}\" -lic %s"
                                          (shell-quote-argument cmd))))
            (ghostel-exec buf (or (getenv "SHELL") "/bin/zsh")
                          (list "-lic" cmd))))
        ;; Set after `ghostel-exec', whose mode change wipes buffer-locals.
        (with-current-buffer buf
          (setq my/ghostel-agent-session session
                my/ghostel-agent--base-name base)
          (setq-local ghostel-buffer-name-function #'my/ghostel-agent--buffer-name))))))

(defun my/ghostel-opencode (&optional profile prompt)
  "Launch OpenCode in a ghostel terminal for the current project or directory.
With a prefix argument, prompt for an AWS profile (completing over
~/.aws/config) and launch with AWS_PROFILE set to it. PROMPT, when a
non-empty string, is sent to OpenCode as its initial prompt.
See `my/ghostel-agent'."
  (interactive
   (list (when current-prefix-arg (my/opencode--read-aws-profile))))
  (my/ghostel-agent "opencode" profile
                    (when (and prompt (not (string-empty-p prompt)))
                      (list "--prompt" prompt))))

(defun my/ghostel-claude (&optional profile prompt)
  "Launch Claude Code in a ghostel terminal for the current project or directory.
With a prefix argument, prompt for an AWS profile (completing over
~/.aws/config) and launch with AWS_PROFILE set to it. PROMPT, when a
non-empty string, is passed to Claude as its initial prompt.
See `my/ghostel-agent'."
  (interactive
   (list (when current-prefix-arg (my/opencode--read-aws-profile))))
  (my/ghostel-agent "claude" profile
                    (when (and prompt (not (string-empty-p prompt)))
                      (list prompt))))

(defvar my/ghostel-default-agent "claude"
  "Agent command new workspaces launch by default.
`open-project' and `projectile-create-worktree' launch it unless told
otherwise, and it gets the primary keybinding C-c C-; while the other
agent takes C-c C-'. Override per host with
`my/ghostel-default-agent-host-overrides'.")

(defvar my/ghostel-default-agent-host-overrides
  '(("framework" . "opencode"))
  "Alist of (HOSTNAME . AGENT) overriding `my/ghostel-default-agent'.
HOSTNAME is matched against `system-name'. To customize a machine
without touching this list, add an entry, e.g.:
  (add-to-list \\='my/ghostel-default-agent-host-overrides
                \\='(\"hostname\" . \"claude\"))")

(defun my/ghostel-default-agent-on-host ()
  "The default agent command on this host."
  (or (cdr (assoc (system-name) my/ghostel-default-agent-host-overrides))
      my/ghostel-default-agent))

(defun my/ghostel-agent-fn (&optional agent)
  "Launch function for AGENT, defaulting to this host's default agent.
AGENT is an agent command like \"claude\" or \"opencode\"."
  (pcase (or agent (my/ghostel-default-agent-on-host))
    ("opencode" #'my/ghostel-opencode)
    (_ #'my/ghostel-claude)))

(defun my/ghostel-agent--set-keybindings ()
  "Bind the default agent to C-c C-; and the other agent to C-c C-'."
  (let ((default (my/ghostel-default-agent-on-host)))
    (global-set-key (kbd "C-c C-;") (my/ghostel-agent-fn default))
    (global-set-key (kbd "C-c C-'")
                    (my/ghostel-agent-fn (if (equal default "opencode")
                                             "claude" "opencode")))))

(my/ghostel-agent--set-keybindings)

(defvar notify--buffer-id-counter 0)

(defvar-local notify--buffer-id nil
  "Stable identifier for this buffer, set at ghostel spawn time.
Survives later buffer renames, unlike the buffer name itself.")

(defun notify--tag-spawn-environment ()
  "Tag the about-to-be-spawned ghostel process with its Emacs coordinates."
  (setq notify--buffer-id (format "b%d" (cl-incf notify--buffer-id-counter)))
  (setenv "EMACS_PERSP_NAME" (if (fboundp 'persp-current-name)
                                  (persp-current-name)
                                ""))
  (setenv "EMACS_BUFFER_ID" notify--buffer-id))

(with-eval-after-load 'ghostel
  (add-hook 'ghostel-pre-spawn-hook #'notify--tag-spawn-environment)
  (add-hook 'ghostel-pre-spawn-hook #'llm--tag-spawn-editor))

(defun notify--find-buffer-by-id (id)
  "Return the live buffer tagged with ID via `notify--buffer-id', or nil."
  (cl-find-if (lambda (b) (equal (buffer-local-value 'notify--buffer-id b) id))
              (buffer-list)))

(defvar agent-idle-notifications nil
  "Ring of recent idle notifications, newest first.
Each entry is a plist (:time TIME :persp PERSP :buffer-id ID :message MSG).")

(defvar agent-idle-notifications-max 20
  "Maximum number of entries kept in `agent-idle-notifications'.")

(defvar agent-idle-notify-backend-alist
  '((gnu/linux . agent-idle-notify--linux)
    (darwin    . agent-idle-notify--darwin))
  "How to surface an idle notification, chosen per host.

Keys are either a hostname string (`system-name') or a `system-type'
symbol; hostname entries take priority. Each value is a function of
\(PERSP BUFFER-ID BUFFER-NAME MESSAGE) responsible for showing an OS
notification and, where the OS supports it, wiring a click/action back
to `agent-idle-jump'.

To customize a specific machine without touching the defaults, add a
hostname entry, e.g.:
  (add-to-list \\='agent-idle-notify-backend-alist
                (cons (system-name) #\\='my-custom-backend))")

(defun agent-idle-notify--backend ()
  "Resolve the backend function to use on this host."
  (or (alist-get (system-name) agent-idle-notify-backend-alist nil nil #'equal)
      (alist-get system-type agent-idle-notify-backend-alist)
      (lambda (_persp _id _name message) (message "Claude idle: %s" message))))

(defvar agent-idle--last-entered nil
  "Perspective whose main windows had focus after the last command, or nil.")

(defun agent-idle-jump (persp buffer-id)
  "Switch to perspective PERSP and pop to the buffer tagged BUFFER-ID.
Raises the frame. Reports rather than errors if PERSP or the buffer no
longer exist."
  (let ((buffer (notify--find-buffer-by-id buffer-id)))
    (cond
     ((and (not (string-empty-p persp))
           (fboundp 'persp-names)
           (not (member persp (persp-names))))
      (message "agent-idle-jump: perspective %S no longer exists" persp))
     ((not buffer)
      (message "agent-idle-jump: buffer %S no longer exists" buffer-id))
     (t
      (unless (string-empty-p persp)
        (persp-switch persp))
      (pop-to-buffer buffer)
      (setq agent-idle--last-entered (and (fboundp 'persp-current-name)
                                           (persp-current-name))
            agent-idle-notifications
            (cl-remove-if (lambda (e) (equal (plist-get e :buffer-id) buffer-id))
                          agent-idle-notifications))
      (agent-idle-notifications--changed)
      (raise-frame)
      (select-frame-set-input-focus (selected-frame))
      ;; `raise-frame' alone does not pull Emacs.app in front of the app that
      ;; owns the notification, so ask the window server directly.
      (when (eq system-type 'darwin)
        (call-process "osascript" nil 0 nil
                      "-e" "tell application id \"org.gnu.Emacs\" to activate"))))))

(defvar agent-idle-notify--agent nil
  "Agent name reported by the currently running `agent-idle-notify'.")

(defun agent-idle-notify--title (persp buffer-name)
  "Notification title for an agent in PERSP (or BUFFER-NAME if unnamed)."
  (format "%s (emacs): %s idle"
          (if (string-empty-p persp) buffer-name persp)
          (or agent-idle-notify--agent "claude")))

(defvar agent-idle-notify-app
  (expand-file-name "~/Applications/Claude (Emacs).app")
  "A terminal-notifier clone whose bundle name is shown on notifications.
macOS takes the app name and icon from the sending bundle, so plain
`terminal-notifier' notifications look like they come from a terminal.
Create the clone with bin/make-claude-notifier-app; if it is missing,
`agent-idle-notify--darwin' falls back to `terminal-notifier' on PATH.")

(defun agent-idle-notify--notifier ()
  "Path to the terminal-notifier binary to send with, or nil if none."
  (let ((cloned (expand-file-name "Contents/MacOS/terminal-notifier"
                                  agent-idle-notify-app)))
    (or (and (file-executable-p cloned) cloned)
        (executable-find "terminal-notifier"))))

(defun agent-idle-notify--linux (persp buffer-id buffer-name message)
  "Show a D-Bus desktop notification with a jump action."
  (notifications-notify
   :title (agent-idle-notify--title persp buffer-name)
   :body message
   :actions '("jump" "Go to buffer")
   :on-action (lambda (_id _key) (agent-idle-jump persp buffer-id))))

(defun agent-idle-notify--darwin (persp buffer-id buffer-name message)
  "Show a macOS notification, using terminal-notifier's -execute for the
jump action when available, else a plain osascript notification."
  (let ((notifier (agent-idle-notify--notifier))
        (title (agent-idle-notify--title persp buffer-name)))
    (if notifier
        (call-process notifier nil 0 nil
                      "-title" title
                      "-message" message
                      "-execute" (format "%s --eval %s"
                                         (shell-quote-argument llm-emacsclient-program)
                                         (shell-quote-argument
                                          (format "(agent-idle-jump %S %S)" persp buffer-id))))
      (call-process "osascript" nil 0 nil "-e"
                    (format "display notification %s with title %s"
                            (prin1-to-string message)
                            (prin1-to-string title))))))

(defun agent-idle-notify (persp buffer-id message &optional agent)
  "Record and surface an idle notification for PERSP/BUFFER-ID with MESSAGE.
Called via emacsclient from bin/claude-idle-notify (a Claude Code
`Notification' hook) and from the opencode idle-notify plugin; AGENT
names the reporting tool in the notification title."
  (let* ((agent-idle-notify--agent agent)
         (buffer (notify--find-buffer-by-id buffer-id))
         (buffer-name (if buffer (buffer-name buffer) buffer-id)))
    (push (list :time (current-time) :persp persp :buffer-id buffer-id
                :buffer-name buffer-name :message message :agent (or agent "claude"))
          agent-idle-notifications)
    (when (> (length agent-idle-notifications) agent-idle-notifications-max)
      (setq agent-idle-notifications
            (seq-take agent-idle-notifications agent-idle-notifications-max)))
    (agent-idle-notifications--changed)
    (funcall (agent-idle-notify--backend) persp buffer-id buffer-name message)))

(defun agent-idle-notifications--changed ()
  "Re-render the workspaces sidebar so its badges match the notifications."
  (when (fboundp 'workspaces-sidebar--after-change)
    (workspaces-sidebar--after-change)))

(defun agent-idle-notifications--for-persp (persp)
  "Pending notifications for PERSP whose buffer is still live, newest first."
  (cl-remove-if-not (lambda (entry)
                      (and (equal (plist-get entry :persp) persp)
                           (notify--find-buffer-by-id (plist-get entry :buffer-id))))
                    agent-idle-notifications))

(defun agent-idle-notifications-count (persp)
  "Number of pending notifications for PERSP."
  (length (agent-idle-notifications--for-persp persp)))

(defun agent-idle--consume-on-enter ()
  "On entering a perspective, pop to its newest notifying buffer and clear it.
Entering means focus landing outside side windows and the minibuffer in
a perspective other than the one focused after the previous command, so
browsing the workspaces sidebar doesn't count."
  (let ((persp (and (fboundp 'persp-current-name)
                    (not (window-parameter (selected-window) 'window-side))
                    (not (minibufferp))
                    (persp-current-name))))
    (unless (equal persp agent-idle--last-entered)
      (setq agent-idle--last-entered persp)
      (when-let* ((persp)
                  (entry (car (agent-idle-notifications--for-persp persp)))
                  (id (plist-get entry :buffer-id)))
        (setq agent-idle-notifications
              (cl-remove-if (lambda (e) (equal (plist-get e :buffer-id) id))
                            agent-idle-notifications))
        (pop-to-buffer (notify--find-buffer-by-id id)
                       '((display-buffer-reuse-window display-buffer-same-window)))
        (agent-idle-notifications--changed)))))

(add-hook 'post-command-hook #'agent-idle--consume-on-enter)

(defun agent-idle-notifications-prune ()
  "Drop entries from `agent-idle-notifications' whose buffer no longer exists."
  (setq agent-idle-notifications
        (cl-remove-if-not (lambda (entry)
                             (notify--find-buffer-by-id (plist-get entry :buffer-id)))
                           agent-idle-notifications)))

(defun agent-idle-notifications-clear ()
  "Drop every entry from `agent-idle-notifications'."
  (interactive)
  (let ((n (length agent-idle-notifications)))
    (setq agent-idle-notifications nil)
    (agent-idle-notifications--changed)
    (message "Cleared %d idle notification%s" n (if (= n 1) "" "s"))))

(defun agent-idle-notifications-clear-and-exit ()
  "Clear all idle notifications and quit the minibuffer."
  (interactive)
  (agent-idle-notifications-clear)
  (abort-recursive-edit))

(defvar agent-idle-notifications-minibuffer-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-k") #'agent-idle-notifications-clear-and-exit)
    map)
  "Extra keys active while picking an idle notification.")

(defun agent-idle-notifications--setup-minibuffer ()
  "Layer `agent-idle-notifications-minibuffer-map' over the minibuffer map."
  (use-local-map (make-composed-keymap
                  agent-idle-notifications-minibuffer-map
                  (current-local-map))))

(defun agent-idle-notifications-list ()
  "Pick a recent idle notification and jump to its perspective/buffer.
Press \\<agent-idle-notifications-minibuffer-map>\\[agent-idle-notifications-clear-and-exit] \
in the minibuffer to drop all pending notifications."
  (interactive)
  (agent-idle-notifications-prune)
  (if (null agent-idle-notifications)
      (message "No recent idle notifications")
    (let* ((choices
            (mapcar (lambda (entry)
                      (cons (format "[%s] %s — %s: %s"
                                    (format-time-string "%H:%M:%S" (plist-get entry :time))
                                    (plist-get entry :persp)
                                    (plist-get entry :buffer-name)
                                    (plist-get entry :message))
                            entry))
                    agent-idle-notifications))
           (pick (minibuffer-with-setup-hook
                     #'agent-idle-notifications--setup-minibuffer
                   (completing-read "Jump to idle agent (C-c C-k clears all): "
                                    choices nil t)))
           (entry (cdr (assoc pick choices))))
      (when entry
        (agent-idle-jump (plist-get entry :persp) (plist-get entry :buffer-id))))))

(global-set-key (kbd "C-c n") #'agent-idle-notifications-list)
(global-set-key (kbd "C-c N") #'agent-idle-notifications-clear)

(provide 'llm)
;;; llm.el ends here
