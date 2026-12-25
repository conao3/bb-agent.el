;;; bb-agent-compose.el --- The bb composer  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; URL: https://github.com/conao3/bb-agent.el

;; This program is free software: you can redistribute it and/or modify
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

;; The composer below a thread, and the composer of a new thread.  It
;; carries the choices of the GUI's prompt box: model, reasoning level,
;; permission mode, Plan, fast mode, attachments and a scheduled send,
;; and for a new thread the project, machine, environment and branch.
;; `@' completes files of the thread's environment, and `/' at the
;; start completes the agent's slash commands.

;;; Code:

(require 'bb-agent-core)
(require 'bb-agent-timeline)

(defvar bb-agent-thread--meta)
(defvar bb-agent-thread--timeline)
(declare-function bb-agent-thread-running-p "bb-agent-thread")
(declare-function bb-agent-thread-open "bb-agent-thread")
(declare-function bb-agent-thread-buffer "bb-agent-thread")
(declare-function bb-agent-thread-show-latest "bb-agent-thread")

(defcustom bb-agent-compose-followup 'queue
  "What sending to a working thread does, as the GUI's followup setting.
`queue' adds the message as the next turn, and \\[universal-argument]
steers the running turn with it; `steer' does the opposite."
  :type '(choice (const queue) (const steer))
  :group 'bb-agent)

(defcustom bb-agent-compose-height 8
  "Height of the composer window below a thread."
  :type 'natnum
  :group 'bb-agent)

(defconst bb-agent-compose-permission-modes
  '(("Accept Edits" . "accept-edits") ("Approve for me" . "auto") ("Full Access" . "full"))
  "The GUI's permission modes and their CLI values.")

(defvar-local bb-agent-compose-thread-id nil
  "Thread that the composer sends to, or nil for a new thread.")

(defvar-local bb-agent-compose--settings nil
  "Plist of the composer's choices.
Keys: :provider :model :model-name :reasoning :permission :plan :fast
:files :send-at, and for a new thread :project :machine :environment
:base-branch.")

(defvar-local bb-agent-compose--sending nil
  "Unique token of the send in flight in this composer, or nil.")

(defvar-local bb-agent-compose--before-edit nil
  "Saved draft text, position and choices before editing a sent message.")

(defun bb-agent-compose--get (key)
  "Return the composer setting KEY."
  (plist-get bb-agent-compose--settings key))

(defun bb-agent-compose--set (key value)
  "Set the composer setting KEY to VALUE."
  (setq bb-agent-compose--settings (plist-put bb-agent-compose--settings key value))
  (force-mode-line-update))

(defun bb-agent-compose--thread-meta ()
  "Return `bb thread show' of the composer's thread, from its buffer."
  (when-let* ((buffer (and bb-agent-compose-thread-id (bb-agent-thread-buffer bb-agent-compose-thread-id))))
    (buffer-local-value 'bb-agent-thread--meta buffer)))

(defun bb-agent-compose--thread-execution ()
  "Return the model, reasoning and permission mode of the thread's last turn."
  (when-let* ((buffer (and bb-agent-compose-thread-id (bb-agent-thread-buffer bb-agent-compose-thread-id)))
              (timeline (buffer-local-value 'bb-agent-thread--timeline buffer))
              (item (seq-find (lambda (item)
                                (and (eq (bb-agent-item-kind item) 'user)
                                     (alist-get 'execution (bb-agent-item-data item))))
                              (bb-agent-timeline-items timeline))))
    (alist-get 'execution (bb-agent-item-data item))))

(defun bb-agent-compose--provider ()
  "Return the provider id that the composer's message goes to."
  (or (bb-agent-compose--get :provider)
      (alist-get 'providerId (alist-get 'thread (bb-agent-compose--thread-meta)))))

(defun bb-agent-compose--header-items ()
  "Return the composer's header items as (FULL . SHORT) pairs.
SHORT is the item in a narrow window, or nil to leave it out.
Redisplay calls this, so names come from the cache only."
  (let ((new (null bb-agent-compose-thread-id))
        (edit (bb-agent-compose--get :edit)))
    (cl-flet ((labeled (label value) (cons (format "%s: %s" label value) value))
              (plain (value) (cons value value)))
      (delq nil
            (list
             (let ((title (propertize (cond (new "New thread") (edit "Edit message") (t "Message"))
                                      'face 'bold)))
               (cons title (and edit title)))
             (when new
               (labeled "project" (if (bb-agent-compose--get :project)
                                      (bb-agent--name-of (bb-agent-compose--get :project)
                                                         (bb-agent--cache-peek "project" "list"))
                                    "choose with C-c C-o")))
             (when new (labeled "machine" (bb-agent--short-machine
                                           (bb-agent-compose--get :machine)
                                           (mapcar (lambda (machine) (alist-get 'name machine))
                                                   (bb-agent--cache-peek "machine" "list")))))
             (when (and new (bb-agent-compose--get :project))
               (labeled "env" (pcase (bb-agent-compose--get :environment)
                                ('worktree "worktree") (_ "checkout"))))
             (when (bb-agent-compose--get :base-branch)
               (labeled "branch" (bb-agent-compose--get :base-branch)))
             (let ((execution (bb-agent-compose--thread-execution)))
               (labeled "model"
                        (format "%s%s"
                                (or (bb-agent-compose--get :model-name)
                                    (bb-agent-compose--get :model)
                                    (alist-get 'model execution)
                                    (if new (or (bb-agent-compose--get :provider) "default") "thread's"))
                                (let ((reasoning (or (bb-agent-compose--get :reasoning)
                                                     (and (not (bb-agent-compose--get :model))
                                                          (alist-get 'reasoningLevel execution)))))
                                  (if reasoning (format " %s" reasoning) "")))))
             (when-let* ((permission (or (bb-agent-compose--get :permission)
                                         (alist-get 'permissionMode (bb-agent-compose--thread-execution)))))
               (plain (or (car (rassoc permission bb-agent-compose-permission-modes)) permission)))
             (when (bb-agent-compose--get :plan) (plain (propertize "Plan" 'face 'warning)))
             (when (bb-agent-compose--get :fast) (plain "fast"))
             (when (bb-agent-compose--get :files)
               (labeled "attached" (mapconcat #'file-name-nondirectory (bb-agent-compose--get :files) ", ")))
             (when (bb-agent-compose--get :send-at) (cons (format "send at %s" (bb-agent-compose--get :send-at))
                                                          (format "at %s" (bb-agent-compose--get :send-at))))
             (cons (substitute-command-keys
                    (cond (new "\\[bb-agent-compose-send] start")
                          (edit "\\[bb-agent-compose-send] run again from here  \\[bb-agent-compose-cancel-edit] cancel")
                          (t "\\[bb-agent-compose-send] send")))
                   nil))))))

(defun bb-agent-compose--header (&optional width)
  "Return the header line of the composer.
When the full line is wider than WIDTH columns (the window's width by
default), the items drop their labels and the key hint."
  (let* ((items (bb-agent-compose--header-items))
         (full (concat " " (string-join (mapcar #'car items) "  ·  "))))
    (if (<= (string-width full) (or width (window-total-width)))
        full
      (concat " " (string-join (delq nil (mapcar #'cdr items)) " · ")))))


;;; Choices

(defun bb-agent-compose-choose-model ()
  "Choose the model, and for a new thread the provider, of the message."
  (interactive)
  (let* ((new (null bb-agent-compose-thread-id))
         (provider (if new
                       (bb-agent--read-choice
                        "Provider"
                        (mapcar (lambda (provider)
                                  (list (alist-get 'id provider) (alist-get 'id provider)
                                        (alist-get 'name provider)))
                                (bb-agent--providers)))
                     (or (bb-agent-compose--provider) (user-error "The thread's provider is not known yet"))))
         (model (bb-agent--read-choice
                 "Model"
                 (mapcar (lambda (model)
                           (list (alist-get 'id model) model
                                 (string-join (delq nil (list (alist-get 'displayName model)
                                                              (alist-get 'description model)))
                                              " — ")))
                         (bb-agent--provider-models provider)))))
    (bb-agent-compose--set :provider (if new provider (bb-agent-compose--get :provider)))
    (bb-agent-compose--set :model (alist-get 'id model))
    (bb-agent-compose--set :model-name (alist-get 'displayName model))
    (bb-agent-compose--set :reasoning nil)))

(defun bb-agent-compose-choose-reasoning ()
  "Choose the reasoning level of the message."
  (interactive)
  (let* ((provider (or (bb-agent-compose--provider) (user-error "Choose a model first")))
         (levels (alist-get 'reasoningLevels (seq-find (lambda (item) (equal (alist-get 'id item) provider))
                                                       (bb-agent--providers)))))
    (bb-agent-compose--set :reasoning
                           (bb-agent--read-choice
                            "Reasoning"
                            (cons '("default" nil "the model's default")
                                  (mapcar (lambda (level)
                                            (list (alist-get 'id level) (alist-get 'id level)
                                                  (alist-get 'label level)))
                                          levels))))))

(defun bb-agent-compose-choose-permission ()
  "Choose the permission mode of the message."
  (interactive)
  (bb-agent-compose--set :permission
                         (bb-agent--read-choice
                          "Permission mode"
                          (cons '("default" nil "the thread's mode")
                                (mapcar (lambda (mode) (list (cdr mode) (cdr mode) (car mode)))
                                        bb-agent-compose-permission-modes)))))

(defun bb-agent-compose-toggle-plan ()
  "Toggle sending the message in Plan mode."
  (interactive)
  (bb-agent-compose--set :plan (not (bb-agent-compose--get :plan))))

(defun bb-agent-compose-toggle-fast ()
  "Toggle the provider's fast service tier for the message."
  (interactive)
  (bb-agent-compose--set :fast (not (bb-agent-compose--get :fast))))

(defun bb-agent-compose-attach (file)
  "Attach FILE to the message; images are sent as images."
  (interactive "fAttach file: ")
  (bb-agent-compose--set :files (append (bb-agent-compose--get :files) (list (expand-file-name file)))))

(defun bb-agent-compose-clear-attachments ()
  "Remove the attachments of the message."
  (interactive)
  (bb-agent-compose--set :files nil))

(defun bb-agent-compose-send-later (when)
  "Schedule the message for WHEN, such as 30m, 2h or an ISO time; empty clears it."
  (interactive (list (read-string "Send at (30s, 10m, 2h, 7d or ISO time; empty: now): ")))
  (bb-agent-compose--set :send-at (unless (string-empty-p (string-trim when)) (string-trim when))))

(defun bb-agent-compose-choose-project ()
  "Choose the project of the new thread."
  (interactive)
  (let ((project (bb-agent--read-choice
                  "Project"
                  (mapcar (lambda (project)
                            (list (alist-get 'name project) (alist-get 'id project) (alist-get 'root project)))
                          (bb-agent--projects)))))
    (bb-agent-compose--set :project project)
    (bb-agent-compose--set :base-branch nil)))

(defun bb-agent-compose-choose-machine ()
  "Choose the machine of the new thread."
  (interactive)
  (let ((names (mapcar (lambda (machine) (alist-get 'name machine)) (bb-agent--machines))))
    (bb-agent-compose--set :machine (completing-read (format-prompt "Machine" (bb-agent-compose--get :machine))
                                                     names nil t nil nil
                                                     (bb-agent-compose--get :machine)))))

(defun bb-agent-compose-choose-environment ()
  "Choose where the new thread works: the project checkout or a new worktree."
  (interactive)
  (bb-agent-compose--set :environment
                         (bb-agent--read-choice
                          "Environment"
                          '(("checkout" checkout "work in the project's checkout on the machine")
                            ("worktree" worktree "work in a new git worktree")))))

(defun bb-agent-compose-choose-branch (branch)
  "Start the new thread from BRANCH; empty means the current branch."
  (interactive (list (read-string "Start from branch (empty: current): " (bb-agent-compose--get :base-branch))))
  (bb-agent-compose--set :base-branch (unless (string-empty-p (string-trim branch)) (string-trim branch))))


;;; Completion

(defun bb-agent-compose--environment-id ()
  "Return the environment of the composer's thread, or nil."
  (alist-get 'id (alist-get 'environment (bb-agent-compose--thread-meta))))

(defun bb-agent-compose--paths (query)
  "Return the paths matching QUERY in the composer's environment or project."
  (let* ((environment (bb-agent-compose--environment-id))
         (project (bb-agent-compose--get :project))
         (output (cond
                  (environment (vow-wait (bb-agent--run-json "environment" "paths" environment
                                                             "--query" query)))
                  (project (vow-wait (bb-agent--run-json "project" "paths" project "--query" query))))))
    (mapcar (lambda (entry) (alist-get 'path entry)) (alist-get 'paths output))))

(defun bb-agent-compose--commands ()
  "Return the slash commands of the composer's thread as (NAME . DESCRIPTION).
They are the agent's commands and the GUI's own handoff."
  (when bb-agent-compose-thread-id
    (cons '("handoff" . "Hand off to a new thread")
          (mapcar (lambda (command) (cons (alist-get 'name command) (alist-get 'description command)))
                  (alist-get 'commands (bb-agent--cached-json "thread" "commands" bb-agent-compose-thread-id))))))

(defun bb-agent-compose-completion-at-point ()
  "Complete `@' file mentions and `/' slash commands."
  (cond
   ((save-excursion (re-search-backward "@\\([^ \t\n]*\\)\\=" (line-beginning-position) t))
    (let ((start (match-beginning 1))
          (end (point)))
      (list start end
            (completion-table-with-cache (lambda (query) (bb-agent-compose--paths query)))
            :exclusive 'no)))
   ((save-excursion (re-search-backward "\\`/\\([^ \t\n]*\\)\\=" nil t))
    (let ((start (match-beginning 1))
          (end (point)))
      (let ((commands (bb-agent-compose--commands)))
        (list start end commands
              :exclusive 'no
              :annotation-function
              (lambda (name)
                (when-let* ((description (cdr (assoc name commands))))
                  (concat "  " (propertize (car (split-string description "\n"))
                                           'face 'completions-annotations))))))))))


;;; Sending

(defun bb-agent-compose--file-args ()
  "Return the CLI arguments of the attachments."
  (mapcan (lambda (file)
            (list (if (string-match-p (image-file-name-regexp) file) "--image" "--file") file))
          (bb-agent-compose--get :files)))

(defun bb-agent-compose--execution-args ()
  "Return the CLI arguments of the composer's choices for the message."
  (append
   (when (bb-agent-compose--get :model) (list "--model" (bb-agent-compose--get :model)))
   (when (bb-agent-compose--get :reasoning) (list "--reasoning-level" (bb-agent-compose--get :reasoning)))
   (when (bb-agent-compose--get :permission) (list "--permission-mode" (bb-agent-compose--get :permission)))
   (when (bb-agent-compose--get :plan) (list "--plan"))
   (when (bb-agent-compose--get :fast) (list "--service-tier" "fast"))
   (when (bb-agent-compose--get :send-at) (list "--send-at" (bb-agent-compose--get :send-at)))
   (bb-agent-compose--file-args)))

(defun bb-agent-compose--replace-text (text)
  "Replace the whole composer with TEXT, even when narrowed."
  (let ((inhibit-read-only t))
    (widen)
    (erase-buffer)
    (insert text)))

(defun bb-agent-compose--restore-draft ()
  "Restore the draft saved when entering edit mode."
  (pcase-let ((`(,text ,position ,settings) bb-agent-compose--before-edit))
    (bb-agent-compose--replace-text text)
    (goto-char position)
    (setq bb-agent-compose--settings settings
          bb-agent-compose--before-edit nil)
    (force-mode-line-update)))

(defun bb-agent-compose--sent ()
  "Clear a sent draft, or restore the draft after sending a message edit."
  (if bb-agent-compose--before-edit
      (bb-agent-compose--restore-draft)
    (bb-agent-compose--replace-text "")
    (bb-agent-compose--set :files nil)
    (bb-agent-compose--set :send-at nil)
    (bb-agent-compose--set :plan nil)
    (bb-agent-compose--set :edit nil)))

(defun bb-agent-compose--submit (text command done)
  "Send TEXT with COMMAND and call DONE with the result.
COMMAND receives the temporary text file.  Keep edits made during the
send.  DONE also receives whether the original composer was cleared."
  (let* ((buffer (current-buffer))
         (token (list 'send))
         (tick (buffer-chars-modified-tick))
         (settings (copy-tree bb-agent-compose--settings))
         (promise (bb-agent--with-text-file text command)))
    (setq bb-agent-compose--sending token)
    (vow-catch
     (vow-finally
      (vow-then
       promise
       (lambda (output)
         (let ((cleared
                (when (buffer-live-p buffer)
                  (with-current-buffer buffer
                    (when (and (eq token bb-agent-compose--sending)
                               (= tick (buffer-chars-modified-tick))
                               (equal settings bb-agent-compose--settings))
                      (bb-agent-compose--sent)
                      t)))))
           (funcall done output cleared))))
      (lambda ()
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (when (eq token bb-agent-compose--sending)
              (setq bb-agent-compose--sending nil))))))
     #'bb-agent--report)))

(defun bb-agent-compose-send (steer)
  "Send the message.
To a working thread, the message is queued as its next turn, or with
STEER (\\[universal-argument]) it steers the running turn, as
`bb-agent-compose-followup' says.  STEER may also name the delivery,
\"queue\" or \"steer\".  In a new thread's composer, start the thread."
  (interactive "P")
  (when bb-agent-compose--sending
    (user-error "A message is already being sent"))
  (let ((text (save-restriction (widen) (string-trim (buffer-string)))))
    (when (string-empty-p text)
      (user-error "Write a message first"))
    (cond
     ((null bb-agent-compose-thread-id)
      (bb-agent-compose--spawn text))
     ((bb-agent-compose--get :edit)
      (let ((id bb-agent-compose-thread-id))
        (message "bb: editing the message...")
        (bb-agent-compose--submit
         text (lambda (file) (bb-agent--run "thread" "edit-message" id "--message-file" file))
         (lambda (_output _cleared)
           (bb-agent-thread-show-latest id)
           (message "bb: message edited")))))
     ((string-match "\\`/handoff\\(?:[ \t\n]+\\|\\'\\)" text)
      (bb-agent-compose--handoff (substring text (match-end 0))))
     (t
      (let* ((id bb-agent-compose-thread-id)
             (running (bb-agent-thread-running-p id))
             (mode (cond ((stringp steer) steer)
                         ((not running) "auto")
                         ((eq (not steer) (eq bb-agent-compose-followup 'queue)) "queue")
                         (t "steer"))))
        (bb-agent-compose--submit
         text (lambda (file)
                (apply #'bb-agent--run-json "thread" "tell" id "--message-file" file "--mode" mode
                       (bb-agent-compose--execution-args)))
         (lambda (output _cleared)
           (bb-agent-thread-show-latest id)
           (message "bb: %s" (pcase (alist-get 'delivery output)
                               ("queued" "queued as the next turn")
                               (_ (if (equal mode "steer") "steered the running turn" "sent")))))))))))

(defun bb-agent-compose-edit (text)
  "Put TEXT, the thread's last message, in the composer to edit it.
Sending the composer then replaces that message and runs the thread
again from there."
  (when bb-agent-compose--sending
    (user-error "Wait until the current message is sent"))
  (when (bb-agent-compose--get :edit)
    (user-error "Send or cancel the current edit first"))
  (setq bb-agent-compose--before-edit
        (list (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max)))
              (point) (copy-tree bb-agent-compose--settings)))
  (bb-agent-compose--set :edit t)
  (bb-agent-compose--replace-text text))

(defun bb-agent-compose-cancel-edit ()
  "Stop editing the last message and restore the previous draft."
  (interactive)
  (unless (bb-agent-compose--get :edit)
    (user-error "Not editing a message"))
  (bb-agent-compose--restore-draft))

(defun bb-agent-compose--spawn-id (file args)
  "Send the prompt FILE with ARGS and return a vow for the new thread ID."
  (vow-then (apply #'bb-agent--run-json "thread" "spawn" "--prompt-file" file args)
            (lambda (output)
              (let ((id (or (alist-get 'id output) (alist-get 'id (alist-get 'thread output)))))
                (unless (and (stringp id) (not (string-blank-p id)))
                  (error "No new thread ID returned by bb; check the thread list before retrying"))
                id))))

(defun bb-agent-compose--spawn (text)
  "Start a new thread with the prompt TEXT from the composer's choices."
  (let* ((buffer (current-buffer))
         (project (or (bb-agent-compose--get :project)
                      (progn (bb-agent-compose-choose-project) (bb-agent-compose--get :project))))
         (machine (or (bb-agent-compose--get :machine) (user-error "Choose a machine (C-c C-h)")))
         (args (append
                (when project (list "--project" project))
                (list "--machine" machine)
                (when project
                  (if (eq (bb-agent-compose--get :environment) 'worktree)
                      (list "--new-environment" "worktree")
                    (list "--environment-provider" "project-checkout")))
                (when (bb-agent-compose--get :base-branch) (list "--base-branch" (bb-agent-compose--get :base-branch)))
                (when (bb-agent-compose--get :provider) (list "--provider" (bb-agent-compose--get :provider)))
                (bb-agent-compose--execution-args))))
    (bb-agent-compose--submit
     text (lambda (file) (bb-agent-compose--spawn-id file args))
     (lambda (id cleared)
       (when (and cleared (buffer-live-p buffer))
         (let ((window (get-buffer-window buffer)))
           (kill-buffer buffer)
           (when (window-live-p window)
             (select-window window))))
       (bb-agent-thread-open id)))))

(defun bb-agent-compose--handoff (follow-up)
  "Hand the composer's thread off to a new thread, then send FOLLOW-UP there.
The new thread works in the same environment, section and parent, with
the prompt the GUI's Handoff writes: Continue from @thread:ID."
  (let* ((source bb-agent-compose-thread-id)
         (meta (bb-agent-compose--thread-meta))
         (thread (alist-get 'thread meta))
         (environment (alist-get 'environment meta))
         (execution (bb-agent-compose--thread-execution))
         (prompt (concat "Continue from @thread:" source
                         (if (string-empty-p (string-trim follow-up)) "" (concat "\n\n" follow-up))))
         (args (append
                (list "--project" (alist-get 'projectId thread)
                      "--environment" (alist-get 'id environment)
                      "--provider" (or (bb-agent-compose--get :provider) (alist-get 'providerId thread)))
                (when-let* ((section (alist-get 'sectionId thread))) (list "--section" section))
                (when-let* ((parent (alist-get 'parentThreadId thread)))
                  (list "--parent-thread" parent
                        "--parent-notifications" (or (alist-get 'parentNotifications thread) "auto")))
                (unless (bb-agent-compose--get :model)
                  (when-let* ((model (alist-get 'model execution))) (list "--model" model)))
                (unless (bb-agent-compose--get :reasoning)
                  (when-let* ((reasoning (alist-get 'reasoningLevel execution))) (list "--reasoning-level" reasoning)))
                (unless (bb-agent-compose--get :permission)
                  (when-let* ((permission (alist-get 'permissionMode execution))) (list "--permission-mode" permission)))
                (bb-agent-compose--execution-args))))
    (unless (and (alist-get 'projectId thread) (alist-get 'id environment))
      (user-error "Wait until the thread has loaded, then hand it off"))
    (bb-agent-compose--submit
     prompt (lambda (file) (bb-agent-compose--spawn-id file args))
     (lambda (id _cleared)
       (when-let* ((thread-buffer (bb-agent-thread-buffer source))
                   (window (get-buffer-window thread-buffer)))
         (select-window window))
       (bb-agent-thread-open id)))))

(defun bb-agent-compose-stop ()
  "Stop the turn that the composer's thread runs."
  (interactive)
  (when bb-agent-compose-thread-id
    (let ((id bb-agent-compose-thread-id))
      (bb-agent--action (bb-agent--run "thread" "stop" id) (lambda (_) (message "bb: stopped"))))))

(defun bb-agent-compose-back ()
  "Go back to the thread above the composer."
  (interactive)
  (if-let* ((buffer (and bb-agent-compose-thread-id (bb-agent-thread-buffer bb-agent-compose-thread-id)))
            (window (get-buffer-window buffer)))
      (select-window window)
    (other-window 1)))


;;; Queue

(defun bb-agent-compose-queue ()
  "Queue the message as the thread's next turn."
  (interactive)
  (unless bb-agent-compose-thread-id
    (user-error "A new thread has no queue"))
  (bb-agent-compose-send "queue"))

;;; Mode and entry

(defvar-keymap bb-agent-compose-mode-map
  :doc "Keymap of `bb-agent-compose-mode'."
  "C-c C-c" #'bb-agent-compose-send
  "C-c C-m" #'bb-agent-compose-choose-model
  "C-c C-r" #'bb-agent-compose-choose-reasoning
  "C-c C-p" #'bb-agent-compose-choose-permission
  "C-c C-t" #'bb-agent-compose-toggle-plan
  "C-c C-f" #'bb-agent-compose-toggle-fast
  "C-c C-a" #'bb-agent-compose-attach
  "C-c C-l" #'bb-agent-compose-send-later
  "C-c C-q" #'bb-agent-compose-queue
  "C-c C-s" #'bb-agent-compose-stop
  "C-c C-o" #'bb-agent-compose-choose-project
  "C-c C-h" #'bb-agent-compose-choose-machine
  "C-c C-e" #'bb-agent-compose-choose-environment
  "C-c C-b" #'bb-agent-compose-choose-branch
  "C-c C-k" #'bb-agent-compose-clear-attachments
  "C-c C-z" #'bb-agent-compose-back
  "C-c C-g" #'bb-agent-compose-cancel-edit)

(define-derived-mode bb-agent-compose-mode text-mode "bb compose"
  "Major mode of the bb composer.
\\{bb-agent-compose-mode-map}"
  (setq-local header-line-format '(:eval (string-replace "%" "%%" (bb-agent-compose--header))))
  (add-hook 'completion-at-point-functions #'bb-agent-compose-completion-at-point nil t))

(defun bb-agent-compose--find (thread-id)
  "Return the composer buffer of THREAD-ID, or nil."
  (seq-find (lambda (buffer)
              (and (eq (buffer-local-value 'major-mode buffer) 'bb-agent-compose-mode)
                   (equal (buffer-local-value 'bb-agent-compose-thread-id buffer) thread-id)))
            (buffer-list)))

(defun bb-agent-compose--buffer (thread-id)
  "Return the composer buffer of THREAD-ID, creating it."
  (or (bb-agent-compose--find thread-id)
      (with-current-buffer (generate-new-buffer (format "*bb compose: %s*" thread-id))
        (bb-agent-compose-mode)
        (setq bb-agent-compose-thread-id thread-id)
        (current-buffer))))

(defun bb-agent-compose-show (thread-id thread-buffer &optional no-select)
  "Show the composer of THREAD-ID below the window of THREAD-BUFFER.
With NO-SELECT, keep the thread's window selected."
  (let* ((buffer (bb-agent-compose--buffer thread-id))
         (thread-window (or (get-buffer-window thread-buffer) (selected-window)))
         (below (window-in-direction 'below thread-window))
         (window (or (get-buffer-window buffer)
                     (when (and below (eq (buffer-local-value 'major-mode (window-buffer below))
                                          'bb-agent-compose-mode))
                       (set-window-buffer below buffer)
                       below)
                     (with-selected-window thread-window
                       (display-buffer buffer
                                       `((display-buffer-below-selected)
                                         (window-height . ,bb-agent-compose-height)))))))
    (when window
      (set-window-parameter window 'bb-agent-composer thread-id)
      (add-hook 'window-buffer-change-functions #'bb-agent-compose--tidy-windows)
      (unless no-select
        (select-window window)))
    buffer))

(defun bb-agent-compose--tidy-windows (frame)
  "Delete the composer windows of FRAME whose thread is no longer shown.
A composer window stays while it shows the composer it was opened for
and the frame shows that composer's thread."
  (dolist (window (window-list frame 'no-minibuf))
    (when-let* ((thread-id (window-parameter window 'bb-agent-composer)))
      (let ((composer (bb-agent-compose--find thread-id)))
        (cond
         ((not (eq (window-buffer window) composer))
          (set-window-parameter window 'bb-agent-composer nil))
         ((let ((thread (bb-agent-thread-buffer thread-id)))
            (and thread (get-buffer-window thread frame))))
         ((cdr (window-list frame 'no-minibuf))
          (delete-window window)))))))

;;;###autoload
(defun bb-agent-new-thread ()
  "Start a new bb thread.
Choose its project, machine and model, write the prompt, and send it."
  (interactive)
  (let ((buffer (get-buffer-create "*bb new thread*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'bb-agent-compose-mode)
        ;; Without the machines, the next call sets up the composer again.
        (let ((machine (bb-agent--local-machine)))
          (bb-agent-compose-mode)
          (setq bb-agent-compose-thread-id nil)
          (bb-agent-compose--set :machine machine)
          (bb-agent-compose--set :environment 'checkout))))
    (pop-to-buffer buffer)
    (message "%s" (substitute-command-keys
                   "Project \\[bb-agent-compose-choose-project], machine \\[bb-agent-compose-choose-machine], environment \\[bb-agent-compose-choose-environment], model \\[bb-agent-compose-choose-model]; start with \\[bb-agent-compose-send]"))))

(provide 'bb-agent-compose)

;;; bb-agent-compose.el ends here
