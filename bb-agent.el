;;; bb-agent.el --- Follow and drive bb agent threads  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Version: 0.0.1
;; Keywords: tools processes
;; Package-Requires: ((emacs "31.1") (vow "0.0.1"))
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

;; bb-agent.el is an Emacs frontend for bb (https://github.com/get-bb/bb),
;; the agent IDE that runs coding agents in threads.  It uses bb as a
;; headless component: every action is a call to the `bb' CLI, and
;; live updates come from `bb-events' (https://github.com/conao3/ts-bb-events),
;; which streams the bb server's change notifications as JSON lines.
;;
;; Start with M-x bb-agent.  It lists the threads and keeps the list up to
;; date.  RET opens a thread's conversation, which grows while the
;; agent works.  `t' sends a message, `a' answers a pending approval,
;; and `+' starts a new thread.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'tabulated-list)
(require 'vow)

(defgroup bb-agent nil
  "Follow and drive bb agent threads."
  :group 'tools
  :link '(url-link :tag "Github" "https://github.com/conao3/bb-agent.el"))

(defcustom bb-agent-cli-command '("bb")
  "Command that runs the bb CLI, as a program and its leading arguments."
  :type '(repeat string))

(defcustom bb-agent-events-command '("bb-events")
  "Command that runs bb-events, as a program and its leading arguments."
  :type '(repeat string))

(defcustom bb-agent-thread-log-limit 20
  "Number of user turns that a thread buffer shows."
  :type 'natnum)

(defcustom bb-agent-refresh-delay 0.2
  "Seconds to wait after a change notification before refreshing a buffer."
  :type 'number)

(defcustom bb-agent-change-functions nil
  "Functions called with each line from bb-events.
Each function receives the line as an alist with symbol keys, such
as `Type', `Entity', `Id', `Changes' and `Metadata'."
  :type 'hook)

(defconst bb-agent--thread-list-buffer-name "*bb threads*"
  "Name of the thread list buffer.")


;;; Running the bb CLI

(defun bb-agent--local-directory ()
  "Return a local directory to run commands in."
  (if (and (not (file-remote-p default-directory))
           (file-directory-p default-directory))
      default-directory
    (expand-file-name "~/")))

(defun bb-agent--run (&rest args)
  "Run the bb CLI with ARGS and return a vow for its standard output."
  (let ((default-directory (bb-agent--local-directory)))
    (apply #'vow-process (car bb-agent-cli-command) (append (cdr bb-agent-cli-command) args))))

(defun bb-agent--parse-json (string)
  "Parse STRING as JSON into alists and lists."
  (json-parse-string string
                     :object-type 'alist
                     :array-type 'list
                     :null-object nil
                     :false-object nil))

(defun bb-agent--run-json (&rest args)
  "Run the bb CLI with ARGS and `--json' and return a vow for the parsed output."
  (vow-then (apply #'bb-agent--run (append args '("--json"))) #'bb-agent--parse-json))

(defun bb-agent--error-message (reason)
  "Return a one-line message for the rejection REASON of a bb call."
  (pcase reason
    (`(vow-process-failed ,command ,_status ,code ,stderr)
     (format "%s exited with %s: %s"
             (string-join (seq-take command 3) " ")
             code
             (string-trim (or stderr ""))))
    (`(,symbol . ,data) (error-message-string (cons symbol data)))
    (_ (format "%S" reason))))

(defun bb-agent--report (reason)
  "Show the rejection REASON of a bb call in the echo area.
A buffer killed while it waited is not reported."
  (unless (eq (car-safe reason) 'vow-buffer-killed)
    (message "bb: %s" (bb-agent--error-message reason))))

(defun bb-agent--with-text-file (text function)
  "Write TEXT to a private temporary file and call FUNCTION with its name.
FUNCTION returns a vow.  The file is deleted when the vow settles."
  (let ((file (make-temp-file "bb-message-")))
    (set-file-modes file #o600)
    (with-temp-file file
      (insert text))
    (vow-finally (funcall function file)
                 (lambda () (ignore-errors (delete-file file))))))


;;; Change notifications

(defvar bb-agent--events-process nil
  "The running bb-events process, or nil.")

(defvar bb-agent--events-state 'stopped
  "State of the bb-events connection.
One of `stopped', `connecting', `connected' and `disconnected'.")

(defvar bb-agent--events-detail nil
  "Short text that explains `bb-agent--events-state'.")

(defun bb-agent--split-lines (pending chunk)
  "Split PENDING followed by CHUNK into complete lines.
Return (LINES . REST), where LINES are the complete lines in order
and REST is the text after the last newline."
  (let* ((text (concat pending chunk))
         (parts (split-string text "\n")))
    (cons (butlast parts) (car (last parts)))))

(defun bb-agent--events-set-state (state detail)
  "Set the bb-events STATE with DETAIL and update the bb buffers."
  (setq bb-agent--events-state state
        bb-agent--events-detail detail)
  (force-mode-line-update t))

(defun bb-agent--dispatch-line (line)
  "Parse LINE from bb-events and run `bb-agent-change-functions' with it."
  (unless (string-empty-p (string-trim line))
    (condition-case err
        (let ((record (bb-agent--parse-json line)))
          (pcase (alist-get 'Type record)
            ("connected" (bb-agent--events-set-state 'connected nil))
            ("disconnected"
             (bb-agent--events-set-state
              'disconnected
              (format "code %s" (alist-get 'Code record)))))
          (dolist (function bb-agent-change-functions)
            (condition-case err
                (funcall function record)
              (error (message "bb: %s failed: %s"
                              function (error-message-string err))))))
      (json-error (message "bb: ignored a bb-events line: %s"
                           (error-message-string err))))))

(defun bb-agent--events-filter (process chunk)
  "Handle CHUNK of output from the bb-events PROCESS."
  (let ((split (bb-agent--split-lines (or (process-get process 'bb-agent-pending) "") chunk)))
    (process-put process 'bb-agent-pending (cdr split))
    (mapc #'bb-agent--dispatch-line (car split))))

(defun bb-agent--events-sentinel (process event)
  "Record that the bb-events PROCESS changed with EVENT."
  (unless (process-live-p process)
    (when (eq process bb-agent--events-process)
      (setq bb-agent--events-process nil)
      (bb-agent--events-set-state 'stopped (string-trim event)))))

;;;###autoload
(defun bb-agent-events-start ()
  "Start bb-events so that the bb buffers follow the server.
When bb-events cannot start, record why in the mode line instead of
signaling, so that the buffers still open without live updates."
  (interactive)
  (unless (process-live-p bb-agent--events-process)
    (condition-case err
        (let ((default-directory (bb-agent--local-directory)))
          (setq bb-agent--events-process
                (make-process
                 :name "bb-events"
                 :command (append bb-agent-events-command
                                  '("changes" "follow-changes"
                                    "--targets" "Kind=thread-list"))
                 :buffer nil
                 :stderr (get-buffer-create " *bb-events stderr*")
                 :connection-type 'pipe
                 :noquery t
                 :filter #'bb-agent--events-filter
                 :sentinel #'bb-agent--events-sentinel))
          (bb-agent--events-set-state 'connecting nil))
      (error
       (setq bb-agent--events-process nil)
       (bb-agent--events-set-state
        'stopped (format "%s: %s" (car bb-agent-events-command)
                         (error-message-string err)))
       (message "bb: cannot start bb-events (%s); set `bb-agent-events-command'"
                (error-message-string err))))))

(defun bb-agent-events-stop ()
  "Stop bb-events."
  (interactive)
  (when (process-live-p bb-agent--events-process)
    (delete-process bb-agent--events-process))
  (setq bb-agent--events-process nil)
  (bb-agent--events-set-state 'stopped nil))

(defun bb-agent--events-status ()
  "Return a short description of the bb-events connection."
  (pcase bb-agent--events-state
    ('connected "live")
    ('connecting "connecting")
    ('disconnected (format "reconnecting (%s)" bb-agent--events-detail))
    (_ (if bb-agent--events-detail
           (format "not following (%s; M-x bb-agent-events-start)" bb-agent--events-detail)
         "not following (M-x bb-agent-events-start)"))))


;;; Refreshing buffers

(defvar-local bb-agent--refresh-function nil
  "Function that refreshes the current buffer and returns a vow.")

(defvar-local bb-agent--refresh-timer nil
  "Timer of the pending refresh of the current buffer.")

(defvar-local bb-agent--refresh-running nil
  "Non-nil while a refresh of the current buffer runs.")

(defvar-local bb-agent--refresh-again nil
  "Non-nil when the current buffer needs another refresh after this one.")

(defun bb-agent--refresh-now (buffer)
  "Refresh BUFFER, or mark it to refresh again if a refresh runs."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq bb-agent--refresh-timer nil)
      (if bb-agent--refresh-running
          (setq bb-agent--refresh-again t)
        (setq bb-agent--refresh-running t
              bb-agent--refresh-again nil)
        (vow-finally
         (vow-catch (funcall bb-agent--refresh-function) #'bb-agent--report)
         (lambda ()
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               (setq bb-agent--refresh-running nil)
               (when bb-agent--refresh-again
                 (bb-agent--refresh-now buffer))))))))))

(defun bb-agent--schedule-refresh (buffer)
  "Refresh BUFFER after `bb-agent-refresh-delay' unless one is already scheduled."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (unless bb-agent--refresh-timer
        (setq bb-agent--refresh-timer
              (run-with-timer bb-agent-refresh-delay nil #'bb-agent--refresh-now buffer))))))

(defun bb-agent--list-relevant-p (record)
  "Return non-nil when RECORD changes what the thread list shows."
  (let ((metadata (alist-get 'Metadata record)))
    (or (cl-some (lambda (change) (not (equal change "events-appended")))
                 (alist-get 'Changes record))
        (assq 'StatusChange metadata)
        (assq 'HasPendingInteraction metadata))))

(defvar-local bb-agent--thread-id nil
  "Id of the thread that the current buffer shows.")

(defun bb-agent--thread-buffers (thread-id)
  "Return the live thread buffers that show THREAD-ID."
  (seq-filter (lambda (buffer)
                (equal (buffer-local-value 'bb-agent--thread-id buffer) thread-id))
              (buffer-list)))

(defun bb-agent--handle-change (record)
  "Refresh the bb buffers that RECORD affects."
  (pcase (alist-get 'Type record)
    ("connected"
     (dolist (buffer (buffer-list))
       (when (buffer-local-value 'bb-agent--refresh-function buffer)
         (bb-agent--schedule-refresh buffer))))
    ("changed"
     (when (equal (alist-get 'Entity record) "thread")
       (when (bb-agent--list-relevant-p record)
         (bb-agent--schedule-refresh (get-buffer bb-agent--thread-list-buffer-name)))
       (mapc #'bb-agent--schedule-refresh (bb-agent--thread-buffers (alist-get 'Id record)))))))

(add-hook 'bb-agent-change-functions #'bb-agent--handle-change)


;;; Thread list

(defvar-local bb-agent--threads nil
  "Threads that the thread list shows, as parsed from the bb CLI.")

(defvar-local bb-agent--projects nil
  "Alist of project ids to project names.")

(defun bb-agent--format-time (milliseconds)
  "Format the epoch MILLISECONDS as a short local time."
  (if (numberp milliseconds)
      (format-time-string "%m-%d %H:%M" (/ milliseconds 1000.0))
    ""))

(defun bb-agent--thread-title (thread)
  "Return the title of THREAD."
  (or (alist-get 'title thread) (alist-get 'titleFallback thread) (alist-get 'id thread)))

(defun bb-agent--thread-entry (thread projects)
  "Return the tabulated list entry of THREAD, naming projects from PROJECTS."
  (let ((id (alist-get 'id thread)))
    (list id
          (vector (if (alist-get 'hasPendingInteraction thread)
                      (propertize "!" 'face 'warning)
                    "")
                  (or (alist-get 'status thread) "")
                  (or (alist-get (alist-get 'projectId thread) projects nil nil #'equal) "")
                  (bb-agent--format-time (alist-get 'updatedAt thread))
                  (bb-agent--thread-title thread)))))

(defun bb-agent--thread-entries (threads projects)
  "Return tabulated list entries of THREADS, newest first, using PROJECTS."
  (mapcar (lambda (thread) (bb-agent--thread-entry thread projects))
          (sort (copy-sequence threads)
                :key (lambda (thread) (or (alist-get 'updatedAt thread) 0))
                :reverse t)))

(vow-defun bb-agent--thread-list-refresh ()
  "Fetch the threads and redraw the current thread list buffer."
  (let ((buffer (current-buffer)))
    (unless bb-agent--projects
      (let ((projects (vow-await (bb-agent--run-json "project" "list"))))
        (when (buffer-live-p buffer)
          (setq bb-agent--projects
                (mapcar (lambda (project)
                          (cons (alist-get 'id project) (alist-get 'name project)))
                        projects)))))
    (let ((threads (vow-await (bb-agent--run-json "thread" "list"))))
      (setq bb-agent--threads threads
            tabulated-list-entries (bb-agent--thread-entries threads bb-agent--projects))
      (tabulated-list-print t))))

(defun bb-agent--thread-list-status ()
  "Return the mode line status of the thread list."
  (format " [%s, %d threads, %d waiting]"
          (bb-agent--events-status)
          (length bb-agent--threads)
          (cl-count-if (lambda (thread) (alist-get 'hasPendingInteraction thread))
                       bb-agent--threads)))

(defvar-keymap bb-agent-thread-list-mode-map
  :doc "Keymap of `bb-agent-thread-list-mode'."
  "RET" #'bb-agent-thread-list-open
  "t" #'bb-agent-thread-send
  "a" #'bb-agent-thread-respond
  "+" #'bb-agent-thread-spawn
  "D" #'bb-agent-thread-archive)

(define-derived-mode bb-agent-thread-list-mode tabulated-list-mode "bb threads"
  "Major mode that lists bb threads and follows their changes.
\\{bb-agent-thread-list-mode-map}"
  (setq tabulated-list-format [("!" 1 t)
                               ("Status" 9 t)
                               ("Project" 14 t)
                               ("Updated" 11 t)
                               ("Title" 0 t)]
        tabulated-list-padding 1)
  (setq-local bb-agent--refresh-function #'bb-agent--thread-list-refresh)
  (setq-local revert-buffer-function
              (lambda (&rest _) (bb-agent--refresh-now (current-buffer))))
  (setq-local mode-line-process '(:eval (bb-agent--thread-list-status)))
  (tabulated-list-init-header))

;;;###autoload
(defun bb-agent ()
  "List the bb threads and follow their changes."
  (interactive)
  (bb-agent-events-start)
  (let ((buffer (get-buffer-create bb-agent--thread-list-buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'bb-agent-thread-list-mode)
        (bb-agent-thread-list-mode)))
    (bb-agent--refresh-now buffer)
    (pop-to-buffer-same-window buffer)))

(defun bb-agent--current-thread-id ()
  "Return the id of the thread at point or of the current thread buffer."
  (or bb-agent--thread-id
      (and (derived-mode-p 'bb-agent-thread-list-mode) (tabulated-list-get-id))
      (user-error "No bb thread here")))

(defun bb-agent-thread-list-open ()
  "Open the conversation of the thread at point."
  (interactive)
  (bb-agent-thread-open (bb-agent--current-thread-id)))


;;; Thread buffer

(defvar-local bb-agent--thread-title nil
  "Title of the thread that the current buffer shows.")

(vow-defun bb-agent--thread-refresh ()
  "Fetch the conversation and redraw the current thread buffer."
  (let* ((id bb-agent--thread-id)
         (log (vow-await (bb-agent--run "thread" "log" id "--format" "minimal"
                                  "--limit" (number-to-string bb-agent-thread-log-limit))))
         (windows (get-buffer-window-list (current-buffer) nil t))
         (at-end (mapcar (lambda (window) (= (window-point window) (point-max))) windows))
         (line (line-number-at-pos))
         (inhibit-read-only t))
    (erase-buffer)
    (insert log)
    (cl-mapc (lambda (window end)
               (when end
                 (set-window-point window (point-max))))
             windows at-end)
    (if (or (null windows) (cl-some #'identity at-end))
        (goto-char (point-max))
      (goto-char (point-min))
      (forward-line (1- line)))))

(defun bb-agent--thread-header ()
  "Return the header line of a thread buffer."
  (format " %s   bb: %s   t: send  a: answer  g: refresh"
          (or bb-agent--thread-title bb-agent--thread-id)
          (bb-agent--events-status)))

(defvar-keymap bb-agent-thread-mode-map
  :doc "Keymap of `bb-agent-thread-mode'."
  :parent special-mode-map
  "t" #'bb-agent-thread-send
  "a" #'bb-agent-thread-respond)

(define-derived-mode bb-agent-thread-mode special-mode "bb thread"
  "Major mode that shows a bb thread's conversation as it grows.
\\{bb-agent-thread-mode-map}"
  (setq-local bb-agent--refresh-function #'bb-agent--thread-refresh)
  (setq-local revert-buffer-function
              (lambda (&rest _) (bb-agent--refresh-now (current-buffer))))
  (setq-local header-line-format '(:eval (bb-agent--thread-header)))
  (setq-local truncate-lines nil))

(defun bb-agent--thread-title-of (thread-id)
  "Return the title of THREAD-ID from the thread list, or nil."
  (when-let* ((list (get-buffer bb-agent--thread-list-buffer-name))
              (thread (seq-find (lambda (thread) (equal (alist-get 'id thread) thread-id))
                                (buffer-local-value 'bb-agent--threads list))))
    (bb-agent--thread-title thread)))

(defun bb-agent-thread-open (thread-id)
  "Open the conversation of THREAD-ID."
  (interactive (list (read-string "bb thread id: ")))
  (bb-agent-events-start)
  (let* ((title (bb-agent--thread-title-of thread-id))
         (buffer (or (car (bb-agent--thread-buffers thread-id))
                     (generate-new-buffer (format "*bb: %s*" (or title thread-id))))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'bb-agent-thread-mode)
        (bb-agent-thread-mode))
      (setq bb-agent--thread-id thread-id
            bb-agent--thread-title title))
    (bb-agent--refresh-now buffer)
    (pop-to-buffer buffer)))


;;; Sending, answering and starting threads

(defun bb-agent-thread-send (thread-id text)
  "Send TEXT to THREAD-ID as the next message."
  (interactive (let ((id (bb-agent--current-thread-id)))
                 (list id (read-string (format "Send to %s: "
                                               (or (bb-agent--thread-title-of id) id))))))
  (when (string-empty-p (string-trim text))
    (user-error "Empty message"))
  (vow-catch
   (vow-then (bb-agent--with-text-file
              text (lambda (file) (bb-agent--run "thread" "tell" thread-id "--message-file" file)))
             (lambda (_) (message "bb: sent to %s" thread-id)))
   #'bb-agent--report))

(defun bb-agent--interaction-label (interaction)
  "Return a one-line description of the pending INTERACTION."
  (let* ((payload (alist-get 'payload interaction))
         (subject (alist-get 'subject payload)))
    (string-join
     (delq nil (list (alist-get 'kind payload)
                     (alist-get 'command subject)
                     (alist-get 'path subject)
                     (alist-get 'reason payload)))
     ": ")))

(defun bb-agent--interaction-actions (interaction)
  "Return the bb CLI actions that can answer INTERACTION, as an alist.
Each element is (LABEL . ARGS), where ARGS follow `bb thread interactions'."
  (pcase (alist-get 'kind (alist-get 'payload interaction))
    ("approval" '(("approve" "approve") ("deny" "deny")))
    ("permission" '(("grant for this turn" "grant" "--scope" "turn")
                    ("grant for the session" "grant" "--scope" "session")
                    ("deny" "deny")))
    (_ nil)))

(defun bb-agent--pending-interactions (thread-id)
  "Return the pending interactions of THREAD-ID, waiting for the bb CLI."
  (seq-filter (lambda (interaction)
                (equal (alist-get 'status interaction) "pending"))
              (vow-wait (bb-agent--run-json "thread" "interactions" "list" thread-id))))

(defun bb-agent-thread-respond (thread-id)
  "Answer a pending approval or permission request of THREAD-ID."
  (interactive (list (bb-agent--current-thread-id)))
  (let* ((choices (mapcar (lambda (interaction)
                            (cons (bb-agent--interaction-label interaction) interaction))
                          (bb-agent--pending-interactions thread-id)))
         (interaction (cond
                       ((null choices)
                        (user-error "Nothing is waiting for an answer in %s" thread-id))
                       ((null (cdr choices)) (cdar choices))
                       (t (cdr (assoc (completing-read "Answer: " choices nil t) choices)))))
         (label (bb-agent--interaction-label interaction))
         (actions (or (bb-agent--interaction-actions interaction)
                      (user-error "Answer this one with `bb thread interactions answer %s %s'"
                                  (alist-get 'id interaction) thread-id)))
         (args (cdr (assoc (completing-read (format "%s: " label) actions nil t) actions))))
    (vow-catch
     (vow-then (apply #'bb-agent--run "thread" "interactions" (car args) (alist-get 'id interaction)
                      thread-id (cdr args))
               (lambda (_) (message "bb: %s %s" (car args) label)))
     #'bb-agent--report)))

(defun bb-agent--read-project ()
  "Read a bb project and return its id."
  (let ((projects (mapcar (lambda (project)
                            (cons (alist-get 'name project) (alist-get 'id project)))
                          (vow-wait (bb-agent--run-json "project" "list")))))
    (cdr (assoc (completing-read "Project: " projects nil t) projects))))

(defun bb-agent--spawned-thread-id (output)
  "Return the thread id in the OUTPUT of `bb thread spawn --json'."
  (or (alist-get 'id output) (alist-get 'id (alist-get 'thread output))))

(defun bb-agent--read-machine ()
  "Read a bb machine, defaulting to the one named after this host."
  (let* ((names (mapcar (lambda (machine) (alist-get 'name machine))
                        (vow-wait (bb-agent--run-json "machine" "list"))))
         (local (seq-find (lambda (name) (equal name (system-name))) names)))
    (completing-read (format-prompt "Machine" local) names nil t nil nil local)))

(defun bb-agent-thread-spawn (project-id machine prompt)
  "Start a new bb thread in PROJECT-ID on MACHINE with PROMPT and open it.
The thread works in the project's checkout on MACHINE, as the GUI does
by default, without creating a worktree."
  (interactive (list (bb-agent--read-project) (bb-agent--read-machine)
                     (read-string "Prompt: ")))
  (when (string-empty-p (string-trim prompt))
    (user-error "Empty prompt"))
  (vow-catch
   (vow-then (bb-agent--with-text-file
              prompt (lambda (file)
                       (bb-agent--run-json "thread" "spawn" "--project" project-id
                                     "--machine" machine "--environment-provider" "project-checkout"
                                     "--prompt-file" file)))
             (lambda (output) (bb-agent-thread-open (bb-agent--spawned-thread-id output))))
   #'bb-agent--report))

(defun bb-agent-thread-archive (thread-id)
  "Archive THREAD-ID."
  (interactive (list (bb-agent--current-thread-id)))
  (when (y-or-n-p (format "Archive %s? " (or (bb-agent--thread-title-of thread-id) thread-id)))
    (vow-catch
     (vow-then (bb-agent--run "thread" "archive" thread-id)
               (lambda (_)
                 (message "bb: archived %s" thread-id)
                 (bb-agent--schedule-refresh (get-buffer bb-agent--thread-list-buffer-name))))
     #'bb-agent--report)))

(provide 'bb-agent)

;;; bb-agent.el ends here
