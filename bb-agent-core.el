;;; bb-agent-core.el --- Shared parts of bb-agent  -*- lexical-binding: t; -*-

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

;; Options, the `bb' CLI and `bb-events' runners, and caches shared
;; by the bb-agent buffers.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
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

(defcustom bb-agent-refresh-delay 0.2
  "Seconds to wait after a change notification before refreshing a buffer."
  :type 'number)

(defcustom bb-agent-change-functions nil
  "Functions called with each change line from bb-events.
Each function receives the line as an alist with symbol keys, such
as `Type', `Entity', `Id', `Changes' and `Metadata'."
  :type 'hook)

(defconst bb-agent-events-minimum-version "0.3.0"
  "Oldest bb-events that has every command bb-agent uses.")


;;; Running commands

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

(defun bb-agent--run-events (&rest args)
  "Run bb-events with ARGS and return a vow for its parsed one-line output."
  (let ((default-directory (bb-agent--local-directory)))
    (vow-then (apply #'vow-process (car bb-agent-events-command)
                     (append (cdr bb-agent-events-command) args))
              (lambda (output) (bb-agent--parse-json (string-trim output))))))

(defun bb-agent--stderr-error-line (text)
  "Return the first \"Error:\" line of TEXT without its prefix and HTTP status.
Return nil when TEXT has no such line."
  (when-let* ((line (seq-find (lambda (line) (string-prefix-p "Error:" line))
                              (split-string text "\n" t))))
    (replace-regexp-in-string "\\`Error: *\\(?:HTTP [0-9]+: *\\)?" "" (string-trim line))))

(defun bb-agent--error-message (reason)
  "Return a one-line message for the rejection REASON of a command.
When the command printed an \"Error:\" line, the message is that
line without its prefix and HTTP status."
  (pcase reason
    (`(vow-process-failed ,command ,_status ,code ,stderr)
     (let* ((name (string-join (seq-take command 3) " "))
            (lines (split-string (string-trim (or stderr "")) "\n" t))
            (error-line (bb-agent--stderr-error-line (or stderr ""))))
       (if error-line
           (format "%s: %s" name error-line)
         (format "%s exited with %s: %s" name code (string-trim (or (car lines) ""))))))
    (`(,symbol . ,data) (error-message-string (cons symbol data)))
    (_ (format "%S" reason))))

(defun bb-agent--report (reason)
  "Show the rejection REASON of a command in the echo area.
A buffer killed while it waited is not reported."
  (unless (eq (car-safe reason) 'vow-buffer-killed)
    (message "bb: %s" (bb-agent--error-message reason))))

(defun bb-agent--with-text-file (text function)
  "Write TEXT to a private temporary file and call FUNCTION with its name.
FUNCTION returns a vow.  Delete the file when the vow settles or
when the write or command setup exits before producing a vow."
  (let* ((file (make-temp-file "bb-agent-"))
         (cleanup (lambda () (ignore-errors (delete-file file))))
         (started nil))
    (unwind-protect
        (progn
          (set-file-modes file #o600)
          (let ((coding-system-for-write 'utf-8-unix))
            (with-temp-file file
              (insert text)))
          (prog1 (vow-finally (funcall function file) cleanup)
            (setq started t)))
      (unless started
        (funcall cleanup)))))

(defun bb-agent--action (vow done)
  "Report the outcome of VOW: call DONE with its value, or show its error."
  (vow-catch (vow-then vow done) #'bb-agent--report))


;;; Line processes

(defun bb-agent--split-lines (pending chunk)
  "Split PENDING followed by CHUNK into complete lines.
Return (LINES . REST), where LINES are the complete lines in order
and REST is the text after the last newline."
  (let* ((text (concat pending chunk))
         (parts (split-string text "\n")))
    (cons (butlast parts) (car (last parts)))))

(defun bb-agent--dispatch-line (line on-record)
  "Parse one bb-events LINE and call ON-RECORD with the event object."
  (unless (string-blank-p line)
    (condition-case err
        (let ((record (bb-agent--parse-json line)))
          (if (and (string-prefix-p "{" (string-trim-left line))
                   (stringp (alist-get 'Type record)))
              (funcall on-record record)
            (message "bb: ignored a bb-events line without a record type")))
      (json-error (message "bb: ignored a malformed bb-events line"))
      (error (message "bb: handling a bb-events line failed: %s"
                      (error-message-string err))))))

(defun bb-agent--start-lines (name args on-record on-exit)
  "Run bb-events with ARGS as process NAME and call ON-RECORD per line.
ON-RECORD receives each record as an alist.  ON-EXIT receives the
status text after the last record, with the error that bb-events
printed, except on an explicit stop.
Return the process or a string that explains why it could not start."
  (let ((stderr (generate-new-buffer (format " *%s stderr*" name))))
    (condition-case err
        (let* ((default-directory (bb-agent--local-directory))
               (process (make-process
                         :name name
                         :command (append bb-agent-events-command args)
                         :buffer nil
                         :stderr stderr
                         :coding 'utf-8-unix
                         :connection-type 'pipe
                         :noquery t
                         :filter
                         (lambda (process chunk)
                           (unless (process-get process 'bb-agent-stopping)
                             (let ((split (bb-agent--split-lines (process-get process 'bb-agent-pending) chunk)))
                               ;; Update the carry first: a callback may run a recursive read.
                               (process-put process 'bb-agent-pending (cdr split))
                               (dolist (line (car split))
                                 (unless (process-get process 'bb-agent-stopping)
                                   (bb-agent--dispatch-line line on-record))))))
                         :sentinel
                         (lambda (process event)
                           (unless (or (process-live-p process) (process-get process 'bb-agent-exited))
                             (process-put process 'bb-agent-exited t)
                             (unwind-protect
                                 (when-let* ((tail (process-get process 'bb-agent-pending)))
                                   ;; A complete last record may be missing its newline.
                                   (unless (process-get process 'bb-agent-stopping)
                                     (bb-agent--dispatch-line tail on-record)))
                               (process-put process 'bb-agent-pending nil)
                               (let* ((stopping (process-get process 'bb-agent-stopping))
                                      (reason (unless stopping (bb-agent--stderr-reason stderr))))
                                 (bb-agent--kill-stderr stderr)
                                 (unless stopping
                                   (funcall on-exit (concat (string-trim event)
                                                            (when reason (concat ": " reason))))))))))))
          ;; The default sentinel writes its own line into the buffer.
          (when-let* ((pipe (get-buffer-process stderr)))
            (set-process-sentinel pipe #'ignore))
          process)
      ((error quit)
       (bb-agent--kill-stderr stderr)
       (if (eq (car err) 'quit)
           (signal (car err) (cdr err))
         (format "%s: %s" (car bb-agent-events-command) (error-message-string err)))))))

(defun bb-agent--stderr-reason (buffer)
  "Return the error line in the stderr BUFFER of an exited process, or nil.
Without an \"Error:\" line, it is the first line that is not blank."
  (when (buffer-live-p buffer)
    (when-let* ((pipe (get-buffer-process buffer)))
      ;; A child that still holds the pipe must not keep Emacs waiting.
      (cl-loop repeat 100
               while (and (process-live-p pipe) (accept-process-output pipe 0.1 nil 1))))
    (when (buffer-live-p buffer)
      (let ((text (string-trim (with-current-buffer buffer (buffer-string)))))
        (unless (string-empty-p text)
          (truncate-string-to-width (or (bb-agent--stderr-error-line text)
                                        (car (split-string text "\n")))
                                    200 nil nil "…"))))))

(defun bb-agent--kill-stderr (buffer)
  "Dispose of the event process's stderr BUFFER and pipe."
  (when (buffer-live-p buffer)
    (when-let* ((pipe (get-buffer-process buffer)))
      (delete-process pipe))
    (kill-buffer buffer)))

(defun bb-agent--stop-lines (process)
  "Stop the event PROCESS without calling its exit handler."
  (when (processp process)
    (process-put process 'bb-agent-stopping t)
    (when (process-live-p process)
      (delete-process process))))

(defvar bb-agent--events-version-checked nil
  "Non-nil once bb-events was found to be new enough.")

(defun bb-agent--version< (a b)
  "Return non-nil when the version string A is older than B."
  (version-list-< (version-to-list a) (version-to-list b)))

(defun bb-agent-check-events-version ()
  "Signal an error unless bb-events is installed and new enough."
  (unless bb-agent--events-version-checked
    (let ((version (condition-case nil
                       (string-trim
                        (with-output-to-string
                          (let ((default-directory (bb-agent--local-directory)))
                            (apply #'call-process (car bb-agent-events-command) nil standard-output nil
                                   (append (cdr bb-agent-events-command) '("--version"))))))
                     (error nil))))
      (cond
       ((or (null version) (not (string-match-p "\\`[0-9]+\\(?:\\.[0-9]+\\)*\\'" version)))
        (user-error "Cannot run bb-events; install it and set `bb-agent-events-command'"))
       ((bb-agent--version< version bb-agent-events-minimum-version)
        (user-error "The bb-events %s is too old; bb-agent needs %s or newer"
                    version bb-agent-events-minimum-version))
       (t (setq bb-agent--events-version-checked t))))))


;;; Refreshing buffers

(defvar-local bb-agent--refresh-function nil
  "Function that refreshes the current buffer and returns a vow.")

(defvar-local bb-agent--refresh-timer nil
  "Timer of the pending refresh of the current buffer.")

(defvar-local bb-agent--refresh-running nil
  "Non-nil while a refresh of the current buffer runs.")

(defvar-local bb-agent--refresh-again nil
  "Non-nil when the current buffer needs another refresh after this one.")

(defun bb-agent--cancel-refresh ()
  "Cancel the pending refresh of the current buffer."
  (when bb-agent--refresh-timer
    (cancel-timer bb-agent--refresh-timer)
    (setq bb-agent--refresh-timer nil)))

(defun bb-agent--refresh-now (buffer)
  "Refresh BUFFER, or mark it to refresh again if a refresh runs."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (bb-agent--cancel-refresh)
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

(defun bb-agent--schedule-refresh (buffer &optional delay)
  "Refresh BUFFER after DELAY or `bb-agent-refresh-delay', once."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (unless bb-agent--refresh-timer
        (setq bb-agent--refresh-timer
              (run-with-timer (or delay bb-agent-refresh-delay) nil
                              #'bb-agent--refresh-now buffer))))))


;;; Reading choices

(defun bb-agent--read-choice (prompt choices &optional default)
  "Read one of CHOICES with PROMPT and return its value.
CHOICES is a list of (KEY VALUE NOTE): KEY is what the user types, so
it holds no spaces, and NOTE describes it beside the candidate.
DEFAULT is the key offered first."
  (let* ((completion-extra-properties
          (list :annotation-function
                (lambda (key)
                  (when-let* ((note (nth 2 (assoc key choices))))
                    (concat "  " (propertize note 'face 'completions-annotations))))))
         (key (completing-read (format-prompt prompt default) (mapcar #'car choices)
                               nil t nil nil default)))
    (nth 1 (assoc key choices))))


;;; Caches

(defvar bb-agent--cache (make-hash-table :test #'equal)
  "Cached CLI outputs, keyed by the arguments.")

(defun bb-agent--cached-json (&rest args)
  "Return the parsed output of the bb CLI ARGS, from the cache when present.
The call waits for the CLI, so use it in interactive commands only."
  (or (gethash args bb-agent--cache)
      (puthash args (vow-wait (apply #'bb-agent--run-json args)) bb-agent--cache)))

(defun bb-agent--cache-peek (&rest args)
  "Return the cached output of the bb CLI ARGS, or nil, without running it."
  (gethash args bb-agent--cache))

(defun bb-agent-clear-cache ()
  "Forget the cached projects, machines and providers."
  (interactive)
  (clrhash bb-agent--cache))

(defun bb-agent--projects ()
  "Return the bb projects."
  (bb-agent--cached-json "project" "list"))

(defun bb-agent--machines ()
  "Return the bb machines."
  (bb-agent--cached-json "machine" "list"))

(defun bb-agent--providers ()
  "Return the enabled bb providers."
  (bb-agent--cached-json "provider" "list"))

(defun bb-agent--provider-models (provider-id)
  "Return the models of PROVIDER-ID."
  (bb-agent--cached-json "provider" "models" provider-id))

(defun bb-agent--name-of (id items)
  "Return the name of the item with ID among ITEMS, or ID."
  (or (alist-get 'name (seq-find (lambda (item) (equal (alist-get 'id item) id)) items)) id))

(defun bb-agent--short-machine (name names)
  "Return the short form of the machine NAME among the machine NAMES.
The part up to a hyphen that every name in NAMES shares is dropped, so
machines named team-a and team-b show as a and b."
  (let* ((names (seq-filter #'stringp names))
         (prefix (and (cdr names) (try-completion "" names))))
    (if (and (stringp name) (stringp prefix) (string-match "\\`.*-" prefix)
             (string-prefix-p (match-string 0 prefix) name)
             (< (length (match-string 0 prefix)) (length name)))
        (substring name (length (match-string 0 prefix)))
      (or name ""))))

(defun bb-agent--local-machine ()
  "Return the name of the bb machine that runs this Emacs, or nil."
  (seq-find (lambda (name) (equal name (system-name)))
            (mapcar (lambda (machine) (alist-get 'name machine)) (bb-agent--machines))))

(defun bb-agent--server-url ()
  "Return the bb server URL that the bb CLI uses."
  (or (getenv "BB_SERVER_URL")
      (let ((file (expand-file-name "~/.bb/config.json")))
        (when (file-readable-p file)
          (alist-get 'serverUrl (bb-agent--parse-json
                                 (with-temp-buffer (insert-file-contents file) (buffer-string))))))
      "http://127.0.0.1:38886"))

(defun bb-agent--thread-url (thread)
  "Return the GUI's link to THREAD, an alist from `bb thread show'.
Return nil when the project of THREAD is not known."
  (when-let* ((project (alist-get 'projectId thread)))
    (format "%s/projects/%s/threads/%s" (string-trim-right (bb-agent--server-url) "/")
            project (alist-get 'id thread))))

(defun bb-agent--copy-thread-url (thread)
  "Copy the GUI's link to THREAD, or signal an error when it has none."
  (let ((url (or (bb-agent--thread-url thread)
                 (user-error "No link: the project of this thread is not known"))))
    (kill-new url)
    (message "Copied %s" url)))

(provide 'bb-agent-core)

;;; bb-agent-core.el ends here
