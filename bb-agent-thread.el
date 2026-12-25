;;; bb-agent-thread.el --- The bb thread buffer  -*- lexical-binding: t; -*-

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

;; A buffer that shows one bb thread as the GUI's conversation view
;; does, and follows it live: `bb-events threads follow-events' pushes
;; every event, and the buffer redraws the timeline without moving
;; point.  Pending approvals and questions appear as cards with
;; buttons.  The composer below the conversation sends messages.

;;; Code:

;; `crm-separator' must be special where this file binds it.
(require 'crm)
(require 'bb-agent-core)
(require 'bb-agent-timeline)
(require 'bb-agent-compose)

(declare-function term-char-mode "term")

(defcustom bb-agent-thread-redraw-delay 0.05
  "Seconds to collect events before the thread buffer redraws."
  :type 'number
  :group 'bb-agent)

(defcustom bb-agent-thread-mark-read t
  "Non-nil means opening a thread marks it read, as the GUI does."
  :type 'boolean
  :group 'bb-agent)

(defvar-local bb-agent-thread-id nil
  "Id of the thread that the current buffer shows.")

(defvar-local bb-agent-thread--timeline nil
  "The timeline of the current thread buffer.")

(defvar-local bb-agent-thread--meta nil
  "The output of `bb thread show --json' for the current thread.")

(defvar-local bb-agent-thread--queue nil
  "Queued messages of the current thread, from `bb thread queue list'.")

(defvar-local bb-agent-thread--context nil
  "The context window usage of the current thread, as (USED . TOTAL).")

(defvar-local bb-agent-thread--process nil
  "The bb-events process that follows the current thread.")

(defvar-local bb-agent-thread--connection 'connecting
  "State of the event stream: `connecting', `live', `reconnecting' or a string.")

(defvar-local bb-agent-thread--redraw-timer nil
  "Timer of the pending redraw.")

(defvar-local bb-agent-thread--tick-timer nil
  "Timer that redraws elapsed times while a turn runs.")

(defvar-local bb-agent-thread--loaded nil
  "Non-nil once the first events of the thread arrived.")

(defvar-local bb-agent-thread--responding nil
  "Interaction IDs with a response in flight in this thread.")

(defun bb-agent-thread--buffers (thread-id)
  "Return the live thread buffers that show THREAD-ID."
  (seq-filter (lambda (buffer)
                (equal (buffer-local-value 'bb-agent-thread-id buffer) thread-id))
              (buffer-list)))

(defvar-local bb-agent-thread--goto-seq nil
  "Event sequence number to move to once the thread has read that far.")

(defun bb-agent-thread-goto-seq (buffer seq)
  "Move the thread BUFFER to the item of the event SEQ, now or once it is read."
  (with-current-buffer buffer
    (setq bb-agent-thread--goto-seq seq
          bb-agent-thread--show-unread 'suppressed)
    (bb-agent-thread--schedule-redraw)))

(defun bb-agent-thread--item-of-seq (seq)
  "Return the id of the item that the event SEQ belongs to, or nil."
  (when-let* ((item (seq-find (lambda (item)
                                (and (numberp (bb-agent-item-created-seq item))
                                     (<= (bb-agent-item-created-seq item) seq)
                                     (numberp (bb-agent-item-seq item))
                                     (<= seq (bb-agent-item-seq item))))
                              (bb-agent-timeline-item-list bb-agent-thread--timeline))))
    (bb-agent-item-id item)))

(defvar-local bb-agent-thread--show-unread nil
  "Non-nil until the next redraw has scrolled to the NEW line.")

(defun bb-agent-thread-buffer (thread-id)
  "Return the thread buffer of THREAD-ID, or nil."
  (seq-find (lambda (buffer)
              (eq (buffer-local-value 'major-mode buffer) 'bb-agent-thread-mode))
            (bb-agent-thread--buffers thread-id)))

(defun bb-agent-thread--title ()
  "Return the title of the current thread."
  (or (and bb-agent-thread--timeline (bb-agent-timeline-title bb-agent-thread--timeline))
      (alist-get 'title (alist-get 'thread bb-agent-thread--meta))
      (alist-get 'titleFallback (alist-get 'thread bb-agent-thread--meta))
      bb-agent-thread-id))

(defun bb-agent-thread-running-p (thread-id)
  "Return non-nil when the thread THREAD-ID runs a turn."
  (let ((buffer (bb-agent-thread-buffer thread-id)))
    (if buffer
        (with-current-buffer buffer
          (or (and bb-agent-thread--timeline (bb-agent-timeline-running-p bb-agent-thread--timeline))
              (member (alist-get 'status (alist-get 'thread bb-agent-thread--meta))
                      '("active" "starting"))))
      nil)))


;;; Drawing

(defun bb-agent-thread--anchor-at (position)
  "Return (ANCHOR . OFFSET) for POSITION, the item and the offset in it.
Between items, the item before POSITION is the anchor."
  (let ((at position))
    (unless (get-text-property at 'bb-agent-anchor)
      (let ((change (previous-single-property-change at 'bb-agent-anchor)))
        (setq at (if change (max (point-min) (1- change)) (point-min)))))
    (when-let* ((anchor (get-text-property at 'bb-agent-anchor)))
      (let ((start (or (previous-single-property-change (1+ at) 'bb-agent-anchor) (point-min))))
        (cons anchor (- position start))))))

(defun bb-agent-thread-show-latest (thread-id)
  "Move the windows on the thread buffer of THREAD-ID to its end."
  (when-let* ((buffer (bb-agent-thread-buffer thread-id)))
    (with-current-buffer buffer
      (goto-char (point-max))
      (dolist (window (get-buffer-window-list buffer nil t))
        (set-window-point window (point-max))
        (with-selected-window window (recenter -1))))))

(defun bb-agent-thread--find-anchor (anchor)
  "Return the start of ANCHOR in the buffer, or nil."
  (let ((position (point-min)) found)
    (while (and (not found) position (< position (point-max)))
      (if (equal (get-text-property position 'bb-agent-anchor) anchor)
          (setq found position)
        (setq position (next-single-property-change position 'bb-agent-anchor))))
    found))

(defun bb-agent-thread--save-places ()
  "Return the positions of point and the windows on this buffer."
  (let ((at-end (= (point) (point-max))))
    (list :point (unless at-end (bb-agent-thread--anchor-at (point)))
          :at-end at-end
          :windows (mapcar (lambda (window)
                             (list window
                                   (= (window-point window) (point-max))
                                   (bb-agent-thread--anchor-at (window-point window))
                                   (bb-agent-thread--anchor-at (window-start window))))
                           (get-buffer-window-list (current-buffer) nil t)))))

(defun bb-agent-thread--restore (place)
  "Return the position of PLACE, an (ANCHOR . OFFSET), or nil."
  (when-let* ((start (and place (bb-agent-thread--find-anchor (car place)))))
    (min (point-max) (+ start (cdr place)))))

(defun bb-agent-thread--restore-places (places)
  "Restore point and the windows from PLACES."
  (goto-char (if (plist-get places :at-end)
                 (point-max)
               (or (bb-agent-thread--restore (plist-get places :point)) (point-max))))
  (dolist (window-place (plist-get places :windows))
    (pcase-let ((`(,window ,at-end ,point ,start) window-place))
      (when (window-live-p window)
        (set-window-point window (if at-end (point-max)
                                   (or (bb-agent-thread--restore point) (point-max))))
        (if at-end
            (with-selected-window window
              (save-excursion (goto-char (point-max)) (recenter -1)))
          (when-let* ((position (bb-agent-thread--restore start)))
            (set-window-start window position t)))))))

(defun bb-agent-thread-redraw ()
  "Redraw the current thread buffer, keeping point and the windows in place."
  (interactive)
  (when bb-agent-thread--redraw-timer
    (cancel-timer bb-agent-thread--redraw-timer)
    (setq bb-agent-thread--redraw-timer nil))
  (let ((bounds (and (buffer-narrowed-p) (cons (point-min) (point-max)))))
    (widen)
    (let ((start (and bounds (bb-agent-thread--anchor-at (car bounds))))
          (end (and bounds (bb-agent-thread--anchor-at (cdr bounds))))
          (end-at-max (and bounds (= (cdr bounds) (point-max)))))
      (unwind-protect
          (bb-agent-thread--render)
        (when bounds
          (let ((from (or (bb-agent-thread--restore start) (point-min)))
                (to (if end-at-max (point-max)
                      (or (bb-agent-thread--restore end) (point-max)))))
            (narrow-to-region (min from to) to))))))
  (bb-agent-thread--update-tick))

(defun bb-agent-thread--render ()
  "Replace the contents of the widened thread buffer."
  (let ((places (bb-agent-thread--save-places))
        (inhibit-read-only t))
    (erase-buffer)
    (cond
     ((stringp bb-agent-thread--connection)
      (insert (propertize (format "Cannot follow this thread: %s\n" bb-agent-thread--connection)
                          'face 'bb-agent-failed)))
     ((not bb-agent-thread--loaded)
      (insert (propertize (if (eq bb-agent-thread--connection 'live)
                              "No events yet.\n"
                            "Loading…\n")
                          'face 'shadow))))
    (when bb-agent-thread--timeline
      (bb-agent-timeline-insert bb-agent-thread--timeline))
    (when bb-agent-thread--queue
      (bb-agent-thread--insert-queue bb-agent-thread--queue))
    (when-let* ((tasks (bb-agent-thread--background-tasks)))
      (bb-agent-thread--insert-background tasks))
    (when-let* ((todos (bb-agent-thread--todos)))
      (bb-agent-thread--insert-todos todos))
    (when-let* ((pull (bb-agent-thread--pull-request)))
      (bb-agent-thread--insert-pull-request pull))
    (bb-agent-thread--insert-environment-gone)
    (when (alist-get 'archivedAt (alist-get 'thread bb-agent-thread--meta))
      (insert "\n" (propertize "  This thread is archived.  Press U to unarchive it.\n" 'face 'shadow)))
    (bb-agent-thread--restore-places places)
    (when (and bb-agent-thread--goto-seq bb-agent-thread--timeline
               (>= (bb-agent-timeline-last-seq bb-agent-thread--timeline) bb-agent-thread--goto-seq))
      (when-let* ((id (bb-agent-thread--item-of-seq bb-agent-thread--goto-seq))
                  (position (bb-agent-thread--find-anchor id)))
        (goto-char position)
        (dolist (window (get-buffer-window-list (current-buffer) nil t))
          (set-window-point window position)
          (set-window-start window (save-excursion (goto-char position) (line-beginning-position)) t)))
      (setq bb-agent-thread--goto-seq nil))
    (when (eq bb-agent-thread--show-unread t)
      (when-let* ((position (bb-agent-thread--find-anchor 'unread)))
        (setq bb-agent-thread--show-unread nil)
        (goto-char position)
        (dolist (window (get-buffer-window-list (current-buffer) nil t))
          (set-window-point window position)
          (set-window-start window (save-excursion (goto-char position) (line-beginning-position)) t))))))

(defun bb-agent-thread--title-of (meta)
  "Return the title in META, the output of `bb thread show'."
  (let ((thread (alist-get 'thread meta)))
    (or (alist-get 'title thread) (alist-get 'titleFallback thread))))

(defun bb-agent-thread--queue-text (entry)
  "Return the text of the queued message ENTRY."
  (string-join (delq nil (mapcar (lambda (part) (alist-get 'text part)) (alist-get 'content entry))) " "))

(defun bb-agent-thread--background-tasks ()
  "Return the background task items of the thread that still run."
  (when bb-agent-thread--timeline
    (seq-filter (lambda (item)
                  (and (eq (bb-agent-item-kind item) 'backgroundTask)
                       (equal (alist-get 'taskStatus (bb-agent-item-data item)) "running")))
                (bb-agent-timeline-item-list bb-agent-thread--timeline))))

(defun bb-agent-thread--insert-background (tasks)
  "Insert the running background TASKS as a card with a Stop button.
The GUI shows the same card above its composer."
  (insert "\n" (propertize (format "  Background (%d)" (length tasks)) 'face 'bb-agent-running) "\n")
  (dolist (task tasks)
    (let ((data (bb-agent-item-data task)))
      (bb-agent-timeline--insert-body
       (let ((agents (bb-agent-timeline--get data 'workflow 'agents)))
         (string-join
          (delq nil (list (if (alist-get 'workflowName data)
                              (format "Workflow %s" (alist-get 'workflowName data))
                            (or (alist-get 'description data) "task"))
                          (when agents
                            (format "%d/%d agents"
                                    (seq-count (lambda (agent) (member (alist-get 'state agent) '("done" "failed" "skipped")))
                                               agents)
                                    (length agents)))
                          (unless (alist-get 'workflowName data) (alist-get 'taskType data))))
          "  "))
       'default)))
  (insert "    ")
  (insert-text-button "[Stop]" 'action (lambda (_) (bb-agent-thread-stop)) 'follow-link t)
  (insert "\n"))

(defun bb-agent-thread--todos ()
  "Return the steps of the latest todo list while the thread is active."
  (when (and bb-agent-thread--timeline
             (or (bb-agent-timeline-running-p bb-agent-thread--timeline)
                 (equal (bb-agent-timeline--get bb-agent-thread--meta 'thread 'status) "active")))
    (when-let* ((item (car (seq-filter (lambda (item)
                                         (and (eq (bb-agent-item-kind item) 'planSteps)
                                              (bb-agent-item-completed-at item)))
                                       (bb-agent-timeline-items bb-agent-thread--timeline)))))
      (seq-filter (lambda (step) (not (string-empty-p (string-trim (or (alist-get 'step step) "")))))
                  (alist-get 'steps (bb-agent-item-data item))))))

(defun bb-agent-thread--insert-todos (steps)
  "Insert the todo STEPS as the GUI's todo card."
  (let ((done (seq-count (lambda (step) (member (alist-get 'status step) '("completed" "failed"))) steps)))
    (insert "\n" (propertize (format "  Todos (%d/%d)" done (length steps)) 'face 'bold) "\n")
    (dolist (step steps)
      (let ((status (alist-get 'status step)))
        (insert "    "
                (pcase status
                  ((or "completed" "failed") (propertize (format "✓ %s" (alist-get 'step step)) 'face 'shadow))
                  ("active" (propertize (format "▸ %s" (alist-get 'step step)) 'face 'bb-agent-running))
                  (_ (format "· %s" (alist-get 'step step))))
                "\n")))))

(defconst bb-agent-thread--environment-gone
  '(("destroyed" . "Environment unavailable")
    ("removed" . "Machine removed")
    ("removing" . "Machine is being removed")
    ("cleanup-failed" . "Machine cleanup failed"))
  "Environment statuses that leave a thread read-only, with the GUI's labels.")

(defun bb-agent-thread--insert-environment-gone ()
  "Insert the GUI's card for a thread whose environment is gone."
  (when-let* ((label (cdr (assoc (bb-agent-timeline--get bb-agent-thread--meta 'environment 'status)
                                 bb-agent-thread--environment-gone))))
    (insert "\n  " (propertize label 'face 'bb-agent-failed) "\n"
            "    You can still view this thread's history.\n")
    (when (eq (bb-agent-timeline--get bb-agent-thread--meta 'thread 'canRestoreEnvironment) t)
      (insert "    ")
      (insert-text-button "[Restore workspace]" 'action (lambda (_) (bb-agent-thread-restore-environment))
                          'follow-link t)
      (insert "\n"))))

(defun bb-agent-thread-restore-environment ()
  "Restore the workspace of the thread, when its environment provider can."
  (interactive)
  (let ((id (bb-agent-thread--id))
        (buffer (current-buffer)))
    (bb-agent--action (bb-agent--run "thread" "restore-environment" id)
                      (lambda (_)
                        (message "bb: restoring the workspace")
                        (bb-agent--refresh-now buffer)))))

(defun bb-agent-thread--pull-request ()
  "Return the pull request of the thread's environment, or nil."
  (bb-agent-timeline--get bb-agent-thread--meta 'environment 'pullRequest 'pullRequest))

(defun bb-agent-thread--pull-request-actions (pull)
  "Return the actions the GUI offers for the pull request PULL."
  (let ((open (equal (alist-get 'state pull) "open")))
    (delq nil (list 'open 'copy
                    (when (and open (eq (alist-get 'isDraft pull) t)) 'ready)
                    (when (and open (not (eq (alist-get 'isDraft pull) t))) 'draft)
                    (when open 'merge)))))

(defun bb-agent-thread--pull-request-summary (pull)
  "Return the one-line state of the pull request PULL."
  (let ((checks (alist-get 'checks pull))
        (review (alist-get 'review pull)))
    (string-join
     (delq nil
           (list (format "PR #%s %s%s" (alist-get 'number pull) (or (alist-get 'state pull) "")
                         (if (eq (alist-get 'isDraft pull) t) " (draft)" ""))
                 (when (numberp (alist-get 'totalCount checks))
                   (format "checks %s/%s %s" (alist-get 'passedCount checks)
                           (alist-get 'totalCount checks) (or (alist-get 'state checks) "")))
                 (when-let* ((state (alist-get 'state review)))
                   (unless (equal state "none") (format "review %s" state)))))
     "  ·  ")))

(defun bb-agent-thread--insert-pull-request (pull)
  "Insert the pull request PULL as a card with the GUI's actions."
  (insert "\n  " (propertize (bb-agent-thread--pull-request-summary pull) 'face 'bold) "\n")
  (when-let* ((title (alist-get 'title pull)))
    (bb-agent-timeline--insert-body title 'default))
  (insert "    ")
  (dolist (action (bb-agent-thread--pull-request-actions pull))
    (insert-text-button (format "[%s]" (pcase action
                                         ('open "Open on GitHub") ('copy "Copy link")
                                         ('ready "Mark ready") ('draft "Convert to draft")
                                         ('merge "Merge")))
                        'action (lambda (_) (bb-agent-thread-pull-request action))
                        'follow-link t)
    (insert " "))
  (insert "\n"))

(defun bb-agent-thread--context-snapshot (output)
  "Return the context snapshot in OUTPUT of `bb thread context'.
Without a breakdown, the snapshot holds only the totals."
  (let ((usage (alist-get 'usage output)))
    (or (alist-get 'snapshot usage)
        (when (alist-get 'usedTokens usage)
          `((usedTokens . ,(alist-get 'usedTokens usage))
            (contextWindowTokens . ,(alist-get 'modelContextWindow usage))
            (estimated . ,(alist-get 'estimated usage)))))))

(defun bb-agent-thread--insert-context (snapshot)
  "Insert the context window SNAPSHOT of `bb thread context' as the GUI's details."
  (let ((used (alist-get 'usedTokens snapshot))
        (window (alist-get 'contextWindowTokens snapshot)))
    (insert (propertize (if (and (numberp used) (numberp window) (> window 0))
                            (format "Context window %d%% used" (round (* 100.0 (/ (float used) window))))
                          "Context window")
                        'face 'bold)
            "\n")
    (when (numberp used)
      (insert (format "  %s of %s tokens%s%s\n"
                      (bb-agent-thread--number used) (if (numberp window) (bb-agent-thread--number window) "?")
                      (if (numberp (alist-get 'autoCompactAtTokens snapshot))
                          (format ", autocompact at %s" (bb-agent-thread--number (alist-get 'autoCompactAtTokens snapshot)))
                        "")
                      (if (eq (alist-get 'estimated snapshot) t) " (estimated)" ""))))
    (insert "\n")
    (dolist (category (alist-get 'categories snapshot))
      (insert (format "%-34s %10s%s\n" (alist-get 'label category)
                      (bb-agent-thread--number (alist-get 'tokens category))
                      (if (equal (alist-get 'kind category) "used") ""
                        (format "  (%s)" (alist-get 'kind category)))))
      (dolist (entry (alist-get 'entries category))
        (insert (propertize (format "  %-32s %10s\n" (truncate-string-to-width (or (alist-get 'label entry) "") 32 nil nil "…")
                                    (bb-agent-thread--number (alist-get 'tokens entry)))
                            'face 'shadow))))))

(defun bb-agent-thread--number (number)
  "Return NUMBER with thousands separators, or an empty string."
  (if (numberp number)
      (let ((text (number-to-string number)))
        (while (string-match "\\([0-9]\\)\\([0-9]\\{3\\}\\)\\(,\\|\\'\\)" text)
          (setq text (replace-match "\\1,\\2\\3" t nil text)))
        text)
    ""))

(defun bb-agent-thread-context ()
  "Show what fills the thread's context window, as the GUI's details do."
  (interactive)
  (let ((id (bb-agent-thread--id))
        (title (bb-agent-thread--title)))
    (bb-agent--action
     (bb-agent--run-json "thread" "context" id)
     (lambda (output)
       (let ((buffer (get-buffer-create (format "*bb context: %s*" title))))
         (with-current-buffer buffer
           (let ((inhibit-read-only t))
             (erase-buffer)
             (bb-agent-thread--insert-context (bb-agent-thread--context-snapshot output))
             (goto-char (point-min)))
           (special-mode))
         (pop-to-buffer buffer))))))

(defun bb-agent-thread-pull-request (action)
  "Run ACTION on the pull request of the thread's environment.
ACTION is `open', `copy', `ready', `draft' or `merge', as in the GUI's
pull request menu."
  (interactive
   (let ((pull (or (bb-agent-thread--pull-request) (user-error "This thread has no pull request"))))
     (list (intern (completing-read "Pull request: "
                                    (mapcar #'symbol-name (bb-agent-thread--pull-request-actions pull))
                                    nil t)))))
  (let* ((pull (or (bb-agent-thread--pull-request) (user-error "This thread has no pull request")))
         (buffer (current-buffer))
         (url (alist-get 'url pull))
         (environment (alist-get 'id (bb-agent-thread--environment)))
         (number (alist-get 'number pull)))
    (pcase action
      ('open (browse-url url))
      ('copy (kill-new url) (message "Copied %s" url))
      ((or 'ready 'draft)
       (when (y-or-n-p (format "%s PR #%s? " (if (eq action 'ready) "Mark ready" "Convert to draft") number))
         (bb-agent--action (bb-agent--run "pull-request" (symbol-name action) environment)
                           (lambda (_) (message "bb: PR #%s %s" number
                                                (if (eq action 'ready) "is ready" "is a draft"))
                             (bb-agent--refresh-now buffer)))))
      ('merge
       (let ((method (completing-read (format-prompt "Merge method" "merge") '("merge" "squash" "rebase") nil t nil nil "merge")))
         (when (yes-or-no-p (format "Merge PR #%s with %s? " number method))
           (bb-agent--action (bb-agent--run "pull-request" "merge" environment "--method" method)
                             (lambda (_) (message "bb: PR #%s merged" number)))))))))

(defun bb-agent-thread--insert-queue (queue)
  "Insert the queued messages QUEUE as a card with buttons, as the GUI does."
  (insert "\n" (propertize (format "  Queued (%d)" (length queue)) 'face 'bb-agent-attention) "\n")
  (dolist (entry queue)
    (let ((waiting (bb-agent-timeline--get entry 'waitingOn 'reason)))
      (bb-agent-timeline--insert-body
       (format "%s%s%s" (truncate-string-to-width (bb-agent-thread--queue-text entry) 80 nil nil "…")
               (let ((send-at (alist-get 'sendAt entry)))
                 (if (numberp send-at)
                     (format "  (scheduled for %s)" (format-time-string "%H:%M" (/ send-at 1000.0)))
                   ""))
               (if waiting (format "  — waiting: %s" waiting) ""))
       'default)
      (insert "    ")
      (dolist (button '(("Send now" . send) ("Steer now" . steer) ("Delete" . delete)))
        (insert-text-button (format "[%s]" (car button))
                            'action (let ((id (alist-get 'id entry)) (op (cdr button)))
                                      (lambda (_) (bb-agent-thread--timeline-action 'queue id op)))
                            'follow-link t)
        (insert " "))
      (insert "\n"))))

(defun bb-agent-thread--queue-action (message-id op)
  "Run OP (`send', `steer' or `delete') on the queued MESSAGE-ID."
  (let ((id (bb-agent-thread--id)))
    (bb-agent--action
     (pcase op
       ('send (bb-agent--run "thread" "queue" "send" id message-id))
       ('steer (bb-agent--run "thread" "queue" "send" id message-id "--mode" "steer"))
       (_ (bb-agent--run "thread" "queue" "delete" id message-id)))
     (lambda (_)
       (message "bb: %s" (pcase op ('send "sent") ('steer "steered") (_ "deleted")))
       (bb-agent-thread--refresh-meta)))))

(defun bb-agent-thread--schedule-redraw ()
  "Redraw the current buffer soon, once."
  (unless bb-agent-thread--redraw-timer
    (let ((buffer (current-buffer)))
      (setq bb-agent-thread--redraw-timer
            (run-with-timer bb-agent-thread-redraw-delay nil
                            (lambda ()
                              (when (buffer-live-p buffer)
                                (with-current-buffer buffer
                                  (bb-agent-thread-redraw)))))))))

(defun bb-agent-thread--update-tick ()
  "Redraw every second while a turn runs, for the elapsed times."
  (let ((running (and (eq bb-agent-thread--connection 'live)
                      bb-agent-thread--timeline
                      (bb-agent-timeline-running-p bb-agent-thread--timeline))))
    (cond
     ((and running (not bb-agent-thread--tick-timer))
      (let ((buffer (current-buffer)))
        (setq bb-agent-thread--tick-timer
              (run-with-timer 1 1 (lambda ()
                                    (when (buffer-live-p buffer)
                                      (with-current-buffer buffer
                                        (when (get-buffer-window buffer t)
                                          (bb-agent-thread--schedule-redraw)))))))))
     ((and (not running) bb-agent-thread--tick-timer)
      (cancel-timer bb-agent-thread--tick-timer)
      (setq bb-agent-thread--tick-timer nil)))))

(defun bb-agent-thread--header ()
  "Return the header line of a thread buffer."
  (let* ((thread (alist-get 'thread bb-agent-thread--meta))
         (environment (alist-get 'environment bb-agent-thread--meta))
         (pull (bb-agent-timeline--get environment 'pullRequest 'pullRequest))
         (running (and bb-agent-thread--timeline (bb-agent-timeline-running-p bb-agent-thread--timeline)))
         (pending (and bb-agent-thread--timeline
                       (bb-agent-timeline-pending-interactions bb-agent-thread--timeline))))
    (string-join
     (delq nil
           (list (concat " " (propertize (or (bb-agent-thread--title) "") 'face 'bold))
                 (pcase bb-agent-thread--connection
                   ('live nil)
                   ('connecting "connecting")
                   ('reconnecting (propertize "reconnecting" 'face 'warning))
                   (other (propertize (format "%s" other) 'face 'error)))
                 (cond (pending (propertize "waiting for you (a)" 'face 'bb-agent-attention))
                       (running (propertize "working (s: stop)" 'face 'bb-agent-running))
                       ((or (equal (alist-get 'status thread) "active") (bb-agent-thread--background-tasks))
                        (propertize "background work (s: stop)" 'face 'bb-agent-running))
                       (t (or (alist-get 'status thread) "")))
                 (alist-get 'providerId thread)
                 (when-let* ((branch (alist-get 'branchName environment))) (format "⎇ %s" branch))
                 (when pull (format "PR #%s %s" (alist-get 'number pull) (or (alist-get 'state pull) "")))
                 (when (and bb-agent-thread--context (numberp (car bb-agent-thread--context))
                            (numberp (cdr bb-agent-thread--context)) (> (cdr bb-agent-thread--context) 0))
                   (format "context %d%%" (round (* 100.0 (/ (float (car bb-agent-thread--context))
                                                            (cdr bb-agent-thread--context))))))))
     "  ·  ")))


;;; Following the thread

(defun bb-agent-thread--on-record (buffer record)
  "Handle the bb-events RECORD for the thread BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (pcase (alist-get 'Type record)
        ("event"
         (when-let* ((event (alist-get 'Event record))
                     ((listp event))
                     ((integerp (alist-get 'seq event)))
                     ((stringp (alist-get 'type event))))
           (bb-agent-timeline-apply bb-agent-thread--timeline event)
           (setq bb-agent-thread--loaded t)
           (bb-agent-thread--schedule-redraw)))
        ("connected"
         (setq bb-agent-thread--connection 'live)
         (when (alist-get 'Reconnected record)
           (bb-agent-thread--refresh-meta))
         (bb-agent-thread--schedule-redraw)
         (force-mode-line-update))
        ("disconnected"
         (setq bb-agent-thread--connection 'reconnecting)
         (bb-agent-thread--schedule-redraw)
         (force-mode-line-update))
        ("changed"
         (bb-agent-thread--refresh-meta))
        ("error"
         (setq bb-agent-thread--connection (format "%s" (or (alist-get 'Message record) "error")))
         (bb-agent-thread--schedule-redraw))))))

(defun bb-agent-thread--start (buffer)
  "Start following the thread of BUFFER from its last event."
  (with-current-buffer buffer
    (bb-agent--stop-lines bb-agent-thread--process)
    (let ((process (bb-agent--start-lines
                    (format "bb-events %s" bb-agent-thread-id)
                    (list "threads" "follow-events" "--thread-id" bb-agent-thread-id
                          "--after-seq" (number-to-string
                                         (bb-agent-timeline-last-seq bb-agent-thread--timeline)))
                    (lambda (record) (bb-agent-thread--on-record buffer record))
                    (lambda (status)
                      (when (buffer-live-p buffer)
                        (with-current-buffer buffer
                          (setq bb-agent-thread--process nil)
                          (unless (stringp bb-agent-thread--connection)
                            (setq bb-agent-thread--connection (format "bb-events stopped (%s)" status)))
                          (bb-agent-thread--schedule-redraw)))))))
      (if (stringp process)
          (setq bb-agent-thread--process nil
                bb-agent-thread--connection process)
        (setq bb-agent-thread--process process
              bb-agent-thread--connection 'connecting)))))

(defun bb-agent-thread--refresh-meta ()
  "Fetch the thread's details for the header line, once at a time."
  (bb-agent--schedule-refresh (current-buffer)))

(vow-defun bb-agent-thread--fetch-meta ()
  "Fetch `bb thread show', the queue and the context usage of the current thread.
The queue and the context usage keep their last value when reading them fails."
  (let* ((id bb-agent-thread-id)
         (meta (vow-await (bb-agent--run-json "thread" "show" id))))
    (setq bb-agent-thread--meta meta)
    (bb-agent-thread--note-attention (alist-get 'thread meta))
    (let* ((key '("settings" "completed-turns"))
           (settings (or (gethash key bb-agent--cache)
                         (puthash key (condition-case nil
                                          (vow-await (bb-agent--run-json "settings" "completed-turns"))
                                        (error nil))
                                  bb-agent--cache)))
           (provider (bb-agent-timeline--get meta 'thread 'providerId))
           (entry (seq-find (lambda (entry) (equal (alist-get 'providerId entry) provider)) settings)))
      (setq bb-agent-timeline-completed-turns
            (if (equal (alist-get 'completedTurnDisplay entry) "collapse") 'collapse 'flat)))
    (rename-buffer (bb-agent-thread--buffer-name (bb-agent-thread--title) id) t)
    (when-let* ((compose (bb-agent-compose--find id)))
      (with-current-buffer compose
        (rename-buffer (format "*bb compose: %s*" (truncate-string-to-width (or (bb-agent-thread--title-of meta) id) 50 nil nil "…")) t)))
    (setq bb-agent-thread--queue
          (condition-case nil
              (vow-await (bb-agent--run-json "thread" "queue" "list" id))
            (error bb-agent-thread--queue)))
    (force-mode-line-update)
    (setq bb-agent-thread--context
          (condition-case nil
              (let ((snapshot (bb-agent-thread--context-snapshot
                               (vow-await (bb-agent--run-json "thread" "context" id)))))
                (cons (alist-get 'usedTokens snapshot) (alist-get 'contextWindowTokens snapshot)))
            (error bb-agent-thread--context)))
    (force-mode-line-update)
    (bb-agent-thread--schedule-redraw)))

(defvar-local bb-agent-thread--attention nil
  "The thread's latest attention time when the NEW line was last placed.")

(defun bb-agent-thread--note-attention (thread)
  "Place the NEW line again when THREAD has news since it was last placed.
As in the GUI, news while the thread is shown is marked read."
  (let ((read (alist-get 'lastReadAt thread))
        (attention (alist-get 'latestAttentionAt thread)))
    (when (and (numberp attention) bb-agent-thread--attention
               (not (equal attention bb-agent-thread--attention)))
      (setq bb-agent-timeline-unread-cutoff (and (numberp read) (< read attention) read))
      (when (and bb-agent-thread-mark-read (get-buffer-window (current-buffer) t)
                 (numberp read) (< read attention))
        (vow-catch (bb-agent--run "thread" "read" bb-agent-thread-id) #'ignore)))
    (when (numberp attention)
      (setq bb-agent-thread--attention attention))))

(defun bb-agent-thread--buffer-name (title id)
  "Return the name of the buffer of the thread ID titled TITLE."
  (format "*bb: %s*" (truncate-string-to-width (or title id) 60 nil nil "…")))

(defun bb-agent-thread--kill ()
  "Stop following the thread when its buffer closes or changes mode."
  (bb-agent--stop-lines bb-agent-thread--process)
  (setq bb-agent-thread--process nil)
  (bb-agent--cancel-refresh)
  (dolist (timer (list bb-agent-thread--redraw-timer bb-agent-thread--tick-timer))
    (when timer (cancel-timer timer)))
  (when-let* ((id bb-agent-thread-id)
              (composer (bb-agent-compose--find id)))
    (dolist (window (get-buffer-window-list composer nil t))
      (when (and (equal (window-parameter window 'bb-agent-composer) id)
                 (eq (window-deletable-p window) t))
        (delete-window window)))
    (with-current-buffer composer
      (when (and (zerop (buffer-size))
                 (not bb-agent-compose--sending)
                 (not (cl-loop for (_ value) on bb-agent-compose--settings by #'cddr
                               thereis value)))
        (kill-buffer composer)))))


;;; Folding and moving

(defun bb-agent-thread-toggle-fold ()
  "Open or close the item at point."
  (interactive)
  (let ((key (get-text-property (line-beginning-position) 'bb-agent-fold)))
    (if (not key)
        (message "Nothing to fold here")
      (bb-agent-timeline-toggle key (get-text-property (line-beginning-position) 'bb-agent-fold-default))
      (bb-agent-thread-redraw))))

(defun bb-agent-thread-toggle-all ()
  "Open every item, or close them all when one is open."
  (interactive)
  (let ((keys nil) (any-open nil) (position (point-min)))
    (while (and position (< position (point-max)))
      (when-let* ((key (get-text-property position 'bb-agent-fold)))
        (unless (member key keys)
          (push key keys)
          (when (bb-agent-timeline-open-p key (get-text-property position 'bb-agent-fold-default))
            (setq any-open t))))
      (setq position (next-single-property-change position 'bb-agent-fold)))
    (dolist (key keys)
      (puthash key (if any-open 'closed 'open) (bb-agent-timeline--folds)))
    (bb-agent-thread-redraw)))

(defun bb-agent-thread--move (property direction)
  "Move to the next line with PROPERTY in DIRECTION, 1 or -1."
  (let ((start (if (> direction 0) (line-end-position) (line-beginning-position)))
        found)
    (save-excursion
      (goto-char start)
      (while (and (not found)
                  (if (> direction 0) (not (eobp)) (not (bobp))))
        (forward-line direction)
        (when (and (get-text-property (line-beginning-position) property)
                   (or (not (eq property 'bb-agent-user-message))
                       (get-text-property (line-beginning-position) 'bb-agent-fold)))
          (setq found (line-beginning-position)))))
    (if found (goto-char found) (message "No more items"))))

(defun bb-agent-thread-next-item ()
  "Move to the next foldable item."
  (interactive)
  (bb-agent-thread--move 'bb-agent-fold 1))

(defun bb-agent-thread-previous-item ()
  "Move to the previous foldable item."
  (interactive)
  (bb-agent-thread--move 'bb-agent-fold -1))

(defun bb-agent-thread-next-message ()
  "Move to the next user message."
  (interactive)
  (bb-agent-thread--move 'bb-agent-user-message 1))

(defun bb-agent-thread-previous-message ()
  "Move to the previous user message."
  (interactive)
  (bb-agent-thread--move 'bb-agent-user-message -1))


;;; Approvals and questions

(defun bb-agent-thread--pending-interaction (id action &rest args)
  "Return pending interaction ID if its ACTION with ARGS is still available.
Signal a user error instead of acting on a stale card or minibuffer choice."
  (unless (eq bb-agent-thread--connection 'live)
    (user-error "The thread is not live; reconnect before answering"))
  (when (member id bb-agent-thread--responding)
    (user-error "A response to this request is already being sent"))
  (let* ((item (gethash id (bb-agent-timeline-index bb-agent-thread--timeline)))
         (interaction (and item
                           (eq (bb-agent-item-kind item) 'interaction)
                           (equal (bb-agent-item-status item) "pending")
                           (bb-agent-item-data item))))
    (unless (and interaction
                 (seq-some (lambda (choice) (equal (cdr choice) (cons action (cons id args))))
                           (bb-agent-timeline--interaction-actions interaction)))
      (user-error "This request or action is no longer available"))
    interaction))

(defun bb-agent-thread--respond-with (id promise done)
  "Track the response PROMISE for interaction ID and call DONE on success."
  (let ((buffer (current-buffer)))
    (push id bb-agent-thread--responding)
    (bb-agent--action
     (vow-finally promise
                  (lambda ()
                    (when (buffer-live-p buffer)
                      (with-current-buffer buffer
                        (setq bb-agent-thread--responding
                              (delete id bb-agent-thread--responding))))))
     done)))

(defun bb-agent-thread--resolve (interaction-id decision)
  "Answer the approval INTERACTION-ID of the current thread with DECISION."
  (let* ((id bb-agent-thread-id)
         (interaction (bb-agent-thread--pending-interaction interaction-id 'resolve decision))
         (subject-kind (bb-agent-timeline--get interaction 'payload 'subject 'kind))
         (label (bb-agent-timeline--interaction-title interaction)))
    (bb-agent-thread--respond-with
     interaction-id
     (cond
      ((equal subject-kind "permission_grant")
       (if (equal decision "deny")
           (bb-agent--run "thread" "interactions" "deny" interaction-id id)
         (bb-agent--run "thread" "interactions" "grant" interaction-id id
                        "--scope" (if (equal decision "allow_for_session") "session" "turn"))))
      ((equal decision "allow_once") (bb-agent--run "thread" "interactions" "approve" interaction-id id))
      ((equal decision "deny") (bb-agent--run "thread" "interactions" "deny" interaction-id id))
      (t (bb-agent--run-events "interactions" "resolve-interaction" "--thread-id" id
                               "--interaction-id" interaction-id "--decision" decision)))
     (lambda (_)
       (if (equal subject-kind "plan")
           (message "bb: %s" (if (equal decision "deny") "kept planning" "approved the plan"))
         (message "bb: %s: %s" (pcase decision
                                 ("allow_once" "allowed once")
                                 ("allow_for_session" "allowed for this session")
                                 (_ "denied"))
                  (car (split-string label "\n"))))))))

(defun bb-agent-thread--read-answer-text (prompt)
  "Read an answer with PROMPT and signal an error when it is blank."
  (let ((text (read-string prompt)))
    (when (string-blank-p text)
      (user-error "Write an answer"))
    text))

(defun bb-agent-thread--choice-separator (labels)
  "Return a `crm-separator' that matches none of LABELS, if there is one."
  (or (seq-find (lambda (separator)
                  (not (seq-some (lambda (label) (string-match-p separator label)) labels)))
                (list crm-separator
                      (propertize "[ \t]*;[ \t]*" 'separator ";" 'description "semicolon-separated list")
                      (propertize "[ \t]*|[ \t]*" 'separator "|" 'description "bar-separated list")))
      crm-separator))

(defun bb-agent-thread--read-answer (question)
  "Read the answer to QUESTION and return its arguments for `bb ... answer'."
  (let* ((id (alist-get 'id question))
         (prompt (format "%s: " (or (alist-get 'shortLabel question)
                                  (truncate-string-to-width (alist-get 'prompt question) 60 nil nil "…"))))
         (options (mapcar (lambda (option) (cons (alist-get 'label option) (alist-get 'value option)))
                          (alist-get 'options question)))
         (other "Other…"))
    (cond
     ((null options)
      (list "--text" (format "%s=%s" id (bb-agent-thread--read-answer-text prompt))))
     ((eq (alist-get 'multiSelect question) t)
      (let* ((labels (mapcar #'car options))
             (choices (let ((crm-separator (bb-agent-thread--choice-separator labels)))
                        (or (delete "" (completing-read-multiple prompt labels nil t))
                            (user-error "Choose at least one option")))))
        (mapcan (lambda (label) (list "--choice" (format "%s=%s" id (cdr (assoc label options)))))
                choices)))
     (t
      (let ((choice (completing-read prompt (append (mapcar #'car options)
                                                    (when (alist-get 'allowFreeText question) (list other)))
                                     nil t)))
        (cond
         ((string-empty-p choice) (user-error "Choose an option"))
         ((equal choice other)
          (list "--text" (format "%s=%s" id (bb-agent-thread--read-answer-text "Answer: "))))
         (t (list "--choice" (format "%s=%s" id (cdr (assoc choice options)))))))))))

(defun bb-agent-thread--answer (interaction-id)
  "Answer the questions of INTERACTION-ID in the current thread."
  (let* ((id bb-agent-thread-id)
         (interaction (bb-agent-thread--pending-interaction interaction-id 'answer))
         (args (mapcan #'bb-agent-thread--read-answer
                       (bb-agent-timeline--get interaction 'payload 'questions))))
    (unless (equal interaction (bb-agent-thread--pending-interaction interaction-id 'answer))
      (user-error "This question changed while you were answering it"))
    (bb-agent-thread--respond-with
     interaction-id
     (apply #'bb-agent--run "thread" "interactions" "answer" interaction-id id args)
     (lambda (_) (message "bb: answered")))))

(defun bb-agent-thread--timeline-action (action interaction-id &rest args)
  "Run the timeline button ACTION for INTERACTION-ID with ARGS."
  (pcase action
    ('queue (bb-agent-thread--queue-action interaction-id (car args)))
    ('resolve (bb-agent-thread--resolve interaction-id (car args)))
    ('answer (bb-agent-thread--answer interaction-id))))

(defun bb-agent-thread-respond ()
  "Answer the pending approval or question of the current thread."
  (interactive)
  (unless (eq bb-agent-thread--connection 'live)
    (user-error "The thread is not live; reconnect before answering"))
  (let* ((pending (or (bb-agent-timeline-pending-interactions bb-agent-thread--timeline)
                      (user-error "Nothing is waiting for an answer")))
         (item (or (seq-find (lambda (entry)
                               (bb-agent-timeline--interaction-actions (bb-agent-item-data entry)))
                             pending)
                   (user-error "This request can only be answered in the bb GUI")))
         (interaction (bb-agent-item-data item))
         (actions (bb-agent-timeline--interaction-actions interaction)))
    (if (equal (bb-agent-timeline--get interaction 'payload 'kind) "user_question")
        (bb-agent-thread--answer (alist-get 'id interaction))
      (let* ((label (bb-agent-timeline--interaction-title interaction))
             (choice (completing-read (format "%s: " (car (split-string label "\n")))
                                      (mapcar #'car actions) nil t))
             (action (cdr (assoc choice actions))))
        (unless action
          (user-error "No action chosen"))
        (unless (equal interaction (apply #'bb-agent-thread--pending-interaction
                                          (cadr action) (car action) (cddr action)))
          (user-error "This request changed while you were answering it"))
        (apply #'bb-agent-thread--timeline-action action)))))


;;; Thread actions

(defun bb-agent-thread--id ()
  "Return the id of the current thread."
  (or bb-agent-thread-id (user-error "Not in a bb thread buffer")))

(defun bb-agent-thread-stop ()
  "Stop the thread's turn and its background tasks."
  (interactive)
  (let ((id (bb-agent-thread--id)))
    (bb-agent--action (bb-agent--run "thread" "stop" id) (lambda (_) (message "bb: stopped")))))

(defun bb-agent-thread-retry ()
  "Retry the failed turn of the thread."
  (interactive)
  (bb-agent--action (bb-agent--run "thread" "retry" (bb-agent-thread--id))
                    (lambda (_) (message "bb: retrying"))))

(defun bb-agent-thread-compact ()
  "Ask the agent to compact the thread's context."
  (interactive)
  (bb-agent--action (bb-agent--run "thread" "compact" (bb-agent-thread--id))
                    (lambda (_) (message "bb: compacting the context"))))

(defun bb-agent-thread-clear ()
  "Clear the model context of the thread."
  (interactive)
  (when (yes-or-no-p "Clear the context of this thread? ")
    (bb-agent--action (bb-agent--run "thread" "clear" (bb-agent-thread--id))
                      (lambda (_) (message "bb: context cleared")))))

(defun bb-agent-thread--item-seq-at-point ()
  "Return the last event sequence number up to the item at point."
  (let ((id (get-text-property (point) 'bb-agent-item)))
    (or (and id (when-let* ((item (gethash id (bb-agent-timeline-index bb-agent-thread--timeline))))
                  (bb-agent-item-seq item)))
        (bb-agent-timeline-last-seq bb-agent-thread--timeline))))

(defun bb-agent-thread-fork ()
  "Fork the thread into a new one, up to the item at point."
  (interactive)
  (let ((id (bb-agent-thread--id))
        (seq (bb-agent-thread--item-seq-at-point)))
    (bb-agent--action
     (bb-agent--run-json "thread" "fork" id "--source-seq-end" (number-to-string seq))
     (lambda (output) (bb-agent-thread-open (or (alist-get 'id output)
                                                (bb-agent-timeline--get output 'thread 'id)))))))

(defun bb-agent-thread-edit-last-message ()
  "Edit the last message that the user wrote in the composer.
Sending it replaces the message and runs the thread again from there."
  (interactive)
  (let ((id (bb-agent-thread--id))
        (last (seq-find (lambda (item)
                          (and (eq (bb-agent-item-kind item) 'user)
                               (member (alist-get 'initiator (bb-agent-item-data item)) '("user" nil))))
                        (bb-agent-timeline-items bb-agent-thread--timeline))))
    (unless last
      (user-error "This thread has no message to edit"))
    (bb-agent-thread-compose)
    (with-current-buffer (bb-agent-compose--find id)
      ;; The timeline's text also names attachments, which are not message text.
      (bb-agent-compose-edit
       (bb-agent-timeline--input-text
        (seq-filter (lambda (part) (equal (alist-get 'type part) "text"))
                    (alist-get 'input (bb-agent-item-data last))))))))

(defun bb-agent-thread-copy-link ()
  "Copy the GUI's link to the thread."
  (interactive)
  (bb-agent-thread--id)
  (bb-agent--copy-thread-url (alist-get 'thread bb-agent-thread--meta)))

(defun bb-agent-thread-rename (title)
  "Rename the thread to TITLE."
  (interactive (list (read-string "Title: " (bb-agent-thread--title))))
  (bb-agent--action (bb-agent--run "thread" "update" (bb-agent-thread--id) "--title" title)
                    (lambda (_) (message "bb: renamed"))))

(defun bb-agent-thread-archive ()
  "Archive the thread."
  (interactive)
  (when (y-or-n-p (format "Archive %s? " (bb-agent-thread--title)))
    (bb-agent--action (bb-agent--run "thread" "archive" (bb-agent-thread--id))
                      (lambda (_) (message "bb: archived")))))

(defun bb-agent-thread-unarchive ()
  "Unarchive the thread."
  (interactive)
  (bb-agent--action (bb-agent--run "thread" "unarchive" (bb-agent-thread--id))
                    (lambda (_) (message "bb: unarchived"))))

(defun bb-agent-thread-reconnect ()
  "Restart the stream after the last event and refresh the current thread."
  (interactive)
  (bb-agent-thread--id)
  (bb-agent-thread--start (current-buffer))
  (bb-agent-thread--refresh-meta)
  (bb-agent-thread-redraw))

(defun bb-agent-thread-reload ()
  "Read the whole thread again."
  (interactive)
  (setq bb-agent-thread--timeline (bb-agent-timeline-create)
        bb-agent-thread--loaded nil)
  (bb-agent-thread-reconnect))


;;; Info and diff

(defun bb-agent-thread--environment ()
  "Return the environment alist of the current thread."
  (or (alist-get 'environment bb-agent-thread--meta)
      (user-error "This thread has no environment yet")))

(defun bb-agent-thread-info ()
  "Show the thread's project, environment, branch and pull request."
  (interactive)
  (let* ((meta bb-agent-thread--meta)
         (thread (alist-get 'thread meta))
         (environment (alist-get 'environment meta))
         (pull (bb-agent-timeline--get environment 'pullRequest 'pullRequest))
         (title (bb-agent-thread--title))
         (buffer (get-buffer-create (format "*bb info: %s*" title))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (special-mode)
        (insert (propertize title 'face 'bold) "\n\n")
        (dolist (row `(("Thread" . ,(alist-get 'id thread))
                       ("Status" . ,(alist-get 'status thread))
                       ("Provider" . ,(alist-get 'providerId thread))
                       ("Project" . ,(bb-agent--name-of (alist-get 'projectId thread) (bb-agent--projects)))
                       ("Machine" . ,(bb-agent--name-of (alist-get 'hostId environment) (bb-agent--machines)))
                       ("Environment" . ,(if (eq (alist-get 'isWorktree environment) t) "Worktree" "Project checkout"))
                       ("Directory" . ,(alist-get 'path environment))
                       ("Branch" . ,(alist-get 'branchName environment))
                       ("Merge base" . ,(alist-get 'mergeBaseBranch environment))
                       ("Parent" . ,(alist-get 'parentThreadId thread))
                       ("Pull request" . ,(and pull (format "#%s %s %s" (alist-get 'number pull)
                                                            (or (alist-get 'state pull) "")
                                                            (or (alist-get 'url pull) ""))))
                       ("Link" . ,(bb-agent--thread-url thread))))
          (when (cdr row)
            (insert (format "%-13s %s\n" (car row) (cdr row)))))
        (goto-char (point-min))))
    (pop-to-buffer buffer)))

(defun bb-agent-thread-diff (target)
  "Show the thread environment's changes for TARGET.
TARGET is `all' (the branch and uncommitted changes), `uncommitted'
or `branch_committed', as in the GUI's Diff tab."
  (interactive (list (intern (completing-read (format-prompt "Changes" "all")
                                              '("all" "uncommitted" "branch_committed")
                                              nil t nil nil "all"))))
  (let* ((environment (bb-agent-thread--environment))
         (title (bb-agent-thread--title))
         (args (append (list "git" "diff" (alist-get 'id environment) "--target" (symbol-name target))
                       (unless (eq target 'uncommitted)
                         (list "--merge-base-branch" (or (alist-get 'mergeBaseBranch environment)
                                                         (concat "origin/" (or (alist-get 'defaultBranch environment)
                                                                               "master"))))))))
    (bb-agent--action
     (apply #'bb-agent--run-json args)
     (lambda (output)
       (let ((buffer (get-buffer-create (format "*bb diff: %s*" title)))
             (diff (bb-agent-timeline--get output 'diff 'diff)))
         (with-current-buffer buffer
           (let ((inhibit-read-only t))
             (erase-buffer)
             (insert (if (string-empty-p (or diff "")) "No changes.\n" diff))
             (setq buffer-read-only t)
             (diff-mode)
             (goto-char (point-min))))
         (pop-to-buffer buffer))))))

(defun bb-agent-thread-terminal ()
  "Open a terminal of the thread's environment in `term-mode'.
Killing the buffer closes the terminal on the server."
  (interactive)
  (require 'term)
  (let ((id (bb-agent-thread--id)))
    (bb-agent--action
     (bb-agent--run-json "terminal" "create" "--thread" id)
     (lambda (output)
       (let* ((terminal (or (alist-get 'id output) (bb-agent-timeline--get output 'terminal 'id)))
              (buffer (apply #'make-term (format "bb terminal %s" terminal) (car bb-agent-cli-command) nil
                             (append (cdr bb-agent-cli-command) (list "terminal" "attach" terminal)))))
         (with-current-buffer buffer
           (term-char-mode)
           (add-hook 'kill-buffer-hook
                     (lambda () (bb-agent--action (bb-agent--run "terminal" "close" terminal) #'ignore))
                     nil t))
         (pop-to-buffer buffer))))))


;;; Mode and entry

(defvar-keymap bb-agent-thread-mode-map
  :doc "Keymap of `bb-agent-thread-mode'."
  :parent special-mode-map
  "TAB" #'bb-agent-thread-toggle-fold
  "<backtab>" #'bb-agent-thread-toggle-all
  "n" #'bb-agent-thread-next-item
  "p" #'bb-agent-thread-previous-item
  "M-n" #'bb-agent-thread-next-message
  "M-p" #'bb-agent-thread-previous-message
  "c" #'bb-agent-thread-compose
  "a" #'bb-agent-thread-respond
  "s" #'bb-agent-thread-stop
  "r" #'bb-agent-thread-retry
  "e" #'bb-agent-thread-edit-last-message
  "f" #'bb-agent-thread-fork
  "i" #'bb-agent-thread-info
  "d" #'bb-agent-thread-diff
  "T" #'bb-agent-thread-terminal
  "w" #'bb-agent-thread-copy-link
  "R" #'bb-agent-thread-rename
  "D" #'bb-agent-thread-archive
  "U" #'bb-agent-thread-unarchive
  "C" #'bb-agent-thread-compact
  "K" #'bb-agent-thread-clear
  "g" #'bb-agent-thread-reconnect
  "G" #'bb-agent-thread-reload
  "M" #'bb-agent-thread-pull-request
  "x" #'bb-agent-thread-context)

(define-derived-mode bb-agent-thread-mode special-mode "bb thread"
  "Major mode that shows a bb thread and follows it live.
\\{bb-agent-thread-mode-map}"
  (setq-local bb-agent-thread--timeline (bb-agent-timeline-create))
  (setq-local bb-agent-timeline-action-function #'bb-agent-thread--timeline-action)
  (setq-local bb-agent--refresh-function #'bb-agent-thread--fetch-meta)
  (setq-local revert-buffer-function (lambda (&rest _) (bb-agent-thread-reload)))
  (setq-local header-line-format '(:eval (string-replace "%" "%%" (bb-agent-thread--header))))
  (setq-local truncate-lines nil)
  (visual-line-mode 1)
  (visual-wrap-prefix-mode 1)
  (add-hook 'kill-buffer-hook #'bb-agent-thread--kill nil t)
  (add-hook 'change-major-mode-hook #'bb-agent-thread--kill nil t))

(defun bb-agent-thread-compose ()
  "Go to the composer of the current thread."
  (interactive)
  (bb-agent-compose-show (bb-agent-thread--id) (current-buffer)))

(defun bb-agent-thread-open (thread-id &optional other-window)
  "Open the thread THREAD-ID with its composer below it.
With OTHER-WINDOW, show it in another window, as the GUI's split."
  (interactive (list (read-string "bb thread id: ") current-prefix-arg))
  (bb-agent-check-events-version)
  (let* ((existing (bb-agent-thread-buffer thread-id))
         (buffer (or existing
                    (let ((buffer (generate-new-buffer (bb-agent-thread--buffer-name nil thread-id))))
                      (with-current-buffer buffer
                        (bb-agent-thread-mode)
                        (setq bb-agent-thread-id thread-id)
                        (bb-agent-thread--start buffer)
                        (bb-agent--refresh-now buffer)
                        (bb-agent-thread-redraw))
                      buffer))))
    (with-current-buffer buffer
      (setq bb-agent-thread--show-unread nil)
      (when (and existing (not (process-live-p bb-agent-thread--process)))
        (bb-agent-thread-reconnect)))
    (vow-catch
     (vow-then (bb-agent--run-json "thread" "show" thread-id)
               (lambda (meta)
                 (let* ((thread (alist-get 'thread meta))
                        (read (alist-get 'lastReadAt thread))
                        (attention (alist-get 'latestAttentionAt thread)))
                   (when (and (buffer-live-p buffer)
                              (equal (buffer-local-value 'bb-agent-thread-id buffer) thread-id))
                     (with-current-buffer buffer
                       (setq bb-agent-timeline-unread-cutoff
                             (and (numberp read) (numberp attention) (< read attention) read)
                             bb-agent-thread--show-unread (if (eq bb-agent-thread--show-unread 'suppressed)
                                                              'suppressed
                                                            (and bb-agent-timeline-unread-cutoff t))
                             bb-agent-thread--attention attention)
                       (bb-agent-thread--schedule-redraw)
                       (when bb-agent-thread-mark-read
                         (bb-agent--run "thread" "read" thread-id)))))))
     #'ignore)
    (if other-window
        (pop-to-buffer buffer)
      (pop-to-buffer-same-window buffer))
    (bb-agent-compose-show thread-id buffer t)
    buffer))

(provide 'bb-agent-thread)

;;; bb-agent-thread.el ends here
