;;; bb-agent-list.el --- The bb thread list  -*- lexical-binding: t; -*-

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

;; The list of bb threads, as the GUI's sidebar shows it: a status mark
;; for each thread, pinned threads first, grouped by project or machine,
;; and kept up to date by bb-events.

;;; Code:

(require 'bb-agent-core)
(require 'bb-agent-thread)
(require 'bb-agent-compose)
(require 'text-property-search)

(defcustom bb-agent-list-group-by 'none
  "How the thread list groups threads: `none', `project', `machine' or `section'.
`section' groups by the sections you name, as the GUI's Custom organizing."
  :type '(choice (const none) (const project) (const machine) (const section))
  :group 'bb-agent)

(defcustom bb-agent-list-sort 'updated
  "How the thread list sorts threads: `updated', `created' or `title'."
  :type '(choice (const updated) (const created) (const title))
  :group 'bb-agent)

(defface bb-agent-list-unread
  '((t :inherit bold))
  "Face of the title of an unread thread."
  :group 'bb-agent)

(defface bb-agent-list-group
  '((t :inherit font-lock-type-face :weight bold :extend t))
  "Face of a group heading in the thread list."
  :group 'bb-agent)

(defconst bb-agent-list-buffer-name "*bb threads*"
  "Name of the thread list buffer.")

(defvar-local bb-agent-list--threads nil
  "Threads that the list shows, as parsed from the bb CLI.")

(defvar-local bb-agent-list--filter nil
  "Literal title or ID substring restricting the displayed rows, or nil.")

(defvar-local bb-agent-list--archived nil
  "Non-nil when the list shows archived threads.")

(defvar-local bb-agent-list--requested-archived nil
  "Whether the next refresh should fetch archived threads.")

(defvar-local bb-agent-list--descending t
  "Non-nil when the list sorts newest first.")

(defvar-local bb-agent-list--collapsed nil
  "Group headings that are folded.")

(defvar-local bb-agent-list--marked nil
  "Ids of the marked threads, which the list's actions apply to.")

(defvar bb-agent-list--events-process nil
  "The bb-events process that follows the thread list.")

(defvar bb-agent-list--events-state 'stopped
  "State of the list's bb-events connection.")


;;; Status

(defun bb-agent-list--unread-p (thread)
  "Return non-nil when THREAD has news the user has not opened."
  (let ((read (alist-get 'lastReadAt thread))
        (attention (alist-get 'latestAttentionAt thread)))
    (and (numberp attention) (or (not (numberp read)) (< read attention)))))

(defun bb-agent-list--status (thread)
  "Return the GUI's status of THREAD, by its priority order."
  (let ((runtime (alist-get 'displayStatus (alist-get 'runtime thread)))
        (activity (alist-get 'activity thread))
        (unread (bb-agent-list--unread-p thread)))
    (cond
     ((and unread (member (alist-get 'status thread) '("error" "failed"))) 'unread-error)
     ((eq (alist-get 'hasPendingInteraction thread) t) 'waiting)
     ((> (or (alist-get 'activePlanModeCount activity) 0) 0) 'plan)
     ((member runtime '("active" "starting" "running")) 'working)
     ((> (or (alist-get 'activeWorkflowCount activity) 0) 0) 'working)
     ((member (alist-get 'queuedWork thread) '("failed")) 'queued-failed)
     (unread 'unread)
     ((or (> (or (alist-get 'activeBackgroundAgentCount activity) 0) 0)
          (> (or (alist-get 'activeBackgroundCommandCount activity) 0) 0))
      'background)
     ((member (alist-get 'queuedWork thread) '("waiting" "queued")) 'queued)
     (t 'idle))))

(defun bb-agent-list--mark (status)
  "Return the mark of STATUS for the thread list."
  (pcase status
    ('unread-error (propertize "!" 'face 'error))
    ('waiting (propertize "?" 'face 'warning))
    ('plan (propertize "P" 'face 'warning))
    ('working (propertize "●" 'face 'success))
    ('queued-failed (propertize "!" 'face 'error))
    ('unread (propertize "•" 'face 'link))
    ('background (propertize "◌" 'face 'shadow))
    ('queued (propertize "…" 'face 'shadow))
    (_ " ")))

(defun bb-agent-list--age (milliseconds)
  "Return how long ago MILLISECONDS was, briefly."
  (if (not (numberp milliseconds))
      ""
    (let ((seconds (- (float-time) (/ milliseconds 1000.0))))
      (cond ((< seconds 60) "now")
            ((< seconds 3600) (format "%dm" (floor seconds 60)))
            ((< seconds 86400) (format "%dh" (floor seconds 3600)))
            (t (format "%dd" (floor seconds 86400)))))))


;;; Drawing

(defun bb-agent-list--title (thread)
  "Return the title of THREAD."
  (or (alist-get 'title thread) (alist-get 'titleFallback thread) (alist-get 'id thread)))

(defun bb-agent-list--matches-filter-p (thread)
  "Return non-nil if THREAD matches the local list filter."
  (or (null bb-agent-list--filter)
      (let ((case-fold-search t)
            (pattern (regexp-quote bb-agent-list--filter)))
        (or (string-match-p pattern (bb-agent-list--title thread))
            (string-match-p pattern (alist-get 'id thread))))))

(defun bb-agent-list--sorted (threads)
  "Return THREADS in the list's order."
  (let ((key (pcase bb-agent-list-sort
               ('created (lambda (thread) (or (alist-get 'createdAt thread) 0)))
               ('title (lambda (thread) (downcase (bb-agent-list--title thread))))
               (_ (lambda (thread) (or (alist-get 'updatedAt thread) 0))))))
    (sort (copy-sequence threads)
          :key key
          :lessp (if (eq bb-agent-list-sort 'title) #'string< #'<)
          :reverse (if (eq bb-agent-list-sort 'title) (not bb-agent-list--descending) bb-agent-list--descending))))

(defun bb-agent-list--group-of (thread projects machines)
  "Return the group heading of THREAD, naming from PROJECTS and MACHINES."
  (pcase bb-agent-list-group-by
    ('project (if (alist-get 'projectId thread)
                  (bb-agent--name-of (alist-get 'projectId thread) projects)
                "No project"))
    ('machine (or (bb-agent--name-of (alist-get 'environmentHostId thread) machines) "No machine"))
    ('section (if (alist-get 'sectionId thread)
                  (bb-agent--name-of (alist-get 'sectionId thread) (bb-agent-list--sections))
                "Threads"))
    (_ nil)))

(defun bb-agent-list--sections ()
  "Return the thread sections."
  (ignore-errors (bb-agent--cached-json "thread" "section" "list")))

(defun bb-agent-list--forget-sections ()
  "Read the thread sections again the next time they are needed."
  (remhash '("thread" "section" "list") bb-agent--cache))

(defun bb-agent-list--nest (threads)
  "Return THREADS with each child after its parent, as (THREAD . DEPTH).
A thread whose parent is not among THREADS stays at the top level."
  (let* ((ids (mapcar (lambda (thread) (alist-get 'id thread)) threads))
         (children (make-hash-table :test #'equal))
         (result nil))
    (dolist (thread threads)
      (let ((parent (alist-get 'parentThreadId thread)))
        (when (and parent (member parent ids))
          (push thread (gethash parent children)))))
    (cl-labels ((walk (thread depth)
                  (push (cons thread depth) result)
                  (dolist (child (reverse (gethash (alist-get 'id thread) children)))
                    (walk child (1+ depth)))))
      (dolist (thread threads)
        (let ((parent (alist-get 'parentThreadId thread)))
          (unless (and parent (member parent ids))
            (walk thread 0)))))
    (nreverse result)))

(defvar-local bb-agent-list--layout '(70 project machine provider)
  "The title's columns and the other columns of the rows drawn last.")

(defun bb-agent-list--insert-threads (threads projects machines)
  "Insert the rows of THREADS with children under their parents.
PROJECTS and MACHINES name the columns."
  (dolist (entry (bb-agent-list--nest threads))
    (bb-agent-list--insert-thread (car entry) projects machines (cdr entry))))

(defun bb-agent-list--insert-thread (thread projects machines &optional depth)
  "Insert the row of THREAD, naming from PROJECTS and MACHINES.
DEPTH is how deep THREAD is under its parent threads."
  (let* ((status (bb-agent-list--status thread))
         (start (point))
         (title (concat (if (and depth (> depth 0))
                            (concat (make-string (* 2 (1- depth)) ?\s) "↳ ")
                          "")
                        (bb-agent-list--title thread)))
         (project (if (alist-get 'projectId thread)
                      (bb-agent--name-of (alist-get 'projectId thread) projects) ""))
         (machine (bb-agent--short-machine (bb-agent--name-of (alist-get 'environmentHostId thread) machines)
                                           (mapcar (lambda (machine) (alist-get 'name machine)) machines))))
    (insert (if (member (alist-get 'id thread) bb-agent-list--marked) (propertize "*" 'face 'warning) " ")
            (bb-agent-list--mark status) " "
            (propertize (truncate-string-to-width title (car bb-agent-list--layout) nil ?\s "…")
                        'face (if (memq status '(unread unread-error waiting)) 'bb-agent-list-unread 'default))
            (if (memq 'project bb-agent-list--layout)
                (concat "  " (propertize (truncate-string-to-width (if (eq bb-agent-list-group-by 'project) "" project)
                                                                   16 nil ?\s "…")
                                         'face 'shadow))
              "")
            (if (memq 'machine bb-agent-list--layout)
                (concat " " (propertize (truncate-string-to-width machine 8 nil ?\s) 'face 'font-lock-constant-face))
              "")
            (if (memq 'provider bb-agent-list--layout)
                (concat " " (propertize (truncate-string-to-width (or (alist-get 'providerId thread) "") 12 nil ?\s)
                                        'face 'shadow))
              "")
            " "
            (propertize (bb-agent-list--age (alist-get 'updatedAt thread)) 'face 'shadow)
            "\n")
    (put-text-property start (point) 'bb-agent-thread (alist-get 'id thread))))

(defun bb-agent-list--insert-heading (heading count)
  "Insert the group HEADING of COUNT threads."
  (let ((start (point))
        (folded (member heading bb-agent-list--collapsed)))
    (insert (propertize (format "%s %s (%d)" (if folded "▸" "▾") heading count) 'face 'bb-agent-list-group) "\n")
    (put-text-property start (point) 'bb-agent-group heading)
    (not folded)))

(defvar bb-agent-list--refetched nil
  "Ids for which the project or machine list was already read again.")

(defun bb-agent-list--known (kind threads key fetch)
  "Return the KIND items that FETCH returns.
When a thread in THREADS names an id under KEY that the items lack, the
KIND list is read again once for that id."
  (let* ((items (ignore-errors (funcall fetch)))
         (missing (seq-uniq
                   (seq-filter (lambda (id)
                                 (and id (not (member id bb-agent-list--refetched))
                                      (not (seq-find (lambda (item) (equal (alist-get 'id item) id)) items))))
                               (mapcar (lambda (thread) (alist-get key thread)) threads)))))
    (if (null missing)
        items
      (setq bb-agent-list--refetched (append missing bb-agent-list--refetched))
      (remhash (list kind "list") bb-agent--cache)
      (ignore-errors (funcall fetch)))))

(defun bb-agent-list--fit-layout ()
  "Return the title's columns and the other columns that fit the list's window.
A narrow window drops the provider, then the machine, then the project,
so that the title keeps 30 columns."
  (let ((width (if-let* ((window (get-buffer-window (current-buffer) t)))
                   (window-body-width window)
                 most-positive-fixnum))
        (columns '((project . 18) (machine . 9) (provider . 13))))
    (catch 'found
      (dolist (shown '((project machine provider) (project machine) (project) ()))
        (let ((rest (- width 7 (apply #'+ (mapcar (lambda (column) (alist-get column columns)) shown)))))
          (when (>= rest 30)
            (throw 'found (cons (min 70 rest) shown)))))
      (list (max 10 (- width 7))))))

(defun bb-agent-list--window-resized (window)
  "Redraw the list in WINDOW when its width changes the layout of the rows."
  (with-current-buffer (window-buffer window)
    (unless (equal (bb-agent-list--fit-layout) bb-agent-list--layout)
      (bb-agent-list-redraw))))

(defun bb-agent-list-redraw ()
  "Redraw the thread list, keeping point on the same thread."
  (setq bb-agent-list--layout (bb-agent-list--fit-layout))
  (let* ((thread-at-point (get-text-property (point) 'bb-agent-thread))
         (group-at-point (get-text-property (point) 'bb-agent-group))
         (line (line-number-at-pos))
         (projects (bb-agent-list--known "project" bb-agent-list--threads 'projectId #'bb-agent--projects))
         (machines (bb-agent-list--known "machine" bb-agent-list--threads 'environmentHostId #'bb-agent--machines))
         (threads (bb-agent-list--sorted
                   (seq-filter #'bb-agent-list--matches-filter-p bb-agent-list--threads)))
         (pinned (seq-filter (lambda (thread) (alist-get 'pinnedAt thread)) threads))
         (rest (seq-remove (lambda (thread) (alist-get 'pinnedAt thread)) threads))
         (inhibit-read-only t))
    (erase-buffer)
    (when bb-agent-list--archived
      (insert (propertize "Archived threads\n" 'face 'bb-agent-list-group)))
    (when bb-agent-list--filter
      (insert (propertize (format "Filter: %s (%d/%d)\n" bb-agent-list--filter
                                  (length threads) (length bb-agent-list--threads))
                          'face 'bb-agent-list-group)))
    (when pinned
      (when (bb-agent-list--insert-heading "Pinned" (length pinned))
        (bb-agent-list--insert-threads pinned projects machines)))
    (if (eq bb-agent-list-group-by 'none)
        (progn
          (when pinned (bb-agent-list--insert-heading "Threads" (length rest)))
          (unless (and pinned (member "Threads" bb-agent-list--collapsed))
            (bb-agent-list--insert-threads rest projects machines)))
      (let ((groups nil))
        (dolist (thread rest)
          (let ((heading (bb-agent-list--group-of thread projects machines)))
            (push thread (alist-get heading groups nil nil #'equal))))
        (dolist (group (if (eq bb-agent-list-group-by 'section)
                           (let ((order (mapcar (lambda (section) (alist-get 'name section)) (bb-agent-list--sections))))
                             (sort groups :key (lambda (group) (or (seq-position order (car group)) most-positive-fixnum))
                                   :lessp #'<))
                         (sort groups :key #'car :lessp #'string<)))
          (when (bb-agent-list--insert-heading (car group) (length (cdr group)))
            (bb-agent-list--insert-threads (nreverse (cdr group)) projects machines)))))
    (when (null threads)
      (insert (propertize (cond (bb-agent-list--filter "No matching threads.  Press F to change or clear the filter.\n")
                                (bb-agent-list--archived "No archived threads.\n")
                                (t "No threads.  Press + to start one.\n"))
                          'face 'shadow)))
    (goto-char (point-min))
    (let ((found (or (and thread-at-point (text-property-search-forward 'bb-agent-thread thread-at-point t))
                     (and group-at-point (text-property-search-forward 'bb-agent-group group-at-point t)))))
      (if found (goto-char (prop-match-beginning found)) (forward-line (1- line))))))

(vow-defun bb-agent-list--refresh ()
  "Fetch the threads and redraw the current list buffer."
  (let* ((archived bb-agent-list--requested-archived)
         (threads (vow-await (apply #'bb-agent--run-json "thread" "list"
                                    (when archived '("--archived"))))))
    (when (and (derived-mode-p 'bb-agent-list-mode)
               (eq archived bb-agent-list--requested-archived))
      (let ((switched (not (eq archived bb-agent-list--archived))))
        (setq bb-agent-list--threads threads
              bb-agent-list--archived archived)
        (when switched
          (setq bb-agent-list--marked nil))
        (bb-agent-list-redraw)
        (when switched
          (goto-char (point-min))
          (when-let* ((first (text-property-search-forward 'bb-agent-thread)))
            (goto-char (prop-match-beginning first))))))))

(defun bb-agent-list--mode-line ()
  "Return the list's status for the mode line."
  (let ((waiting (cl-count-if (lambda (thread) (eq (alist-get 'hasPendingInteraction thread) t))
                              bb-agent-list--threads))
        (working (cl-count-if (lambda (thread) (eq (bb-agent-list--status thread) 'working))
                              bb-agent-list--threads)))
    (format " [%s, %d threads, %d working, %d waiting%s]"
            (pcase bb-agent-list--events-state
              ('live "live") ('connecting "connecting") ('reconnecting "reconnecting")
              (other (format "%s" other)))
            (length bb-agent-list--threads) working waiting
            (if bb-agent-list--update-available
                (format ", bb %s available (V)" bb-agent-list--update-available)
              ""))))

(defvar bb-agent-list--update-available nil
  "The newer bb version that is available, or nil.")

(defun bb-agent-list--check-updates ()
  "Find whether a newer bb is available, for the mode line."
  (vow-catch (vow-then (bb-agent--run-json "updates" "status")
                       (lambda (status)
                         (setq bb-agent-list--update-available
                               (and (eq (bb-agent-timeline--get status 'app 'updateAvailable) t)
                                    (bb-agent-timeline--get status 'app 'latestVersion)))
                         (force-mode-line-update t)))
             #'ignore))

(defun bb-agent-list--show-buffer (name insert &optional mode)
  "Show the read-only buffer NAME in MODE, filled by calling INSERT.
MODE defaults to `special-mode'."
  (let ((buffer (get-buffer-create name))
        (mode (or mode #'special-mode)))
    (with-current-buffer buffer
      (unless (eq major-mode mode) (funcall mode))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (funcall insert)
        (goto-char (point-min))))
    (pop-to-buffer buffer)
    (redisplay)
    buffer))

(defun bb-agent-list--insert-usage (usage)
  "Insert the provider USAGE of `bb settings usage', as the GUI's Provider usage."
  (dolist (entry usage)
    (let ((data (cdr entry)))
      (insert (propertize (format "%s" (car entry)) 'face 'bold)
              (pcase (alist-get 'status data)
                ("ok" (format "  %s" (or (alist-get 'planLabel data) "")))
                (status (propertize (format "  %s" status) 'face 'shadow)))
              "\n")
      (dolist (window (alist-get 'windows data))
        (insert (format "  %-22s %3d%%  resets %s\n"
                        (or (alist-get 'label window) "")
                        (or (alist-get 'usedPercent window) 0)
                        (if-let* ((reset (alist-get 'resetsAt window)))
                            (format-time-string "%Y-%m-%d %H:%M" (date-to-time reset))
                          "?")))))))

(defun bb-agent-usage ()
  "Show how much of each provider's usage limits is used."
  (interactive)
  (bb-agent--action (bb-agent--run-json "settings" "usage")
                    (lambda (usage)
                      (bb-agent-list--show-buffer "*bb usage*"
                                                  (lambda () (bb-agent-list--insert-usage usage))))))

(defun bb-agent-list--insert-updates (status)
  "Insert the update STATUS of `bb updates status'."
  (let ((app (alist-get 'app status)))
    (insert (propertize "bb" 'face 'bold)
            (format "  %s" (or (alist-get 'currentVersion app) "?"))
            (if (eq (alist-get 'updateAvailable app) t)
                (propertize (format "  →  %s available (a: update bb)" (alist-get 'latestVersion app)) 'face 'warning)
              "  up to date")
            "\n"))
  (dolist (machine (alist-get 'machines status))
    (insert "\n" (propertize (format "%s" (bb-agent-timeline--get machine 'host 'name)) 'face 'bold) "\n")
    (dolist (entry (alist-get 'providerStatus machine))
      (let ((value (cdr entry)))
        (insert (format "  %-14s %-12s%s\n"
                        (or (alist-get 'displayName value) (car entry))
                        (or (alist-get 'currentVersion value) (if (eq (alist-get 'installed value) t) "?" "not installed"))
                        (if (eq (alist-get 'needsUpdate value) t)
                            (propertize (format "  →  %s (p: update CLIs)" (or (alist-get 'latestVersion value) "")) 'face 'warning)
                          "")))))))

(defvar-keymap bb-agent-updates-mode-map
  :doc "Keymap of `bb-agent-updates-mode'."
  :parent special-mode-map
  "a" #'bb-agent-updates-apply-app
  "p" #'bb-agent-updates-apply-providers
  "g" #'bb-agent-updates)

(define-derived-mode bb-agent-updates-mode special-mode "bb updates"
  "Major mode that shows the update status of bb and the provider CLIs.
\\{bb-agent-updates-mode-map}")

(defun bb-agent-updates ()
  "Show whether bb and the provider CLIs on each machine have updates."
  (interactive)
  (bb-agent--action (bb-agent--run-json "updates" "status")
                    (lambda (status)
                      (bb-agent-list--show-buffer "*bb updates*"
                                                  (lambda () (bb-agent-list--insert-updates status))
                                                  #'bb-agent-updates-mode))))

(defun bb-agent-updates-apply-app ()
  "Download the available bb update and restart bb into it."
  (interactive)
  (when (yes-or-no-p "Update bb and restart it now? ")
    (bb-agent--action (bb-agent--run "updates" "app" "apply")
                      (lambda (_) (message "bb: updating bb")))))

(defun bb-agent-updates-apply-providers ()
  "Install or update every provider CLI that has an update."
  (interactive)
  (when (yes-or-no-p "Update the provider CLIs on every machine? ")
    (bb-agent--action (bb-agent--run "updates" "apply")
                      (lambda (_) (message "bb: updating the provider CLIs")))))


;;; Following changes

(defun bb-agent-list--relevant-p (record)
  "Return non-nil when RECORD changes what the thread list shows."
  (let ((metadata (alist-get 'Metadata record)))
    (or (cl-some (lambda (change) (not (equal change "events-appended")))
                 (alist-get 'Changes record))
        (assq 'StatusChange metadata)
        (assq 'HasPendingInteraction metadata))))

(defun bb-agent-list--on-record (record)
  "Handle the bb-events RECORD for the thread list."
  (pcase (alist-get 'Type record)
    ("connected" (setq bb-agent-list--events-state 'live)
     (bb-agent--schedule-refresh (get-buffer bb-agent-list-buffer-name)))
    ("disconnected" (setq bb-agent-list--events-state 'reconnecting))
    ("error" (setq bb-agent-list--events-state (or (alist-get 'Message record) "error")))
    ("changed"
     (when (and (equal (alist-get 'Entity record) "thread") (bb-agent-list--relevant-p record))
       (bb-agent--schedule-refresh (get-buffer bb-agent-list-buffer-name)))))
  (run-hook-with-args 'bb-agent-change-functions record)
  (force-mode-line-update t))

(defun bb-agent-list-events-start ()
  "Start following the thread list."
  (interactive)
  (unless (process-live-p bb-agent-list--events-process)
    ;; Its sentinel may not have run; it must not reset the new process.
    (bb-agent--stop-lines bb-agent-list--events-process)
    (let ((process (bb-agent--start-lines
                    "bb-events" '("changes" "follow-changes" "--targets" "Kind=thread-list")
                    #'bb-agent-list--on-record
                    (lambda (status)
                      (setq bb-agent-list--events-process nil)
                      (unless (stringp bb-agent-list--events-state)
                        (setq bb-agent-list--events-state (format "stopped (%s)" status)))
                      (force-mode-line-update t)))))
      (if (stringp process)
          (progn (setq bb-agent-list--events-state (format "not following (%s)" process))
                 (message "bb: %s; set `bb-agent-events-command'" process))
        (setq bb-agent-list--events-process process
              bb-agent-list--events-state 'connecting)))))

(defun bb-agent-list-events-stop ()
  "Stop following the thread list."
  (interactive)
  (bb-agent--stop-lines bb-agent-list--events-process)
  (setq bb-agent-list--events-process nil
        bb-agent-list--events-state 'stopped))


;;; Commands

(defun bb-agent-list--thread-id ()
  "Return the thread on the current line."
  (or (get-text-property (point) 'bb-agent-thread)
      (user-error "No thread on this line")))

(defun bb-agent-list--thread ()
  "Return the alist of the thread on the current line."
  (let ((id (bb-agent-list--thread-id)))
    (seq-find (lambda (thread) (equal (alist-get 'id thread) id)) bb-agent-list--threads)))

(defun bb-agent-list-open (other-window)
  "Open the thread on the current line; with OTHER-WINDOW, in another window."
  (interactive "P")
  (if-let* ((group (get-text-property (point) 'bb-agent-group)))
      (bb-agent-list-toggle-group group)
    (bb-agent-thread-open (bb-agent-list--thread-id) other-window)))

(defun bb-agent-list-open-other-window ()
  "Open the thread on the current line in another window, as the GUI's split."
  (interactive)
  (bb-agent-thread-open (bb-agent-list--thread-id) t))

(defun bb-agent-list-toggle-group (&optional group)
  "Fold or unfold the GROUP heading on the current line."
  (interactive)
  (let ((group (or group (get-text-property (point) 'bb-agent-group) (user-error "No group here"))))
    (setq bb-agent-list--collapsed (if (member group bb-agent-list--collapsed)
                                       (delete group bb-agent-list--collapsed)
                                     (cons group bb-agent-list--collapsed)))
    (bb-agent-list-redraw)))

(defun bb-agent-list--move (direction)
  "Move to the next row of a thread in DIRECTION, 1 or -1; return non-nil if moved."
  (let ((found (save-excursion
                 (let (found)
                   (while (and (not found) (= 0 (forward-line direction)) (not (eobp)))
                     (when (get-text-property (point) 'bb-agent-thread)
                       (setq found (point))))
                   found))))
    (when found (goto-char found))))

(defun bb-agent-list-next ()
  "Move to the next thread."
  (interactive)
  (unless (bb-agent-list--move 1) (message "No more threads")))

(defun bb-agent-list-previous ()
  "Move to the previous thread."
  (interactive)
  (unless (bb-agent-list--move -1) (message "No earlier threads")))

(defun bb-agent-list--next-attention-from (position &optional include-position)
  "Find the next row after POSITION that needs the user, or return nil.
With INCLUDE-POSITION, check the row at POSITION first."
  (let ((position (if include-position position
                    (next-single-property-change position 'bb-agent-thread)))
        found)
    (while (and position (not found))
      (let* ((id (get-text-property position 'bb-agent-thread))
             (thread (and id (seq-find (lambda (thread) (equal (alist-get 'id thread) id))
                                       bb-agent-list--threads))))
        (if (and thread (memq (bb-agent-list--status thread) '(waiting unread unread-error)))
            (setq found position)
          (setq position (next-single-property-change position 'bb-agent-thread)))))
    found))

(defun bb-agent-list-next-attention ()
  "Move to the next thread that waits for an answer or has unread news.
After the last one, start again from the top."
  (interactive)
  (let ((found (or (bb-agent-list--next-attention-from (line-end-position))
                   (bb-agent-list--next-attention-from (point-min) t))))
    (if found (goto-char found) (message "Nothing needs you"))))

(defun bb-agent-list--act (vow done-message)
  "Report VOW with DONE-MESSAGE and refresh the list."
  (let ((buffer (current-buffer)))
    (bb-agent--action vow (lambda (_)
                            (message "bb: %s" done-message)
                            (bb-agent--schedule-refresh buffer)))))

(defun bb-agent-list--targets ()
  "Return marked threads matching the filter, or the thread at point."
  (or (seq-filter (lambda (thread)
                    (and (member (alist-get 'id thread) bb-agent-list--marked)
                         (bb-agent-list--matches-filter-p thread)))
                  bb-agent-list--threads)
      (when (and bb-agent-list--filter bb-agent-list--marked)
        (user-error "No marked threads match the current filter"))
      (when-let* ((thread (bb-agent-list--thread))) (list thread))
      (user-error "No thread on this line")))

(defun bb-agent-list--act-all (threads function done-message)
  "Call FUNCTION, which returns a vow, on each of THREADS; report DONE-MESSAGE."
  (let ((buffer (current-buffer)))
    (bb-agent--action (vow-all (mapcar function threads))
                      (lambda (_)
                        (message "bb: %s" done-message)
                        (when (buffer-live-p buffer)
                          (with-current-buffer buffer (setq bb-agent-list--marked nil)))
                        (bb-agent--schedule-refresh buffer)))))

(defun bb-agent-list--describe (threads)
  "Return a short description of THREADS for a question."
  (if (cdr threads) (format "%d threads" (length threads)) (bb-agent-list--title (car threads))))

(defun bb-agent-list-mark ()
  "Mark the thread on the current line and move to the next one."
  (interactive)
  (when-let* ((id (bb-agent-list--thread-id)))
    (cl-pushnew id bb-agent-list--marked :test #'equal)
    (bb-agent-list-redraw))
  (bb-agent-list-next))

(defun bb-agent-list-unmark ()
  "Unmark the thread on the current line and move to the next one."
  (interactive)
  (when-let* ((id (bb-agent-list--thread-id)))
    (setq bb-agent-list--marked (delete id bb-agent-list--marked))
    (bb-agent-list-redraw))
  (bb-agent-list-next))

(defun bb-agent-list-unmark-all ()
  "Unmark every thread."
  (interactive)
  (setq bb-agent-list--marked nil)
  (bb-agent-list-redraw))

(defun bb-agent-list-toggle-pin ()
  "Pin or unpin the marked threads or the thread on the current line."
  (interactive)
  (let* ((threads (bb-agent-list--targets))
         (pin (not (alist-get 'pinnedAt (car threads)))))
    (bb-agent-list--act-all threads
                            (lambda (thread) (bb-agent--run "thread" (if pin "pin" "unpin") (alist-get 'id thread)))
                            (if pin "pinned" "unpinned"))))

(defun bb-agent-list-toggle-read ()
  "Mark the marked threads or the thread on the current line read or unread."
  (interactive)
  (let* ((threads (bb-agent-list--targets))
         (read (bb-agent-list--unread-p (car threads))))
    (bb-agent-list--act-all threads
                            (lambda (thread) (bb-agent--run "thread" (if read "read" "unread") (alist-get 'id thread)))
                            (if read "marked read" "marked unread"))))

(defun bb-agent-list-rename (title)
  "Rename the thread on the current line to TITLE."
  (interactive (list (read-string "Title: " (bb-agent-list--title (bb-agent-list--thread)))))
  (bb-agent-list--act (bb-agent--run "thread" "update" (bb-agent-list--thread-id) "--title" title) "renamed"))

(defun bb-agent-list-regenerate-title ()
  "Let bb title the thread on the current line again."
  (interactive)
  (bb-agent-list--act (bb-agent--run "thread" "regenerate-title" (bb-agent-list--thread-id)) "retitled"))

(defun bb-agent-list-archive ()
  "Archive the marked threads or the thread on the current line.
In the archived list, unarchive them."
  (interactive)
  (let ((threads (bb-agent-list--targets)))
    (if bb-agent-list--archived
        (bb-agent-list--act-all threads (lambda (thread) (bb-agent--run "thread" "unarchive" (alist-get 'id thread)))
                                "unarchived")
      (when (y-or-n-p (format "Archive %s? " (bb-agent-list--describe threads)))
        (bb-agent-list--act-all threads (lambda (thread) (bb-agent--run "thread" "archive" (alist-get 'id thread)))
                                "archived")))))

(defun bb-agent-list-delete ()
  "Delete the marked threads or the thread on the current line permanently."
  (interactive)
  (let ((threads (bb-agent-list--targets)))
    (when (yes-or-no-p (format "Delete %s permanently? " (bb-agent-list--describe threads)))
      (bb-agent-list--act-all threads
                              (lambda (thread) (bb-agent--run "thread" "delete" (alist-get 'id thread) "--yes"
                                                              "--confirm-child-threads"))
                              "deleted"))))

(defun bb-agent-list--read-section (prompt)
  "Read a section with PROMPT; return its id, `none' or a new section's name."
  (let* ((sections (bb-agent-list--sections))
         (choices (append (mapcar (lambda (section) (cons (alist-get 'name section) (alist-get 'id section)))
                                  sections)
                          '(("(no section)" . none))))
         (minibuffer-local-completion-map
          (let ((map (make-sparse-keymap)))
            (set-keymap-parent map minibuffer-local-completion-map)
            (keymap-set map "SPC" #'self-insert-command)
            map))
         (name (completing-read prompt choices)))
    (or (cdr (assoc name choices)) (string-trim name))))

(defun bb-agent-list-move-to-section (section)
  "Move the marked threads or the thread on the current line into SECTION.
SECTION is a section id, `none' to take them out of their section, or
the name of a new section to create."
  (interactive (list (bb-agent-list--read-section "Move to section: ")))
  (let* ((threads (bb-agent-list--targets))
         (section-id (if (and (stringp section) (not (seq-find (lambda (item) (equal (alist-get 'id item) section))
                                                                (bb-agent-list--sections))))
                         (progn
                           (when (string-empty-p section) (user-error "Name the section"))
                           (prog1 (alist-get 'id (vow-wait (bb-agent--run-json "thread" "section" "create" section)))
                             (bb-agent-list--forget-sections)))
                       section)))
    (bb-agent-list--act-all threads
                            (lambda (thread)
                              (if (eq section-id 'none)
                                  (bb-agent--run "thread" "update" (alist-get 'id thread) "--clear-section")
                                (bb-agent--run "thread" "update" (alist-get 'id thread) "--section" section-id)))
                            (if (eq section-id 'none) "removed from the section" "moved"))))

(defun bb-agent-list-rename-section (id name)
  "Rename the thread section ID to NAME."
  (interactive
   (let ((id (bb-agent-list--read-section "Rename section: ")))
     (unless (and (stringp id) (seq-find (lambda (item) (equal (alist-get 'id item) id)) (bb-agent-list--sections)))
       (user-error "Choose an existing section"))
     (list id (read-string "New name: "))))
  (bb-agent-list--act (bb-agent--run "thread" "section" "rename" id name) "section renamed")
  (bb-agent-list--forget-sections))

(defun bb-agent-list-delete-section (id)
  "Delete the thread section ID; its threads leave the section."
  (interactive
   (let ((id (bb-agent-list--read-section "Delete section: ")))
     (unless (and (stringp id) (seq-find (lambda (item) (equal (alist-get 'id item) id)) (bb-agent-list--sections)))
       (user-error "Choose an existing section"))
     (list id)))
  (when (y-or-n-p "Delete this section? ")
    (bb-agent-list--act (bb-agent--run "thread" "section" "delete" id "--yes") "section deleted")
    (bb-agent-list--forget-sections)))

(defun bb-agent-list-set-parent (parent)
  "Make PARENT the parent thread of the thread on the current line.
PARENT is a thread id, or nil to clear the parent."
  (interactive
   (let* ((id (bb-agent-list--thread-id))
          (choices (append '(("(no parent)" . nil))
                           (mapcar (lambda (thread) (cons (format "%s  [%s]" (bb-agent-list--title thread)
                                                                  (alist-get 'id thread))
                                                          (alist-get 'id thread)))
                                   (seq-remove (lambda (thread) (equal (alist-get 'id thread) id))
                                               bb-agent-list--threads)))))
     (list (cdr (assoc (completing-read "Parent thread: " choices nil t) choices)))))
  (let ((id (bb-agent-list--thread-id)))
    (bb-agent-list--act (if parent
                            (bb-agent--run "thread" "update" id "--parent-thread" parent)
                          (bb-agent--run "thread" "update" id "--clear-parent-thread"))
                        (if parent "parent set" "parent cleared"))))

(defun bb-agent-list-parent-notifications (value)
  "Set which turn outcomes of the thread on the current line wake its parent.
VALUE is auto, stuck or off, as the GUI's Notify parent menu."
  (interactive (list (bb-agent--read-choice "Notify parent"
                                            '(("auto" "auto" "Auto") ("stuck" "stuck" "When stuck")
                                              ("off" "off" "Off")))))
  (bb-agent-list--act (bb-agent--run "thread" "update" (bb-agent-list--thread-id) "--parent-notifications" value)
                      (format "notify parent: %s" value)))

(defun bb-agent-list-copy-link ()
  "Copy the GUI's link to the thread on the current line."
  (interactive)
  (bb-agent--copy-thread-url (bb-agent-list--thread)))

(defun bb-agent-list-respond ()
  "Answer the pending approval or question of the thread on the current line.
While the list shows that the thread waits, read its events until the
request arrives; a long history arrives in parts."
  (interactive)
  (let* ((id (bb-agent-list--thread-id))
         (list-buffer (current-buffer))
         (buffer (bb-agent-thread-open id t))
         (deadline (+ (float-time) 30)))
    (while (and (buffer-live-p buffer)
                (not (bb-agent-list--ready-to-respond-p list-buffer buffer id))
                (< (float-time) deadline))
      (accept-process-output nil 0.1))
    (unless (buffer-live-p buffer)
      (user-error "The thread buffer was closed"))
    (with-current-buffer buffer
      (bb-agent-thread-respond))))

(defun bb-agent-list--ready-to-respond-p (list-buffer thread-buffer id)
  "Return non-nil when waiting longer for a request of the thread ID is useless.
LIST-BUFFER says whether the thread waits, and THREAD-BUFFER follows it."
  (let ((waiting (and (buffer-live-p list-buffer)
                      (eq (alist-get 'hasPendingInteraction
                                     (seq-find (lambda (thread) (equal (alist-get 'id thread) id))
                                               (buffer-local-value 'bb-agent-list--threads list-buffer)))
                          t))))
    (with-current-buffer thread-buffer
      (or (stringp bb-agent-thread--connection)
          (and (eq bb-agent-thread--connection 'live)
               (if waiting
                   (bb-agent-timeline-pending-interactions bb-agent-thread--timeline)
                 bb-agent-thread--loaded))))))

(defun bb-agent-list-filter (query)
  "Show only rows whose title or thread ID contains QUERY.
Matching ignores case.  An empty QUERY clears the filter."
  (interactive (list (read-string "Filter by title or ID (empty clears): "
                                  bb-agent-list--filter)))
  (setq bb-agent-list--filter (unless (string-blank-p query) (string-trim query)))
  (let ((id (get-text-property (point) 'bb-agent-thread)))
    (bb-agent-list-redraw)
    (unless (and id (equal id (get-text-property (point) 'bb-agent-thread)))
      (goto-char (point-min))
      (when-let* ((first (text-property-search-forward 'bb-agent-thread)))
        (goto-char (prop-match-beginning first))))))

(defun bb-agent-list-refresh ()
  "Refresh the thread list, restarting its event stream if it has exited."
  (interactive)
  (bb-agent-list-events-start)
  (bb-agent--refresh-now (current-buffer)))

(defun bb-agent-list-toggle-archived ()
  "Show archived threads, or the active ones again."
  (interactive)
  (setq bb-agent-list--requested-archived (not bb-agent-list--requested-archived))
  (bb-agent--refresh-now (current-buffer)))

(defun bb-agent-list-choose-group (group)
  "Group the threads by GROUP: `none', `project', `machine' or `section'."
  (interactive
   (list (bb-agent--read-choice "Organize"
                                '(("none" none "One list") ("project" project "By project")
                                  ("machine" machine "By machine") ("section" section "Custom sections"))
                                (symbol-name bb-agent-list-group-by))))
  (setq bb-agent-list-group-by group)
  (message "bb: group by %s" group)
  (bb-agent-list-redraw))

(defun bb-agent-list-choose-sort (sort)
  "Sort the threads by SORT: `updated', `created' or `title'.
Choosing the current order again reverses it, as the GUI's menu does."
  (interactive
   (list (bb-agent--read-choice "Sort by"
                                '(("updated" updated "Updated at")
                                  ("created" created "Created at")
                                  ("title" title "Alphabetical"))
                                (symbol-name bb-agent-list-sort))))
  (if (eq sort bb-agent-list-sort)
      (setq bb-agent-list--descending (not bb-agent-list--descending))
    (setq bb-agent-list-sort sort
          bb-agent-list--descending (not (eq sort 'title))))
  (message "bb: sort by %s, %s" bb-agent-list-sort (if bb-agent-list--descending "descending" "ascending"))
  (bb-agent-list-redraw))

(defun bb-agent-list--match-text (result)
  "Return the first matched text of the search RESULT on one line."
  (when-let* ((text (alist-get 'text (car (alist-get 'matches result)))))
    (truncate-string-to-width (string-trim (replace-regexp-in-string "[ \t\n]+" " " text)) 90 nil nil "…")))

(defun bb-agent-list-search (query)
  "Search the threads and messages for QUERY and open a result at its match."
  (interactive (list (read-string "Search threads: ")))
  (let* ((output (vow-wait (bb-agent--run-json "thread" "search" query "--limit" "50")))
         (results (append (mapcar (lambda (result) (cons "" result))
                                  (bb-agent-timeline--get output 'active 'results))
                          (mapcar (lambda (result) (cons " (archived)" result))
                                  (bb-agent-timeline--get output 'archived 'results))))
         (choices (mapcar (lambda (entry)
                            (let ((thread (alist-get 'thread (cdr entry))))
                              (list (format "%s%s  [%s]" (bb-agent-list--title thread) (car entry)
                                            (alist-get 'id thread))
                                    (alist-get 'id thread)
                                    (bb-agent-list--match-text (cdr entry))
                                    (alist-get 'sourceSeq (car (alist-get 'matches (cdr entry)))))))
                          results))
         (completion-extra-properties
          (list :annotation-function
                (lambda (key)
                  (when-let* ((text (nth 2 (assoc key choices))))
                    (concat "  " (propertize text 'face 'completions-annotations)))))))
    (if (null choices)
        (message "bb: nothing matches %s" query)
      (let* ((choice (assoc (completing-read "Open: " choices nil t) choices))
             (buffer (bb-agent-thread-open (nth 1 choice))))
        (when (numberp (nth 3 choice))
          (bb-agent-thread-goto-seq buffer (nth 3 choice)))))))

(defvar-keymap bb-agent-list-mode-map
  :doc "Keymap of `bb-agent-list-mode'."
  :parent special-mode-map
  "RET" #'bb-agent-list-open
  "o" #'bb-agent-list-open-other-window
  "TAB" #'bb-agent-list-toggle-group
  "n" #'bb-agent-list-next
  "p" #'bb-agent-list-previous
  "N" #'bb-agent-list-next-attention
  "+" #'bb-agent-new-thread
  "a" #'bb-agent-list-respond
  "P" #'bb-agent-list-toggle-pin
  "r" #'bb-agent-list-toggle-read
  "R" #'bb-agent-list-rename
  "T" #'bb-agent-list-regenerate-title
  "D" #'bb-agent-list-archive
  "X" #'bb-agent-list-delete
  "w" #'bb-agent-list-copy-link
  "s" #'bb-agent-list-search
  "/" #'bb-agent-list-search
  "F" #'bb-agent-list-filter
  "g" #'bb-agent-list-refresh
  "A" #'bb-agent-list-toggle-archived
  "O" #'bb-agent-list-choose-group
  "S" #'bb-agent-list-choose-sort
  "m" #'bb-agent-list-mark
  "u" #'bb-agent-list-unmark
  "U" #'bb-agent-list-unmark-all
  ">" #'bb-agent-list-move-to-section
  "<" #'bb-agent-list-set-parent
  "$" #'bb-agent-usage
  "V" #'bb-agent-updates)

(defun bb-agent-list--kill ()
  "Cancel refresh and release the subscription owned by the list."
  (bb-agent--cancel-refresh)
  (when (and (eq (current-buffer) (get-buffer bb-agent-list-buffer-name))
             (not bb-agent-change-functions))
    (bb-agent-list-events-stop)))

(define-derived-mode bb-agent-list-mode special-mode "bb threads"
  "Major mode that lists bb threads and follows their changes.
\\{bb-agent-list-mode-map}"
  (setq-local bb-agent--refresh-function #'bb-agent-list--refresh)
  (setq-local revert-buffer-function (lambda (&rest _) (bb-agent-list-refresh)))
  (setq-local mode-line-process '(:eval (string-replace "%" "%%" (bb-agent-list--mode-line))))
  (setq-local truncate-lines t)
  (add-hook 'window-size-change-functions #'bb-agent-list--window-resized nil t)
  (add-hook 'kill-buffer-hook #'bb-agent-list--kill nil t)
  (add-hook 'change-major-mode-hook #'bb-agent-list--kill nil t))

(defun bb-agent-list ()
  "List the bb threads and follow their changes."
  (interactive)
  (let ((buffer (get-buffer-create bb-agent-list-buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'bb-agent-list-mode)
        (bb-agent-list-mode)))
    (bb-agent-list-events-start)
    (bb-agent--refresh-now buffer)
    (bb-agent-list--check-updates)
    (vow-catch (vow-then (bb-agent--run-json "settings" "completed-turns")
                         (lambda (settings) (puthash '("settings" "completed-turns") settings bb-agent--cache)))
               #'ignore)
    (pop-to-buffer-same-window buffer)
    buffer))

(provide 'bb-agent-list)

;;; bb-agent-list.el ends here
