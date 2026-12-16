;;; bb-agent-timeline.el --- Build and draw a bb thread's timeline  -*- lexical-binding: t; -*-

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

;; The timeline of a bb thread, built from the events that
;; `bb-events threads follow-events' prints.  `bb-agent-timeline-apply'
;; folds one event into a timeline; `bb-agent-timeline-insert' draws
;; the timeline into the current buffer with foldable items, in the
;; way the bb GUI draws its conversation: messages stay open, the work
;; between them (thoughts, commands, reads, edits, tools) folds into a
;; summary line once it is done, and the work in progress stays open.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'button)
(require 'json)
(require 'diff-mode)

(defgroup bb-agent-timeline nil
  "Faces and options of the bb thread timeline."
  :group 'bb-agent)

(defface bb-agent-user
  '((t :inherit font-lock-keyword-face :weight bold :extend t))
  "Face of the header of a user message.")

(defface bb-agent-user-body
  '((((background light)) :background "#f2f2f7" :extend t)
    (((background dark)) :background "#26262c" :extend t)
    (t :inherit default))
  "Face of the text of a user message.")

(defface bb-agent-work
  '((t :inherit shadow))
  "Face of the header of a work item, such as a command or a thought.")

(defface bb-agent-running
  '((t :inherit warning :weight bold))
  "Face of the header of a work item in progress.")

(defface bb-agent-failed
  '((t :inherit error))
  "Face of a failed item and of errors.")

(defface bb-agent-attention
  '((t :inherit warning :weight bold))
  "Face of a card that waits for the user.")

(defface bb-agent-detail
  '((t :inherit fixed-pitch))
  "Face of command output and other details.")

(defface bb-agent-reasoning
  '((t :inherit shadow :slant italic))
  "Face of the text of a thought.")

(defface bb-agent-turn
  '((t :inherit shadow :height 0.9))
  "Face of the line that ends a turn.")

(defcustom bb-agent-timeline-fontify-markdown t
  "Non-nil means fontify assistant messages as markdown.
This needs `markdown-mode'."
  :type 'boolean)

(defcustom bb-agent-timeline-user-fold-lines 12
  "User messages longer than this many lines start folded."
  :type 'natnum)

(defcustom bb-agent-timeline-output-lines 400
  "Maximum number of output lines shown for one command; the rest is cut."
  :type 'natnum)


;;; Model

(cl-defstruct (bb-agent-item (:constructor bb-agent-item--create))
  "One row of the timeline."
  id kind data text output status started-at completed-at turn seq created-seq)

(cl-defstruct (bb-agent-timeline (:constructor bb-agent-timeline--create))
  "The timeline of one thread."
  (items nil) (index (make-hash-table :test #'equal)) (last-seq 0)
  title (turn-starts (make-hash-table :test #'equal)) (turn-seqs (make-hash-table :test #'equal))
  (running-turns nil))

(defun bb-agent-timeline-create ()
  "Return an empty timeline."
  (bb-agent-timeline--create))

(defun bb-agent-timeline-item-list (timeline)
  "Return the items of TIMELINE in order."
  (reverse (bb-agent-timeline-items timeline)))

(defvar bb-agent-timeline--seq nil
  "Sequence number of the event being applied.")

(defun bb-agent-timeline--item (timeline id kind &optional time turn)
  "Return the item ID of TIMELINE, creating one of KIND at TIME in TURN.
The item records the sequence number of the event being applied."
  (let ((item (or (gethash id (bb-agent-timeline-index timeline))
                  (let ((item (bb-agent-item--create :id id :kind kind :status "running"
                                                     :started-at time :turn turn
                                                     :created-seq bb-agent-timeline--seq)))
                    (puthash id item (bb-agent-timeline-index timeline))
                    (push item (bb-agent-timeline-items timeline))
                    item))))
    (when bb-agent-timeline--seq
      (setf (bb-agent-item-seq item) bb-agent-timeline--seq))
    item))

(defun bb-agent-timeline--get (alist &rest keys)
  "Follow KEYS through the nested ALIST."
  (let ((value alist))
    (dolist (key keys value)
      (setq value (and (listp value) (alist-get key value))))))

(defun bb-agent-timeline--input-text (input)
  "Return the text of the turn INPUT list."
  (string-join
   (delq nil (mapcar (lambda (part)
                       (pcase (and (not (equal (alist-get 'visibility part) "agent-only"))
                                   (alist-get 'type part))
                         ("text" (alist-get 'text part))
                         ("localImage" (format "[image: %s]" (file-name-nondirectory (alist-get 'path part))))
                         ("localFile" (format "[file: %s]" (file-name-nondirectory (alist-get 'path part))))
                         (_ nil)))
                     input))
   "\n"))

(defun bb-agent-timeline--merge-item (item new-item)
  "Copy the fields of the event's NEW-ITEM alist into ITEM."
  (setf (bb-agent-item-data item)
        (let ((data (copy-alist (bb-agent-item-data item))))
          (dolist (field new-item data)
            (setf (alist-get (car field) data) (cdr field))))))

(defun bb-agent-timeline-apply (timeline event)
  "Fold the bb thread EVENT, an alist, into TIMELINE.
Events at or below the last applied sequence number are ignored, so
applying the same events twice keeps the timeline unchanged."
  (let* ((seq (alist-get 'seq event))
         (type (alist-get 'type event))
         (data (alist-get 'data event))
         (time (alist-get 'createdAt event))
         (turn (bb-agent-timeline--get event 'scope 'turnId))
         (bb-agent-timeline--seq (and (numberp seq) seq)))
    (when (or (not (numberp seq)) (> seq (bb-agent-timeline-last-seq timeline)))
      (pcase type
        ("client/turn/requested"
         (let ((text (bb-agent-timeline--input-text (alist-get 'input data))))
           (unless (string-empty-p text)
             (let ((item (bb-agent-timeline--item timeline (or (alist-get 'requestId data) seq)
                                                  'user time)))
               (setf (bb-agent-item-data item) data
                     (bb-agent-item-text item) text
                     (bb-agent-item-status item) "sent")))))
        ("turn/started"
         (puthash turn time (bb-agent-timeline-turn-starts timeline))
         (puthash turn seq (bb-agent-timeline-turn-seqs timeline))
         (push turn (bb-agent-timeline-running-turns timeline)))
        ("turn/completed"
         (setf (bb-agent-timeline-running-turns timeline)
               (delete turn (bb-agent-timeline-running-turns timeline)))
         (let ((item (bb-agent-timeline--item timeline (format "turn:%s" turn) 'turn
                                              (gethash turn (bb-agent-timeline-turn-starts timeline))
                                              turn)))
           (setf (bb-agent-item-data item) data
                 (bb-agent-item-status item) (or (alist-get 'status data) "completed")
                 (bb-agent-item-completed-at item) time)))
        ((or "item/started" "item/completed")
         (let* ((new-item (alist-get 'item data))
                (kind (intern (or (alist-get 'type new-item) "unknown")))
                (item (bb-agent-timeline--item timeline (alist-get 'id new-item) kind time turn)))
           (bb-agent-timeline--merge-item item new-item)
           (when (equal type "item/completed")
             (setf (bb-agent-item-completed-at item) time
                   (bb-agent-item-status item) (or (alist-get 'status new-item) "completed"))
             (pcase kind
               ('agentMessage (setf (bb-agent-item-text item)
                                    (or (alist-get 'text new-item) (bb-agent-item-text item))))
               ('reasoning (let ((content (string-join (append (alist-get 'summary new-item)
                                                               (alist-get 'content new-item))
                                                       "\n\n")))
                             (unless (string-empty-p content)
                               (setf (bb-agent-item-text item) content))))
               ('commandExecution (when-let* ((output (alist-get 'aggregatedOutput new-item)))
                                    (setf (bb-agent-item-output item) output)))))))
        ((or "item/agentMessage/delta" "item/reasoning/textDelta" "item/plan/delta")
         (let ((item (bb-agent-timeline--item timeline (alist-get 'itemId data)
                                              (if (equal type "item/agentMessage/delta")
                                                  'agentMessage
                                                'reasoning)
                                              time turn)))
           (setf (bb-agent-item-text item) (concat (bb-agent-item-text item) (alist-get 'delta data)))))
        ((or "item/commandExecution/outputDelta" "item/fileChange/outputDelta")
         (let ((item (bb-agent-timeline--item timeline (alist-get 'itemId data)
                                              (if (equal type "item/fileChange/outputDelta")
                                                  'fileChange
                                                'commandExecution)
                                              time turn)))
           (setf (bb-agent-item-output item) (concat (bb-agent-item-output item) (alist-get 'delta data)))))
        ((or "item/backgroundTask/progress" "item/backgroundTask/completed")
         (let ((item (bb-agent-timeline--item timeline (or (alist-get 'itemId data)
                                                           (bb-agent-timeline--get data 'item 'id))
                                              'backgroundTask time turn)))
           (bb-agent-timeline--merge-item item (or (alist-get 'item data) data))
           (when (equal type "item/backgroundTask/completed")
             (setf (bb-agent-item-status item) "completed"
                   (bb-agent-item-completed-at item) time))))
        ("system/thread-provisioning"
         (let ((item (bb-agent-timeline--item timeline (or (alist-get 'provisioningId data) "provisioning")
                                              'provisioning time)))
           (setf (bb-agent-item-data item) data
                 (bb-agent-item-status item) (or (alist-get 'status data) "active"))
           (unless (equal (alist-get 'status data) "active")
             (setf (bb-agent-item-completed-at item) time))))
        ((or "system/interaction/lifecycle" "system/userQuestion/lifecycle")
         (let* ((interaction (or (alist-get 'interaction data) data))
                (item (bb-agent-timeline--item timeline (or (alist-get 'id interaction) seq)
                                               'interaction time turn)))
           (setf (bb-agent-item-data item) interaction
                 (bb-agent-item-status item) (or (alist-get 'status interaction)
                                                 (alist-get 'lifecycle interaction)))))
        ((or "provider/error" "system/error")
         (let ((item (bb-agent-timeline--item timeline (format "error:%s" seq) 'error time turn)))
           (setf (bb-agent-item-data item) data
                 (bb-agent-item-status item) "failed")))
        ("provider/warning"
         (let ((item (bb-agent-timeline--item timeline (format "warning:%s" seq) 'warning time turn)))
           (setf (bb-agent-item-data item) data
                 (bb-agent-item-status item) "completed")))
        ("system/thread/interrupted"
         (let ((item (bb-agent-timeline--item timeline (format "interrupted:%s" seq) 'interrupted time)))
           (setf (bb-agent-item-data item) data
                 (bb-agent-item-status item) "completed")))
        ((or "thread/compacted" "thread/context/cleared")
         (unless (and (equal type "thread/compacted")
                      (seq-some (lambda (item) (and (eq (bb-agent-item-kind item) 'contextCompaction)
                                                    (equal (bb-agent-item-turn item) turn)))
                                (bb-agent-timeline-items timeline)))
           (let ((item (bb-agent-timeline--item timeline (format "context:%s" seq) 'context time)))
             (setf (bb-agent-item-data item) (list (cons 'type type))
                   (bb-agent-item-status item) "completed"))))
        ("system/operation"
         (let ((cutoff (bb-agent-timeline--get data 'metadata 'cutoffSequence)))
           (when (and (numberp cutoff) (equal (alist-get 'status data) "completed"))
             (bb-agent-timeline--cut timeline cutoff)))
         (unless (member (alist-get 'operation data) '("edit_message" "plugin_interaction"))
           (let ((item (bb-agent-timeline--item timeline
                                                (format "operation:%s" (or (alist-get 'operationId data) seq))
                                                'operation time)))
             (setf (bb-agent-item-data item) data
                   (bb-agent-item-status item) (alist-get 'status data)))))
        ("thread/name/updated"
         (setf (bb-agent-timeline-title timeline) (alist-get 'threadName data))))
      (when (numberp seq)
        (setf (bb-agent-timeline-last-seq timeline) seq)))
    timeline))

(defun bb-agent-timeline--cut (timeline cutoff)
  "Drop the items and turns of TIMELINE that began at sequence CUTOFF or later.
The server removes these events when a message is edited, so the
timeline matches what reading the thread again shows."
  (let ((index (bb-agent-timeline-index timeline))
        (seqs (bb-agent-timeline-turn-seqs timeline)))
    (setf (bb-agent-timeline-items timeline)
          (seq-remove (lambda (item)
                        (let ((created (bb-agent-item-created-seq item)))
                          (when (and (numberp created) (>= created cutoff))
                            (remhash (bb-agent-item-id item) index)
                            t)))
                      (bb-agent-timeline-items timeline)))
    (setf (bb-agent-timeline-running-turns timeline)
          (seq-remove (lambda (turn)
                        (let ((start (gethash turn seqs)))
                          (and (numberp start) (>= start cutoff))))
                      (bb-agent-timeline-running-turns timeline)))))

(defun bb-agent-timeline-running-p (timeline)
  "Return non-nil when a turn of TIMELINE is in progress."
  (and (bb-agent-timeline-running-turns timeline) t))

(defun bb-agent-timeline-pending-interactions (timeline)
  "Return the pending interaction items of TIMELINE, oldest first."
  (seq-filter (lambda (item)
                (and (eq (bb-agent-item-kind item) 'interaction)
                     (member (bb-agent-item-status item) '("pending"))))
              (bb-agent-timeline-item-list timeline)))


;;; Classification

(defconst bb-agent-timeline--work-kinds
  '(reasoning commandExecution fileRead fileChange toolCall webSearch webFetch
              search delegation backgroundTask imageView imageGeneration
              contextCompaction planSteps)
  "Item kinds that are work between messages.")

(defun bb-agent-timeline--settled-approval-p (item)
  "Return non-nil when ITEM is an approval that was already answered."
  (and (eq (bb-agent-item-kind item) 'interaction)
       (equal (bb-agent-timeline--get (bb-agent-item-data item) 'payload 'kind) "approval")
       (not (equal (bb-agent-item-status item) "pending"))))

(defun bb-agent-timeline--work-p (item)
  "Return non-nil when ITEM is work rather than a message or a card."
  (memq (bb-agent-item-kind item) bb-agent-timeline--work-kinds))

(defun bb-agent-timeline--hidden-p (item)
  "Return non-nil when ITEM is not drawn, as the GUI suppresses it."
  (or (eq (bb-agent-timeline--get (bb-agent-item-data item) 'presentation 'suppress) t)
      (bb-agent-timeline--settled-approval-p item)
      (and (eq (bb-agent-item-kind item) 'agentMessage)
           (string-empty-p (string-trim (or (bb-agent-item-text item) ""))))
      (memq (bb-agent-item-kind item) '(unknown userMessage))))

(defun bb-agent-timeline--duration (item &optional now)
  "Return the duration of ITEM in seconds, using NOW when it still runs."
  (let ((start (bb-agent-item-started-at item))
        (end (or (bb-agent-item-completed-at item) now)))
    (when (and (numberp start) (numberp end))
      (max 0 (/ (- end start) 1000.0)))))

(defun bb-agent-timeline--format-duration (seconds)
  "Format SECONDS like the GUI: 4s, 1m 3s, 2h 5m."
  (if (null seconds)
      ""
    (let ((total (round seconds)))
      (cond
       ((< total 60) (format "%ds" total))
       ((< total 3600) (format "%dm %ds" (/ total 60) (% total 60)))
       (t (format "%dh %dm" (/ total 3600) (% (/ total 60) 60)))))))

(defun bb-agent-timeline--failed-p (item)
  "Return non-nil when ITEM failed."
  (or (member (bb-agent-item-status item) '("failed" "declined" "error"))
      (let ((code (alist-get 'exitCode (bb-agent-item-data item))))
        (and (numberp code) (/= code 0)))))

(defun bb-agent-timeline--running-p (item)
  "Return non-nil when ITEM is still in progress."
  (member (bb-agent-item-status item) '("running" "inProgress" "in_progress" "active" "pending")))

(defun bb-agent-timeline--short-path (path)
  "Return PATH shortened for a header line."
  (if (and (stringp path) (> (length path) 70))
      (concat "…" (substring path (- (length path) 69)))
    (or path "")))

(defun bb-agent-timeline--change-stats (change)
  "Return (ADDED . REMOVED) line counts of the diff in CHANGE."
  (let ((added 0) (removed 0))
    (dolist (line (split-string (or (alist-get 'diff change) "") "\n"))
      (cond ((string-prefix-p "+++" line))
            ((string-prefix-p "---" line))
            ((string-prefix-p "+" line) (cl-incf added))
            ((string-prefix-p "-" line) (cl-incf removed))))
    (cons added removed)))

(defun bb-agent-timeline--label (item)
  "Return the GUI's label for ITEM, such as \"Ran command\"."
  (let* ((presentation (alist-get 'presentation (bb-agent-item-data item)))
         (label (alist-get 'label presentation)))
    (if (bb-agent-timeline--running-p item)
        (alist-get 'pending label)
      (alist-get 'completed label))))

(defun bb-agent-timeline--plural (count word)
  "Return COUNT and WORD, with WORD in the plural unless COUNT is 1."
  (format "%d %s%s" count word (if (= count 1) "" "s")))

(defun bb-agent-timeline--category (item)
  "Return the GUI's summary category of the work ITEM, or nil."
  (pcase (bb-agent-item-kind item)
    ((or 'fileRead 'search) 'exploration)
    ('commandExecution 'commands)
    ('fileChange 'fileChanges)
    ((or 'webSearch 'webFetch) 'webResearch)
    ('imageGeneration 'imageGenerations)
    ('imageView 'imageViews)
    ('delegation 'delegations)
    ('planSteps 'planUpdates)
    ('toolCall 'tools)))

(defun bb-agent-timeline--file-changes-phrase (items)
  "Return the GUI's phrase for the file changes in ITEMS."
  (let ((counts (list (list "add" "Created" 0) (list "delete" "Deleted" 0)
                      (list "update" "Edited" 0) (list "rename" "Renamed" 0))))
    (dolist (item items)
      (when (eq (bb-agent-item-kind item) 'fileChange)
        (dolist (change (alist-get 'changes (bb-agent-item-data item)))
          (let ((entry (or (assoc (alist-get 'kind change) counts) (assoc "update" counts))))
            (cl-incf (nth 2 entry))))))
    (let ((present (seq-filter (lambda (entry) (> (nth 2 entry) 0)) counts)))
      (pcase (length present)
        (0 nil)
        (1 (format "%s %s" (nth 1 (car present)) (bb-agent-timeline--plural (nth 2 (car present)) "file")))
        (_ (format "Edited %s" (bb-agent-timeline--plural (apply #'+ (mapcar (lambda (entry) (nth 2 entry)) present))
                                                          "file")))))))

(defun bb-agent-timeline--approval-summary (items)
  "Return the GUI's title for work ITEMS that all wait for or were denied approval.
Return nil unless every command, file change and tool call in ITEMS has
the same approval status and no other work is among them."
  (let ((status nil) (commands 0) (changes 0) (tools 0) (ok t))
    (dolist (item items)
      (let ((kind (bb-agent-item-kind item))
            (approval (alist-get 'approvalStatus (bb-agent-item-data item))))
        (cond ((eq kind 'reasoning))
              ((and (memq kind '(commandExecution fileChange toolCall)) (stringp approval)
                    (or (null status) (equal status approval)))
               (setq status approval)
               (pcase kind
                 ('commandExecution (cl-incf commands))
                 ('fileChange (cl-incf changes))
                 (_ (cl-incf tools))))
              (t (setq ok nil)))))
    (when (and ok status)
      (let ((detail (string-join (delq nil (list (when (> commands 0) (bb-agent-timeline--plural commands "command"))
                                                 (when (> changes 0) (bb-agent-timeline--plural changes "file change"))
                                                 (when (> tools 0) (bb-agent-timeline--plural tools "tool"))))
                                 ", ")))
        (if (equal status "denied")
            (format "Denied %s" detail)
          (format "Waiting for approval on %s" detail))))))

(defun bb-agent-timeline-summary (items)
  "Return the one-line summary of the work ITEMS, in the GUI's words.
Each kind of work gives one phrase, in the order the kinds first
appear; thoughts and answers are not counted."
  (let ((categories nil))
    (dolist (item items)
      (when-let* ((category (bb-agent-timeline--category item)))
        (unless (memq category categories)
          (push category categories))))
    (cl-flet ((count (&rest kinds) (cl-count-if (lambda (item) (memq (bb-agent-item-kind item) kinds)) items)))
      (let* ((phrases
              (delq nil
                    (mapcar
                     (lambda (category)
                       (pcase category
                         ('exploration
                          (let* ((files (length (delete-dups
                                                 (mapcar (lambda (item) (or (alist-get 'path (bb-agent-item-data item))
                                                                            (bb-agent-item-id item)))
                                                         (seq-filter (lambda (item) (eq (bb-agent-item-kind item) 'fileRead))
                                                                     items)))))
                                 (searches (count 'search))
                                 (parts (delq nil (list (when (> files 0) (bb-agent-timeline--plural files "file"))
                                                        (when (> searches 0)
                                                          (format "%d search%s" searches (if (= searches 1) "" "es")))))))
                            (when parts (format "Explored %s" (string-join parts ", ")))))
                         ('commands (format "Ran %s" (bb-agent-timeline--plural (count 'commandExecution) "command")))
                         ('fileChanges (bb-agent-timeline--file-changes-phrase items))
                         ('webResearch
                          (let ((queries (count 'webSearch)) (pages (count 'webFetch)))
                            (format "Researched %s"
                                    (string-join (delq nil (list (when (> queries 0)
                                                                   (format "%d search quer%s" queries (if (= queries 1) "y" "ies")))
                                                                 (when (> pages 0) (bb-agent-timeline--plural pages "web page"))))
                                                 ", "))))
                         ('imageGenerations (format "Generated %s" (bb-agent-timeline--plural (count 'imageGeneration) "image")))
                         ('imageViews (format "Viewed %s" (bb-agent-timeline--plural (count 'imageView) "image")))
                         ('delegations (format "Ran %s" (bb-agent-timeline--plural (count 'delegation) "subagent")))
                         ('planUpdates (format "Updated plan %s" (bb-agent-timeline--plural (count 'planSteps) "time")))
                         ('tools (format "Ran %s" (bb-agent-timeline--plural (count 'toolCall) "tool")))))
                     (nreverse categories))))
             (errors (cl-count-if #'bb-agent-timeline--failed-p items))
             (interrupted (cl-count-if (lambda (item) (equal (bb-agent-item-status item) "interrupted")) items))
             (approval (bb-agent-timeline--approval-summary items))
             (text (if approval approval (if phrases
                       (string-join (cons (car phrases)
                                          (mapcar (lambda (phrase)
                                                    (concat (downcase (substring phrase 0 1)) (substring phrase 1)))
                                                  (cdr phrases)))
                                    ", ")
                     "Worked"))))
        (concat text
                (if (> errors 0) (format "  %s" (bb-agent-timeline--plural errors "error")) "")
                (if (> interrupted 0) (format "  %d interrupted" interrupted) ""))))))

(defconst bb-agent-timeline--active-verbs
  '(("Explored" . "Exploring") ("Ran" . "Running") ("Edited" . "Editing") ("Created" . "Creating")
    ("Deleted" . "Deleting") ("Renamed" . "Renaming") ("Researched" . "Researching")
    ("Viewed" . "Viewing") ("Generated" . "Generating") ("Worked" . "Working"))
  "The GUI's verbs for work in progress, by the verbs of finished work.")

(defun bb-agent-timeline--active-summary (summary)
  "Return SUMMARY of finished work in the words of work in progress."
  (let ((case-fold-search nil))
    (setq summary (replace-regexp-in-string "Updated plan [0-9]+ times?" "Updating plan" summary t t))
    (dolist (verb bb-agent-timeline--active-verbs summary)
      (setq summary (replace-regexp-in-string (concat "\\b" (car verb) "\\b") (cdr verb) summary t t))
      (setq summary (replace-regexp-in-string (concat "\\b" (downcase (car verb)) "\\b")
                                              (downcase (cdr verb)) summary t t)))))

(defun bb-agent-timeline--capitalize-first (string)
  "Return STRING with its first character in upper case."
  (if (string-empty-p string) string
    (concat (upcase (substring string 0 1)) (substring string 1))))


;;; Drawing

(defvar-local bb-agent-timeline--folds nil
  "Hash table of fold keys to `open' or `closed', set by the user.")

(defun bb-agent-timeline--folds ()
  "Return the fold table of the current buffer."
  (or bb-agent-timeline--folds
      (setq bb-agent-timeline--folds (make-hash-table :test #'equal))))

(defun bb-agent-timeline-open-p (key default)
  "Return non-nil when the fold KEY is open, using DEFAULT when unset."
  (pcase (gethash key (bb-agent-timeline--folds))
    ('open t)
    ('closed nil)
    (_ default)))

(defun bb-agent-timeline-toggle (key default)
  "Toggle the fold KEY whose unset state is DEFAULT."
  (puthash key (if (bb-agent-timeline-open-p key default) 'closed 'open)
           (bb-agent-timeline--folds)))

(defvar bb-agent-timeline-action-function nil
  "Function called with an action and its arguments by the timeline's buttons.")

(defun bb-agent-timeline--insert-header (key default face text &optional anchor)
  "Insert a foldable header line TEXT in FACE for the fold KEY with DEFAULT.
ANCHOR names the item that the line belongs to."
  (let ((open (bb-agent-timeline-open-p key default))
        (start (point)))
    (insert (if open "▾ " "▸ ") (propertize text 'face face) "\n")
    (add-text-properties start (point)
                         (list 'bb-agent-fold key 'bb-agent-fold-default default
                               'bb-agent-anchor (or anchor key)))
    open))

(defun bb-agent-timeline--insert-body (text face &optional indent)
  "Insert TEXT in FACE, indented by INDENT spaces (default 4)."
  (let ((prefix (make-string (or indent 4) ?\s)))
    (dolist (line (split-string (string-trim-right (or text "")) "\n"))
      (insert prefix (propertize line 'face face) "\n"))))

(defun bb-agent-timeline--fontify (text mode)
  "Return TEXT fontified by the major MODE, or TEXT when MODE is not available."
  (if (fboundp mode)
      (condition-case nil
          (with-temp-buffer
            (insert text)
            (delay-mode-hooks (funcall mode))
            (font-lock-ensure)
            (buffer-string))
        (error text))
    text))

(defun bb-agent-timeline--markdown (text)
  "Return the markdown TEXT fontified for display."
  (if (and bb-agent-timeline-fontify-markdown (require 'markdown-mode nil t))
      (bb-agent-timeline--fontify text 'gfm-view-mode)
    text))

(defun bb-agent-timeline--time (milliseconds)
  "Format the epoch MILLISECONDS as a local time of day."
  (if (numberp milliseconds)
      (format-time-string "%H:%M" (/ milliseconds 1000.0))
    ""))

(defun bb-agent-timeline--work-title (item now)
  "Return the header text of the work ITEM at NOW."
  (let* ((data (bb-agent-item-data item))
         (duration (bb-agent-timeline--format-duration (bb-agent-timeline--duration item now)))
         (running (bb-agent-timeline--running-p item))
         (failed (bb-agent-timeline--failed-p item))
         (title
          (pcase (bb-agent-item-kind item)
            ('reasoning (format "%s %s" (if running "Thinking" "Thought") duration))
            ('commandExecution
             (format "%s %s  %s%s" (if running "Running" "Ran")
                     (string-trim (car (split-string (or (alist-get 'title (alist-get 'presentation data))
                                                         (alist-get 'command data) "")
                                                     "\n")))
                     duration
                     (let ((code (alist-get 'exitCode data)))
                       (if (and (numberp code) (/= code 0)) (format "  exit %d" code) ""))))
            ('fileRead (format "Read %s" (bb-agent-timeline--short-path (alist-get 'path data))))
            ('fileChange
             (string-join
              (mapcar (lambda (change)
                        (let ((stats (bb-agent-timeline--change-stats change)))
                          (format "%s %s +%d −%d"
                                  (pcase (alist-get 'kind change)
                                    ("add" "Created") ("delete" "Deleted") (_ "Edited"))
                                  (bb-agent-timeline--short-path (alist-get 'path change))
                                  (car stats) (cdr stats))))
                      (alist-get 'changes data))
              ", "))
            ('toolCall (format "%s %s" (or (bb-agent-timeline--label item)
                                           (format "Ran %s" (alist-get 'tool data)))
                               (or (alist-get 'title (alist-get 'presentation data)) "")))
            ('webSearch (format "Searched the web: %s" (string-join (alist-get 'queries data) ", ")))
            ('webFetch (format "Fetched %s" (alist-get 'url data)))
            ('search (format "Searched %s" (or (alist-get 'query data) "")))
            ('delegation (format "%s %s" (if running "Running subagent" "Ran subagent")
                                 (or (alist-get 'label data) "")))
            ('backgroundTask (format "Background %s: %s" (or (alist-get 'taskType data) "task")
                                     (or (alist-get 'description data) "")))
            ('contextCompaction (or (bb-agent-timeline--label item)
                                    (if running "Compacting context" "Compacted context")))
            ('interaction (format "%s: %s"
                                  (bb-agent-timeline--capitalize-first (bb-agent-timeline--resolution-text data))
                                  (car (split-string (bb-agent-timeline--interaction-title data) "\n"))))
            ('warning (format "Warning: %s" (car (split-string (or (alist-get 'summary data) "") "\n"))))
            (kind (format "%s" (or (bb-agent-timeline--label item) kind))))))
    (concat (string-trim title) (if failed "  ✗" ""))))

(defun bb-agent-timeline--work-body (item)
  "Insert the details of the work ITEM."
  (let ((data (bb-agent-item-data item)))
    (pcase (bb-agent-item-kind item)
      ('reasoning (bb-agent-timeline--insert-body (bb-agent-item-text item) 'bb-agent-reasoning))
      ('commandExecution
       (bb-agent-timeline--insert-body (concat "$ " (or (alist-get 'command data) "")) 'bb-agent-detail)
       (let* ((output (string-trim-right (or (bb-agent-item-output item) "")))
              (lines (split-string output "\n"))
              (cut (> (length lines) bb-agent-timeline-output-lines)))
         (unless (string-empty-p output)
           (bb-agent-timeline--insert-body
            (string-join (if cut (last lines bb-agent-timeline-output-lines) lines) "\n")
            'bb-agent-detail)
           (when cut
             (bb-agent-timeline--insert-body
              (format "(%d earlier lines not shown)" (- (length lines) bb-agent-timeline-output-lines))
              'shadow))))
       (when-let* ((code (alist-get 'exitCode data)))
         (bb-agent-timeline--insert-body (format "exit code %s" code)
                                         (if (and (numberp code) (/= code 0)) 'bb-agent-failed 'shadow))))
      ('fileChange
       (dolist (change (alist-get 'changes data))
         (bb-agent-timeline--insert-body (or (alist-get 'path change) "") 'bold)
         (let ((diff (alist-get 'diff change)))
           (when diff
             (let ((start (point)))
               (bb-agent-timeline--insert-body diff 'bb-agent-detail)
               (bb-agent-timeline--fontify-diff start (point))))))
       (when-let* ((error (alist-get 'error data)))
         (bb-agent-timeline--insert-body (format "%s" error) 'bb-agent-failed)))
      ('toolCall
       (bb-agent-timeline--insert-body (format "tool: %s%s" (alist-get 'tool data)
                                               (if (alist-get 'server data)
                                                   (format " (%s)" (alist-get 'server data)) ""))
                                       'bold)
       (when-let* ((arguments (alist-get 'arguments data)))
         (bb-agent-timeline--insert-body (bb-agent-timeline--json arguments) 'bb-agent-detail))
       (when-let* ((result (alist-get 'result data)))
         (bb-agent-timeline--insert-body (if (stringp result) result (bb-agent-timeline--json result))
                                         'bb-agent-detail)))
      ('webFetch (when-let* ((text (alist-get 'resultText data)))
                   (bb-agent-timeline--insert-body text 'bb-agent-detail)))
      ('delegation (when-let* ((summary (alist-get 'summary data)))
                     (bb-agent-timeline--insert-body summary 'default)))
      ('backgroundTask (when-let* ((summary (alist-get 'summary data)))
                         (bb-agent-timeline--insert-body summary 'default)))
      ('warning (bb-agent-timeline--insert-body (or (alist-get 'summary data) "") 'shadow))
      (_ nil))))

(defun bb-agent-timeline--has-body-p (item)
  "Return non-nil when the work ITEM has details to open."
  (not (memq (bb-agent-item-kind item) '(fileRead webSearch search contextCompaction interaction))))

(defun bb-agent-timeline--json (value)
  "Return VALUE as indented JSON text."
  (condition-case nil
      (with-temp-buffer
        (insert (json-encode value))
        (json-pretty-print-buffer)
        (buffer-string))
    (error (format "%S" value))))

(defun bb-agent-timeline--fontify-diff (start end)
  "Color the diff lines between START and END."
  (save-excursion
    (goto-char start)
    (while (< (point) end)
      (let ((line (buffer-substring (line-beginning-position) (line-end-position))))
        (let ((text (string-trim-left line)))
          (cond ((string-prefix-p "@@" text)
                 (put-text-property (line-beginning-position) (line-end-position) 'face 'diff-hunk-header))
                ((or (string-prefix-p "+++" text) (string-prefix-p "---" text))
                 (put-text-property (line-beginning-position) (line-end-position) 'face 'diff-file-header))
                ((string-prefix-p "+" text)
                 (put-text-property (line-beginning-position) (line-end-position) 'face 'diff-added))
                ((string-prefix-p "-" text)
                 (put-text-property (line-beginning-position) (line-end-position) 'face 'diff-removed)))))
      (forward-line 1))))

(defun bb-agent-timeline--insert-work (item now)
  "Insert the work ITEM at NOW as a foldable line."
  (let* ((running (bb-agent-timeline--running-p item))
         (failed (bb-agent-timeline--failed-p item))
         (face (cond (failed 'bb-agent-failed) (running 'bb-agent-running) (t 'bb-agent-work)))
         (title (bb-agent-timeline--work-title item now))
         (key (bb-agent-item-id item))
         (start (point)))
    (if (bb-agent-timeline--has-body-p item)
        (when (bb-agent-timeline--insert-header key (and running (memq (bb-agent-item-kind item)
                                                                       '(commandExecution delegation)))
                                                face title)
          (bb-agent-timeline--work-body item))
      (insert "  " (propertize title 'face face) "\n"))
    (put-text-property start (point) 'bb-agent-anchor key)
    (put-text-property start (point) 'bb-agent-item key)))

(defconst bb-agent-timeline--system-message-verbs
  '(("ownership-assigned" . "assigned to you")
    ("ownership-removed" . "unassigned")
    ("child-needs-attention" . "needs attention")
    ("child-completed" . "finished")
    ("child-failed" . "failed")
    ("child-interrupted" . "was interrupted"))
  "The GUI's words for system messages about another thread.")

(defun bb-agent-timeline--system-message-title (data)
  "Return the GUI's title of the system message DATA."
  (let ((kind (alist-get 'systemMessageKind data))
        (subject (alist-get 'systemMessageSubject data)))
    (cond
     ((and (assoc kind bb-agent-timeline--system-message-verbs)
           (equal (alist-get 'kind subject) "thread"))
      (format "%s %s" (or (alist-get 'threadName subject) (alist-get 'threadId subject))
              (cdr (assoc kind bb-agent-timeline--system-message-verbs))))
     ((and (member kind '("ownership-batch" "child-outcome-batch"))
           (equal (alist-get 'kind subject) "thread-batch"))
      (if (equal kind "ownership-batch")
          (format "Ownership changed for %s threads" (alist-get 'count subject))
        (format "%s threads updated" (alist-get 'count subject))))
     ((and (equal kind "environment-directory-updated") (equal (alist-get 'kind subject) "directory"))
      (format "Continued in %s" (alist-get 'path subject)))
     (t "System Message"))))

(defun bb-agent-timeline--insert-system-message (item)
  "Insert the system message ITEM as the GUI's one-line row, its text folded."
  (let* ((data (bb-agent-item-data item))
         (key (bb-agent-item-id item))
         (text (string-trim (replace-regexp-in-string "\\`\\[bb system\\][ \t\n]*" ""
                                                      (or (bb-agent-item-text item) ""))))
         (start (point)))
    (when (bb-agent-timeline--insert-header key nil 'bb-agent-work
                                            (format "%s  %s" (bb-agent-timeline--system-message-title data)
                                                    (bb-agent-timeline--time (bb-agent-item-started-at item))))
      (bb-agent-timeline--insert-body text 'shadow 2))
    (put-text-property start (point) 'bb-agent-anchor key)
    (put-text-property start (point) 'bb-agent-item key)))

(defun bb-agent-timeline--insert-user (item)
  "Insert the user message ITEM."
  (let* ((data (bb-agent-item-data item))
         (initiator (alist-get 'initiator data))
         (key (bb-agent-item-id item))
         (raw (string-trim (or (bb-agent-item-text item) "")))
         (plan (string-prefix-p "/plan " raw))
         (text (if plan (substring raw (length "/plan ")) raw))
         (long (> (cl-count ?\n text) bb-agent-timeline-user-fold-lines))
         (start (point))
         (who (pcase initiator
                ((or "user" 'nil) "You")
                ("agent" "Agent")
                ("system" "System")
                (other other))))
    (insert "\n")
    (when (bb-agent-timeline--insert-header key (not long) 'bb-agent-user
                                            (format "%s  %s%s%s" who
                                                    (bb-agent-timeline--time (bb-agent-item-started-at item))
                                                    (if plan "  [plan]" "")
                                                    (if (equal (bb-agent-timeline--get data 'target 'kind) "steer")
                                                        "  (steer)" "")))
      (let ((body-start (point)))
        (bb-agent-timeline--insert-body text 'bb-agent-user-body 2)
        (add-face-text-property body-start (point) 'bb-agent-user-body t)))
    (put-text-property start (point) 'bb-agent-anchor key)
    (put-text-property start (point) 'bb-agent-item key)
    (put-text-property start (point) 'bb-agent-user-message key)))

(defun bb-agent-timeline--insert-message (item)
  "Insert the assistant message ITEM."
  (let ((start (point)))
    (insert "\n" (bb-agent-timeline--markdown (string-trim (or (bb-agent-item-text item) ""))) "\n")
    (put-text-property start (point) 'bb-agent-anchor (bb-agent-item-id item))
    (put-text-property start (point) 'bb-agent-item (bb-agent-item-id item))))

(defun bb-agent-timeline--interaction-title (interaction)
  "Return a one-line description of the INTERACTION alist."
  (let* ((payload (alist-get 'payload interaction))
         (subject (alist-get 'subject payload)))
    (pcase (alist-get 'kind payload)
      ("approval"
       (pcase (alist-get 'kind subject)
         ("command" (format "Run %s" (alist-get 'command subject)))
         ("file_change" "Edit files")
         ("permission_grant" (format "Grant permissions%s"
                                     (if (alist-get 'toolName subject)
                                         (format " to %s" (alist-get 'toolName subject)) "")))
         ("plan" "Approve the plan")
         ("tool_use" (format "Use %s" (alist-get 'tool subject)))
         (kind (format "Approve %s" kind))))
      ("user_question"
       (string-join (mapcar (lambda (question) (alist-get 'prompt question))
                            (alist-get 'questions payload))
                    " / "))
      ("plugin" (format "%s" (or (alist-get 'title payload) "Plugin request")))
      (kind (format "%s" kind)))))

(defun bb-agent-timeline--resolution-text (interaction)
  "Return how INTERACTION was resolved."
  (let ((resolution (alist-get 'resolution interaction))
        (plan (equal (bb-agent-timeline--get interaction 'payload 'subject 'kind) "plan")))
    (pcase (alist-get 'decision resolution)
      ((and "deny" (guard plan)) "kept planning")
      ("allow_once" "approved")
      ("allow_for_session" "approved for this session")
      ("deny" "denied")
      (_ (if (equal (alist-get 'kind resolution) "user_answer") "answered"
           (or (alist-get 'status interaction) ""))))))

(defun bb-agent-timeline--answer-labels (interaction)
  "Return the labels the user chose or wrote in the answered INTERACTION."
  (let ((answers (bb-agent-timeline--get interaction 'resolution 'answers))
        (labels nil))
    (dolist (question (bb-agent-timeline--get interaction 'payload 'questions))
      (let ((answer (alist-get (intern (alist-get 'id question)) answers)))
        (dolist (value (alist-get 'selected answer))
          (push (or (alist-get 'label (seq-find (lambda (option) (equal (alist-get 'value option) value))
                                                (alist-get 'options question)))
                    value)
                labels))
        (when-let* ((text (alist-get 'text answer)))
          (push text labels))))
    (string-join (nreverse labels) ", ")))

(defun bb-agent-timeline--insert-interaction (item)
  "Insert the interaction ITEM as a line, or as a card while it is pending."
  (let* ((interaction (bb-agent-item-data item))
         (payload (alist-get 'payload interaction))
         (pending (equal (bb-agent-item-status item) "pending"))
         (title (bb-agent-timeline--interaction-title interaction))
         (start (point)))
    (if (not pending)
        (insert "  " (propertize (if (equal (alist-get 'kind payload) "user_question")
                                     (format "Answered %s%s"
                                             (truncate-string-to-width (car (split-string title "\n")) 90 nil nil "…")
                                             (let ((answers (bb-agent-timeline--answer-labels interaction)))
                                               (if answers (format " — %s" answers) "")))
                                   (format "%s: %s" (bb-agent-timeline--capitalize-first (bb-agent-timeline--resolution-text interaction))
                                           (car (split-string title "\n"))))
                                 'face 'bb-agent-work)
                "\n")
      (insert "\n" (propertize (if (equal (alist-get 'kind payload) "user_question")
                                   "  ? Question" "  ! Approval needed")
                               'face 'bb-agent-attention)
              "\n")
      (bb-agent-timeline--insert-body title 'bold)
      (when-let* ((reason (alist-get 'reason payload)))
        (bb-agent-timeline--insert-body reason 'shadow))
      (when-let* ((plan (bb-agent-timeline--get payload 'subject 'plan)))
        (bb-agent-timeline--insert-body (bb-agent-timeline--markdown plan) 'default))
      (dolist (question (alist-get 'questions payload))
        (let ((index 0))
          (dolist (option (alist-get 'options question))
            (cl-incf index)
            (bb-agent-timeline--insert-body (format "%d. %s%s" index (alist-get 'label option)
                                                    (if (alist-get 'description option)
                                                        (format " — %s" (alist-get 'description option)) ""))
                                            'default))))
      (insert "    ")
      (dolist (action (bb-agent-timeline--interaction-actions interaction))
        (insert-text-button (format "[%s]" (car action))
                            'action (let ((args (cdr action)))
                                      (lambda (_) (when bb-agent-timeline-action-function
                                                    (apply bb-agent-timeline-action-function args))))
                            'follow-link t)
        (insert " "))
      (insert "\n"))
    (put-text-property start (point) 'bb-agent-anchor (bb-agent-item-id item))
    (put-text-property start (point) 'bb-agent-item (bb-agent-item-id item))
    (when pending
      (put-text-property start (point) 'bb-agent-interaction (alist-get 'id interaction)))))

(defun bb-agent-timeline--interaction-actions (interaction)
  "Return the buttons of the pending INTERACTION as (LABEL ACTION ARGS...)."
  (let* ((payload (alist-get 'payload interaction))
         (id (alist-get 'id interaction))
         (decisions (or (alist-get 'availableDecisions payload)
                        (if (equal (bb-agent-timeline--get payload 'subject 'kind) "plan")
                            '("allow_once" "deny")
                          '("allow_once" "allow_for_session" "deny")))))
    (pcase (alist-get 'kind payload)
      ("approval"
       (let ((plan (equal (bb-agent-timeline--get payload 'subject 'kind) "plan")))
         (delq nil
               (list (when (member "allow_once" decisions)
                       (list (if plan "Approve plan" "Allow once") 'resolve id "allow_once"))
                     (when (member "allow_for_session" decisions)
                       (list "Allow for session" 'resolve id "allow_for_session"))
                     (when (member "deny" decisions)
                       (list (if plan "Keep planning" "Deny") 'resolve id "deny"))))))
      ("user_question" (list (list "Answer" 'answer id)))
      (_ nil))))

(defun bb-agent-timeline--insert-provisioning (item)
  "Insert the workspace provisioning ITEM."
  (let* ((data (bb-agent-item-data item))
         (done (not (equal (alist-get 'status data) "active")))
         (key (bb-agent-item-id item))
         (start (point)))
    (when (bb-agent-timeline--insert-header
           key (not done) 'bb-agent-work
           (if done
               (format "Provisioned thread %s"
                       (bb-agent-timeline--format-duration (bb-agent-timeline--duration item)))
             "Provisioning thread…"))
      (bb-agent-timeline--insert-body
       (mapconcat (lambda (entry) (or (alist-get 'text entry) "")) (alist-get 'entries data) "\n")
       'bb-agent-detail))
    (put-text-property start (point) 'bb-agent-anchor key)
    (put-text-property start (point) 'bb-agent-item key)))

(defconst bb-agent-timeline--error-titles
  '(("active-turn-not-steerable" . "Turn is not steerable")
    ("bad-request" . "Provider rejected request")
    ("billing" . "Provider billing issue")
    ("budget-exceeded" . "Provider budget exceeded")
    ("connection-failed" . "Provider connection failed")
    ("context-window-exceeded" . "Context window exceeded")
    ("internal" . "Provider internal error")
    ("max-output-tokens" . "Provider output token limit reached")
    ("max-turns" . "Maximum turns reached")
    ("overloaded" . "Provider overloaded")
    ("policy" . "Provider policy blocked request")
    ("rate-limit" . "Provider rate limit reached")
    ("sandbox" . "Provider sandbox error")
    ("stream-disconnected" . "Provider stream disconnected")
    ("structured-output-retries" . "Structured output retries exhausted")
    ("thread-rollback-failed" . "Thread rollback failed")
    ("too-many-failed-attempts" . "Provider failed after too many attempts")
    ("unauthorized" . "Provider authorization failed"))
  "The GUI's titles of provider errors by category.")

(defun bb-agent-timeline--operation-title (data)
  "Return the GUI's title of the thread operation DATA."
  (let ((operation (or (alist-get 'operation data) ""))
        (status (or (alist-get 'status data) "")))
    (cond ((and (equal operation "context_clear") (equal status "completed")) "Context cleared")
          ((equal operation "workspace_folders_missing") "Folders missing on this machine")
          (t (format "%s %s" (bb-agent-timeline--capitalize-first
                              (replace-regexp-in-string "_" " " operation))
                     status)))))

(defun bb-agent-timeline--insert-line (item)
  "Insert the one-line ITEM: errors, interruptions, context and turn ends."
  (let* ((data (bb-agent-item-data item))
         (start (point)))
    (pcase (bb-agent-item-kind item)
      ('error
       (let* ((category (bb-agent-timeline--get data 'errorInfo 'category))
              (title (or (cdr (assoc category bb-agent-timeline--error-titles))
                         (alist-get 'message data) "Error")))
         (insert "\n  " (propertize title 'face 'bb-agent-work) "  "
                 (propertize "error" 'face 'bb-agent-failed) "\n")
         (when-let* ((detail (alist-get 'detail data)))
           (bb-agent-timeline--insert-body detail 'default))))
      ('warning
       (let* ((category (alist-get 'category data))
              (summary (string-trim (or (alist-get 'summary data) "")))
              (title (pcase category
                       ("deprecation" "Deprecation notice")
                       ("config" "Configuration warning")
                       (_ (if (string-empty-p summary) "Warning" summary))))
              (detail (string-join (delq nil (list (and (member category '("deprecation" "config"))
                                                        (not (string-empty-p summary))
                                                        summary)
                                                   (alist-get 'details data)))
                                   "\n")))
         (insert "\n  " (propertize title 'face 'bb-agent-work) "\n")
         (unless (string-empty-p detail)
           (bb-agent-timeline--insert-body detail 'shadow))))
      ('interrupted
       (insert "  " (propertize (format "Interrupted (%s)" (or (alist-get 'reason data) "")) 'face 'bb-agent-failed) "\n"))
      ('operation
       (let ((title (bb-agent-timeline--operation-title data))
             (detail (string-trim (or (alist-get 'message data) ""))))
         (unless (save-excursion (forward-line -1) (looking-at-p "^$"))
           (insert "\n"))
         (insert "  " (propertize title 'face 'bb-agent-work) "\n")
         (unless (or (string-empty-p detail) (equal detail title))
           (insert "    " (propertize detail 'face 'shadow) "\n"))))
      ('context
       (insert "  " (propertize (if (equal (alist-get 'type data) "thread/compacted")
                                    "Compacted context" "Context cleared")
                                'face 'bb-agent-work)
               "\n"))
      ('turn nil))
    (put-text-property start (point) 'bb-agent-anchor (bb-agent-item-id item))
    (put-text-property start (point) 'bb-agent-item (bb-agent-item-id item))))

(defun bb-agent-timeline--insert-group (items now open-default)
  "Insert the work ITEMS at NOW, folded under one summary line.
OPEN-DEFAULT says whether the group starts open."
  (let* ((key (format "group:%s" (bb-agent-item-id (car items))))
         (start (point)))
    (when (bb-agent-timeline--insert-header
           key open-default
           (if (cl-some #'bb-agent-timeline--running-p items) 'bb-agent-running 'bb-agent-work)
           (if (cl-some #'bb-agent-timeline--running-p items)
               (bb-agent-timeline--active-summary (bb-agent-timeline-summary items))
             (bb-agent-timeline-summary items)))
      (dolist (item items)
        (let ((item-start (point)))
          (insert "  ")
          (bb-agent-timeline--insert-work item now)
          (put-text-property item-start (point) 'bb-agent-anchor (bb-agent-item-id item)))))
    (put-text-property start (+ start 2) 'bb-agent-anchor key)))

(defun bb-agent-timeline--boundary-p (item)
  "Return non-nil when ITEM ends a step of work, as a message does in the GUI."
  (memq (bb-agent-item-kind item) '(agentMessage user)))

(defun bb-agent-timeline--close-step (run)
  "Return the segments of the work RUN that a message ends, as the GUI draws it.
Thoughts alone stay separate rows; one item stays single; more fold
under one summary."
  (cond ((null run) nil)
        ((cl-every (lambda (item) (eq (bb-agent-item-kind item) 'reasoning)) run)
         (mapcar (lambda (item) (cons 'single item)) run))
        ((null (cdr run)) (list (cons 'work run)))
        (t (list (cons 'work run)))))

(defun bb-agent-timeline--bundles (run live)
  "Return the segments of the work RUN that no message ends, as the GUI draws it.
Work of one kind in a row folds together; thoughts join the work before
them.  With LIVE, the folds stay open."
  (let ((groups nil) (leading nil))
    (dolist (item run)
      (if (eq (bb-agent-item-kind item) 'reasoning)
          (if groups
              (setcdr (car groups) (append (cdr (car groups)) (list item)))
            (setq leading (append leading (list item))))
        (let ((concept (or (bb-agent-timeline--category item) (bb-agent-item-kind item))))
          (if (and groups (eq (car (car groups)) concept))
              (setcdr (car groups) (append (cdr (car groups)) (list item)))
            (push (cons concept (append leading (list item))) groups)
            (setq leading nil)))))
    (append (mapcar (lambda (item) (cons 'single item)) leading)
            (mapcar (lambda (group) (cons (if live 'live 'work) (cdr group)))
                    (nreverse groups)))))

(defun bb-agent-timeline--segments (items running)
  "Split ITEMS into drawing segments, as the GUI groups its rows.
Each segment is (single . ITEM), (work . ITEMS) for folded work, or
\(live . ITEMS) for the work of the turn in progress when RUNNING."
  (let ((segments nil) (run nil))
    (dolist (item items)
      (cond ((bb-agent-timeline--hidden-p item))
            ((bb-agent-timeline--work-p item) (push item run))
            (t (setq segments (append (reverse (if (bb-agent-timeline--boundary-p item)
                                                   (bb-agent-timeline--close-step (nreverse run))
                                                 (bb-agent-timeline--bundles (nreverse run) nil)))
                                      segments))
               (setq run nil)
               (push (cons 'single item) segments))))
    (setq segments (append (reverse (if running
                                        (bb-agent-timeline--bundles (nreverse run) t)
                                      (bb-agent-timeline--close-step (nreverse run))))
                           segments))
    (nreverse segments)))

(defvar-local bb-agent-timeline-unread-cutoff nil
  "Epoch milliseconds the user last read the thread at, when news came after it.
The timeline draws the GUI's NEW line before what came after it.")

(defun bb-agent-timeline--segment-start (segment)
  "Return the first item of SEGMENT."
  (if (eq (car segment) 'single) (cdr segment) (cadr segment)))

(defun bb-agent-timeline--unread-index (segments cutoff running)
  "Return the index in SEGMENTS before which the NEW line goes, or nil.
The GUI's rule: among the rows after CUTOFF that the user did not write,
the first row to resume reading at.  In a settled turn, the work before
the turn's last reply is skipped; other system rows count only when they
are errors.  RUNNING says whether the last turn still runs."
  (when (and cutoff segments)
    (let* ((starts (mapcar #'bb-agent-timeline--segment-start segments))
           (last-turn (bb-agent-item-turn (car (last starts))))
           (replies (make-hash-table :test #'equal))
           (index 0))
      (dolist (item starts)
        (when (and (bb-agent-item-turn item)
                   (not (and running (equal (bb-agent-item-turn item) last-turn)))
                   (memq (bb-agent-item-kind item) '(agentMessage error)))
          (puthash (bb-agent-item-turn item) index replies))
        (setq index (1+ index)))
      (setq index 0)
      (catch 'found
        (dolist (item starts)
          (let ((kind (bb-agent-item-kind item))
                (data (bb-agent-item-data item)))
            (when (and (numberp (bb-agent-item-started-at item))
                       (> (bb-agent-item-started-at item) cutoff)
                       (not (and (eq kind 'user) (member (alist-get 'initiator data) '("user" nil))))
                       (cond
                        ((memq kind '(operation context interrupted turn provisioning warning)) nil)
                        ((eq kind 'error) t)
                        (t (let ((reply (and (bb-agent-item-turn item)
                                             (gethash (bb-agent-item-turn item) replies))))
                             (or (null reply) (>= index reply)
                                 (and (eq kind 'user)
                                      (not (equal (bb-agent-timeline--get data 'target 'kind) "steer"))))))))
              (throw 'found index)))
          (setq index (1+ index)))
        nil))))

(defun bb-agent-timeline--insert-unread ()
  "Insert the GUI's NEW line, which marks where unread news starts."
  (insert "\n" (propertize (concat "  NEW " (make-string 40 ?─)) 'face 'bb-agent-attention
                            'bb-agent-anchor 'unread)
          "\n"))

(defvar-local bb-agent-timeline-completed-turns 'flat
  "How the timeline draws a finished turn, as the GUI's provider setting.
`flat' keeps every row; `collapse' folds the turn's work into one
Worked for row and keeps its final answer visible.")

(defun bb-agent-timeline--turn-fold (turn group start completed)
  "Return the item that folds the GROUP of TURN's items, from START to COMPLETED."
  (bb-agent-item--create :id (format "turnfold:%s:%s" turn (bb-agent-item-id (car group)))
                         :kind 'turnfold :status "completed" :turn turn
                         :started-at start :completed-at completed
                         :data (list (cons 'items group))))

(defun bb-agent-timeline--collapse (items timeline)
  "Return ITEMS with the work of TIMELINE's finished turns folded, as the GUI does.
The last reply or error of a turn stays visible, with what follows it,
and so does a reply that another reply follows; the work between them
folds into one Worked for row."
  (let ((folds (make-hash-table :test #'eq)) (members (make-hash-table :test #'eq)))
    (dolist (turn-item (seq-filter (lambda (item) (and (eq (bb-agent-item-kind item) 'turn)
                                                        (bb-agent-item-completed-at item)))
                                   items))
      (let* ((turn (bb-agent-item-turn turn-item))
             (first-seq (gethash turn (bb-agent-timeline-turn-seqs timeline)))
             (last-seq (bb-agent-item-seq turn-item))
             (turn-items (seq-filter (lambda (item)
                                       (and (not (memq (bb-agent-item-kind item) '(turn provisioning)))
                                            (not (bb-agent-timeline--hidden-p item))
                                            (if (and (numberp first-seq) (numberp last-seq)
                                                     (numberp (bb-agent-item-created-seq item)))
                                                (<= first-seq (bb-agent-item-created-seq item) last-seq)
                                              (and (equal (bb-agent-item-turn item) turn)
                                                   (not (eq (bb-agent-item-kind item) 'user))))))
                                     items))
             (terminal (car (last (seq-filter (lambda (item) (memq (bb-agent-item-kind item) '(agentMessage error)))
                                              turn-items))))
             (summary (if terminal (seq-take-while (lambda (item) (not (eq item terminal))) turn-items) turn-items))
             (groups nil) (group nil))
        (cl-loop for (item next) on summary
                 for following = (or next terminal)
                 do (if (or (eq (bb-agent-item-kind item) 'user)
                            (and (eq (bb-agent-item-kind item) 'agentMessage)
                                 following
                                 (eq (bb-agent-item-kind following) 'agentMessage)))
                        (progn (when group (push (nreverse group) groups)) (setq group nil))
                      (push item group)))
        (when group (push (nreverse group) groups))
        (setq groups (nreverse groups))
        (dolist (group groups)
          (let ((fold (if (cdr groups)
                          (bb-agent-timeline--turn-fold
                           turn group (bb-agent-item-started-at (car group))
                           (apply #'max (mapcar (lambda (item) (or (bb-agent-item-completed-at item)
                                                                   (bb-agent-item-started-at item) 0))
                                                group)))
                        (bb-agent-timeline--turn-fold
                         turn group (gethash turn (bb-agent-timeline-turn-starts timeline))
                         (bb-agent-item-completed-at turn-item)))))
            (puthash (car group) fold folds)
            (dolist (item group) (puthash item t members))))))
    (let ((result nil))
      (dolist (item items (nreverse result))
        (cond ((gethash item folds) (push (gethash item folds) result))
              ((gethash item members))
              (t (push item result)))))))

(defun bb-agent-timeline--drop-repeated-warnings (items)
  "Return ITEMS without a warning whose text an earlier warning already showed.
The GUI shows such a repeated provider warning once."
  (let ((seen nil))
    (seq-remove (lambda (item)
                  (when (eq (bb-agent-item-kind item) 'warning)
                    (let ((text (string-trim (or (alist-get 'summary (bb-agent-item-data item)) ""))))
                      (prog1 (member text seen)
                        (push text seen)))))
                items)))

(defun bb-agent-timeline--insert-turn-fold (item now)
  "Insert the turn fold ITEM at NOW: a Worked for row over the turn's work."
  (let ((key (bb-agent-item-id item))
        (start (point)))
    (when (bb-agent-timeline--insert-header
           key nil 'bb-agent-work
           (format "Worked for %s" (bb-agent-timeline--format-duration (bb-agent-timeline--duration item))))
      (let ((body (point)))
        (bb-agent-timeline--insert-segments
         (bb-agent-timeline--segments (alist-get 'items (bb-agent-item-data item)) nil)
         now nil)
        (indent-rigidly body (point) 2)))
    (put-text-property start (+ start 2) 'bb-agent-anchor key)))

(defun bb-agent-timeline--insert-segments (segments now unread)
  "Insert SEGMENTS at NOW, with the NEW line before the segment at index UNREAD."
  (let ((index 0))
    (dolist (segment segments)
      (when (eql index unread)
        (bb-agent-timeline--insert-unread))
      (setq index (1+ index))
      (pcase (car segment)
        ('single
         (let ((item (cdr segment)))
           (pcase (if (bb-agent-timeline--work-p item) 'work (bb-agent-item-kind item))
             ('work (bb-agent-timeline--insert-work item now))
             ('user (if (equal (alist-get 'initiator (bb-agent-item-data item)) "system")
                        (bb-agent-timeline--insert-system-message item)
                      (bb-agent-timeline--insert-user item)))
             ('agentMessage (bb-agent-timeline--insert-message item))
             ('interaction (bb-agent-timeline--insert-interaction item))
             ('provisioning (bb-agent-timeline--insert-provisioning item))
             ('turnfold (bb-agent-timeline--insert-turn-fold item now))
             (_ (bb-agent-timeline--insert-line item)))))
        ('work
         (let ((items (cdr segment)))
           (if (cdr items)
               (bb-agent-timeline--insert-group items now nil)
             (bb-agent-timeline--insert-work (car items) now))))
        ('live
         (let ((items (cdr segment)))
           (if (cdr items)
               (bb-agent-timeline--insert-group items now t)
             (bb-agent-timeline--insert-work (car items) now))))))))

(defun bb-agent-timeline-insert (timeline &optional now)
  "Insert TIMELINE into the current buffer at point, drawing it at NOW.
NOW is the current time in epoch milliseconds, for the elapsed time of
the work in progress."
  (let* ((now (or now (* 1000 (float-time))))
         (running (bb-agent-timeline-running-p timeline))
         (items (bb-agent-timeline--drop-repeated-warnings (bb-agent-timeline-item-list timeline)))
         (items (if (eq bb-agent-timeline-completed-turns 'collapse)
                    (bb-agent-timeline--collapse items timeline)
                  items))
         (segments (bb-agent-timeline--segments items running)))
    (bb-agent-timeline--insert-segments
     segments now (bb-agent-timeline--unread-index segments bb-agent-timeline-unread-cutoff running))
    (when running
      (insert "\n" (propertize "  Working…" 'face 'bb-agent-running 'bb-agent-anchor 'working) "\n"))))

(provide 'bb-agent-timeline)

;;; bb-agent-timeline.el ends here
