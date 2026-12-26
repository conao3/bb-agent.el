;;; bb-agent-tests.el --- Test definitions for bb-agent  -*- lexical-binding: t; -*-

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

;; Test definitions for `bb-agent'.  The timeline tests feed made-up
;; events; the integration tests run bb-agent against test/fake-bb and
;; test/fake-bb-events, which return canned output and record how they
;; were called.


;;; Code:

(require 'cort)
(require 'bb-agent)

(set-time-zone-rule t)

(defconst bb-agent-tests--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory of this file.")


;;; Made-up events

(defun bb-agent-tests--event (seq type data &optional turn)
  "Return an event SEQ of TYPE with DATA in TURN."
  `((seq . ,seq) (type . ,type) (createdAt . ,(* seq 1000))
    (scope . ,(if turn `((kind . "turn") (turnId . ,turn)) '((kind . "thread"))))
    (data . ,data)))

(defun bb-agent-tests--events ()
  "Return the events of a made-up turn: a thought, two commands, an edit and a reply."
  (list
   (bb-agent-tests--event 1 "client/turn/requested"
                          '((requestId . "creq_1") (initiator . "user")
                            (input . (((type . "text") (text . "Fix the build"))))))
   (bb-agent-tests--event 2 "system/thread-provisioning"
                          '((provisioningId . "tpv_1") (status . "completed")
                            (entries . (((text . "Using workspace: /work"))))))
   (bb-agent-tests--event 3 "turn/started" nil "t1")
   (bb-agent-tests--event 4 "item/started" '((item . ((type . "reasoning") (id . "i1")))) "t1")
   (bb-agent-tests--event 5 "item/reasoning/textDelta" '((itemId . "i1") (delta . "Look at ")) "t1")
   (bb-agent-tests--event 6 "item/reasoning/textDelta" '((itemId . "i1") (delta . "the log.")) "t1")
   (bb-agent-tests--event 7 "item/completed" '((item . ((type . "reasoning") (id . "i1")
                                                        (summary . []) (content . ("Look at the log.")))))
                          "t1")
   (bb-agent-tests--event 8 "item/started" '((item . ((type . "commandExecution") (id . "i2")
                                                      (command . "make test")))) "t1")
   (bb-agent-tests--event 9 "item/commandExecution/outputDelta" '((itemId . "i2") (delta . "FAIL\n")) "t1")
   (bb-agent-tests--event 10 "item/completed" '((item . ((type . "commandExecution") (id . "i2")
                                                         (command . "make test") (status . "failed")
                                                         (exitCode . 2) (aggregatedOutput . "FAIL\n"))))
                          "t1")
   (bb-agent-tests--event 11 "item/completed"
                          '((item . ((type . "fileChange") (id . "i3") (status . "completed")
                                     (changes . (((path . "/work/Makefile") (kind . "update")
                                                  (diff . "--- a\n+++ b\n@@ -1 +1 @@\n-old\n+new\n")))))))
                          "t1")
   (bb-agent-tests--event 12 "item/started" '((item . ((type . "agentMessage") (id . "i4")))) "t1")
   (bb-agent-tests--event 13 "item/agentMessage/delta" '((itemId . "i4") (delta . "Fixed the ")) "t1")
   (bb-agent-tests--event 14 "item/agentMessage/delta" '((itemId . "i4") (delta . "Makefile.")) "t1")
   (bb-agent-tests--event 15 "item/completed" '((item . ((type . "agentMessage") (id . "i4")
                                                         (text . "Fixed the Makefile.")))) "t1")
   (bb-agent-tests--event 16 "turn/completed" '((status . "completed")) "t1")))

(defun bb-agent-tests--approval-event (seq status)
  "Return a command approval event SEQ in STATUS."
  (bb-agent-tests--event seq "system/interaction/lifecycle"
                         `((interaction . ((id . "pint_1") (status . ,status)
                                           (payload . ((kind . "approval")
                                                       (subject . ((kind . "command") (command . "curl -sI https://example.test")))
                                                       (reason . "Fetch headers")
                                                       (availableDecisions . ("allow_once" "allow_for_session" "deny"))))
                                           (resolution . ,(if (equal status "resolved") '((decision . "allow_for_session")) nil)))))
                         "t2"))

(defun bb-agent-tests--render (events &optional opened)
  "Return the text that EVENTS draw, with the fold keys OPENED open."
  (let ((timeline (bb-agent-timeline-create)))
    (dolist (event events) (bb-agent-timeline-apply timeline event))
    (with-temp-buffer
      (dolist (key opened) (puthash key 'open (bb-agent-timeline--folds)))
      (let ((bb-agent-timeline-fontify-markdown nil))
        (bb-agent-timeline-insert timeline 0))
      (buffer-substring-no-properties (point-min) (point-max)))))

(defun bb-agent-tests--render-each (events)
  "Return the text after applying EVENTS one at a time, drawing after each."
  (let ((timeline (bb-agent-timeline-create)) text)
    (dolist (event events)
      (bb-agent-timeline-apply timeline event)
      (setq text (with-temp-buffer
                   (let ((bb-agent-timeline-fontify-markdown nil))
                     (bb-agent-timeline-insert timeline 0))
                   (buffer-substring-no-properties (point-min) (point-max)))))
    text))


;;; Timeline

(cort-deftest bb-agent/timeline-summary-folds-finished-work
  '((:equal (bb-agent-tests--render (bb-agent-tests--events))
            "\n▾ You  00:00\n  Fix the build\n▸ Provisioned thread 0s\n▸ Ran 1 command, edited 1 file  1 error\n\nFixed the Makefile.\n")))

(defun bb-agent-tests--work-item (kind &rest data)
  "Return a finished work item of KIND with the alist DATA."
  (bb-agent-item--create :id (format "%s" kind) :kind kind :status "completed" :data data))

(cort-deftest bb-agent/timeline-summary-words
  '((:equal (bb-agent-timeline-summary
             (list (bb-agent-tests--work-item 'fileChange '(changes . (((path . "a") (kind . "add")))))
                   (bb-agent-tests--work-item 'fileChange '(changes . (((path . "b") (kind . "update")))))))
            "Edited 2 files")
    (:equal (bb-agent-timeline-summary
             (list (bb-agent-tests--work-item 'webSearch) (bb-agent-tests--work-item 'webFetch)
                   (bb-agent-tests--work-item 'fileRead '(path . "a"))))
            "Researched 1 search query, 1 web page, explored 1 file")
    (:equal (bb-agent-timeline-summary (list (bb-agent-tests--work-item 'reasoning)))
            "Worked")))

(cort-deftest bb-agent/timeline-group-opens-to-items
  '((:equal (bb-agent-tests--render (bb-agent-tests--events) '("group:i1" "i2"))
            "\n▾ You  00:00\n  Fix the build\n▸ Provisioned thread 0s\n▾ Ran 1 command, edited 1 file  1 error\n  ▸ Thought 3s\n  ▾ Ran make test  2s  exit 2  ✗\n    $ make test\n    FAIL\n    exit code 2\n  ▸ Edited /work/Makefile +1 −1\n\nFixed the Makefile.\n")))

(cort-deftest bb-agent/timeline-one-at-a-time-equals-batch
  '((:equal (bb-agent-tests--render-each (bb-agent-tests--events))
            (bb-agent-tests--render (bb-agent-tests--events)))
    (:equal (bb-agent-tests--render (append (bb-agent-tests--events) (bb-agent-tests--events)))
            (bb-agent-tests--render (bb-agent-tests--events)))))

(cort-deftest bb-agent/timeline-live-work-stays-open
  '((:equal (bb-agent-tests--render (seq-take (bb-agent-tests--events) 9))
            "\n▾ You  00:00\n  Fix the build\n▸ Provisioned thread 0s\n▾ Running 1 command\n  ▸ Thought 3s\n  ▾ Running make test  0s\n    $ make test\n    FAIL\n\n  Working…\n")))

(cort-deftest bb-agent/timeline-pending-approval-card
  '((:equal (bb-agent-tests--render (list (bb-agent-tests--approval-event 20 "pending")))
            "\n  ! Approval needed\n    Run curl -sI https://example.test\n    Fetch headers\n    [Allow once] [Allow for session] [Deny] \n")
    (:equal (bb-agent-tests--render (list (bb-agent-tests--approval-event 20 "pending")
                                          (bb-agent-tests--approval-event 21 "resolved")))
            "")))

(cort-deftest bb-agent/timeline-question-card
  '((:equal (bb-agent-tests--render
             (list (bb-agent-tests--event
                    30 "system/interaction/lifecycle"
                    '((interaction . ((id . "pint_2") (status . "pending")
                                      (payload . ((kind . "user_question")
                                                  (questions . (((id . "q1") (prompt . "Which color?") (multiSelect . nil)
                                                                 (allowFreeText . t)
                                                                 (options . (((value . "v1") (label . "Red"))
                                                                             ((value . "v2") (label . "Blue")))))))))))))))
            "\n  ? Question\n    Which color?\n    1. Red\n    2. Blue\n    [Answer] \n")))


(defun bb-agent-tests--answered-question ()
  "Return the events of a question answered with its second option."
  (let* ((options '(((value . "v1") (label . "Red")) ((value . "v2") (label . "Blue"))))
         (question `((id . "q1") (prompt . "Which color?") (options . ,options)))
         (payload `((kind . "user_question") (questions . (,question))))
         (resolution '((kind . "user_answer") (answers . ((q1 . ((selected . ("v2")))))))))
    (list (bb-agent-tests--event
           30 "system/interaction/lifecycle"
           `((interaction . ((id . "pint_2") (status . "resolved")
                             (payload . ,payload) (resolution . ,resolution))))))))

(defun bb-agent-tests--plan-message ()
  "Return the event of a message sent in Plan mode."
  (list (bb-agent-tests--event 1 "client/turn/requested"
                               '((requestId . "creq_1") (initiator . "user")
                                 (input . (((type . "text") (text . "/plan Make a plan"))))))))

(defun bb-agent-tests--message (seq id text)
  "Return the event SEQ of the user message ID with TEXT."
  (bb-agent-tests--event seq "client/turn/requested"
                         `((requestId . ,id) (initiator . "user")
                           (input . (((type . "text") (text . ,text)))))))

(defun bb-agent-tests--edited ()
  "Return the events of a thread whose second message was edited."
  (list (bb-agent-tests--message 1 "creq_1" "First")
        (bb-agent-tests--message 5 "creq_2" "Second")
        (bb-agent-tests--event 9 "system/operation"
                               '((operation . "edit_message") (status . "completed")
                                 (metadata . ((cutoffSequence . 5)))))
        (bb-agent-tests--message 10 "creq_3" "Second, edited")))

(cort-deftest bb-agent/timeline-edited-message
  '((:equal (bb-agent-tests--render (bb-agent-tests--edited))
            (bb-agent-tests--render (list (bb-agent-tests--message 1 "creq_1" "First")
                                          (bb-agent-tests--message 10 "creq_3" "Second, edited"))))
    (:equal (string-match-p "Second\n" (bb-agent-tests--render (bb-agent-tests--edited)))
            nil)
    (:equal (bb-agent-tests--render (list (bb-agent-tests--message 1 "creq_1" "First")
                                          (bb-agent-tests--event 2 "client/turn/requested"
                                                                 '((requestId . "creq_2") (source . "spawn")
                                                                   (input . ())))))
            (bb-agent-tests--render (list (bb-agent-tests--message 1 "creq_1" "First"))))))

(cort-deftest bb-agent/timeline-operations
  '((:equal (bb-agent-tests--render
             (list (bb-agent-tests--event
                    1 "system/operation"
                    '((operation . "context_clear") (status . "completed") (operationId . "evt_1")
                      (message . "New prompts won’t include messages above.")))))
            "  Context cleared\n    New prompts won’t include messages above.\n")
    (:equal (bb-agent-tests--render
             (list (bb-agent-tests--event
                    1 "system/operation"
                    '((operation . "branch_switch") (status . "failed") (operationId . "evt_2")
                      (message . "")))))
            "  Branch switch failed\n")))

(cort-deftest bb-agent/short-machine
  '((:equal (bb-agent--short-machine "lab-node-alpha" '("lab-node-alpha" "lab-node-beta")) "alpha")
    (:equal (bb-agent--short-machine "lab-node-alpha" '("lab-node-alpha")) "lab-node-alpha")
    (:equal (bb-agent--short-machine "alpha" '("alpha" "beta")) "alpha")))

(cort-deftest bb-agent/timeline-answered-question-and-plan
  '((:equal (bb-agent-tests--render (bb-agent-tests--answered-question))
            "  Answered Which color? — Blue\n")
    (:equal (bb-agent-tests--render (bb-agent-tests--plan-message))
            "\n▾ You  00:00  [plan]\n  Make a plan\n")))


;;; Error messages

(cort-deftest bb-agent/error-message
  '((:equal (bb-agent--error-message
             '(vow-process-failed ("bb" "thread" "spawn" "--json") exit 1
                                  "Error: required option --project\nList project IDs.\nUsage: bb thread spawn"))
            "bb thread spawn: required option --project")
    (:equal (bb-agent--error-message
             '(vow-process-failed ("bb" "thread" "retry" "thr_1") exit 1
                                  "Error: HTTP 409: Thread thr_1 has no failed turn to retry: it is idle.\n"))
            "bb thread retry: Thread thr_1 has no failed turn to retry: it is idle.")
    (:equal (bb-agent--error-message '(vow-process-failed ("bb" "thread" "stop") exit 1 "timed out\n"))
            "bb thread stop exited with 1: timed out")))


;;; Thread list status

(cort-deftest bb-agent/list-status-priority
  '((:eq (bb-agent-list--status '((hasPendingInteraction . t) (runtime . ((displayStatus . "active"))))) 'waiting)
    (:eq (bb-agent-list--status '((runtime . ((displayStatus . "active"))))) 'working)
    (:eq (bb-agent-list--status '((lastReadAt . 1) (latestAttentionAt . 2))) 'unread)
    (:eq (bb-agent-list--status '((lastReadAt . 3) (latestAttentionAt . 2))) 'idle)
    (:eq (bb-agent-list--status '((status . "error") (latestAttentionAt . 2))) 'unread-error)))


;;; Against the fake commands

(defun bb-agent-tests--wait (predicate)
  "Wait up to 10 seconds for PREDICATE to return non-nil and return its value."
  (let ((deadline (+ (float-time) 10)) value)
    (while (and (not (setq value (funcall predicate))) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    value))

(defun bb-agent-tests--file (dir name)
  "Return the contents of NAME in DIR, or nil when it does not exist."
  (let ((file (expand-file-name name dir)))
    (when (file-exists-p file)
      (with-temp-buffer (insert-file-contents file) (buffer-string)))))

(defun bb-agent-tests--calls (dir &optional events)
  "Return the recorded calls in DIR, of bb-events when EVENTS."
  (split-string (or (bb-agent-tests--file dir (if events "events-calls" "calls")) "") "\n" t))

(defun bb-agent-tests--write-events (dir events)
  "Write EVENTS for fake-bb-events as follow-events lines in DIR."
  (with-temp-file (expand-file-name "events.ndjson" dir)
    (dolist (event events)
      (insert (json-encode `((Type . "event") (Event . ,event))) "\n"))))

(defun bb-agent-tests--call (dir function)
  "Call FUNCTION with the fake commands that record into DIR."
  (let ((process-environment (cons (concat "BB_FAKE_DIR=" dir) process-environment))
        (bb-agent-cli-command (list (expand-file-name "fake-bb" bb-agent-tests--directory)))
        (bb-agent-events-command (list (expand-file-name "fake-bb-events" bb-agent-tests--directory)))
        (existing-processes (process-list))
        (existing-buffers (buffer-list))
        (bb-agent-list--events-process nil)
        (bb-agent-list--events-state 'stopped)
        (bb-agent-refresh-delay 0.01)
        (bb-agent--events-version-checked nil)
        (inhibit-message t))
    (clrhash bb-agent--cache)
    (unwind-protect
        (funcall function)
      (bb-agent-list-events-stop)
      (dolist (buffer (cl-set-difference (buffer-list) existing-buffers))
        (when (memq (buffer-local-value 'major-mode buffer)
                    '(bb-agent-thread-mode bb-agent-list-mode bb-agent-compose-mode))
          (kill-buffer buffer)))
      (dolist (process (cl-set-difference (process-list) existing-processes))
        (when (member (car (process-command process))
                      (list (car bb-agent-cli-command) (car bb-agent-events-command)))
          (delete-process process)))
      (clrhash bb-agent--cache))))

(defmacro bb-agent-tests--with-fake (dir &rest body)
  "Run BODY with the fake commands, binding DIR to their record directory."
  (declare (indent 1))
  `(let ((,dir (make-temp-file "bb-agent-tests-" t)))
     (unwind-protect
         (bb-agent-tests--call ,dir (lambda () ,@body))
       (delete-directory ,dir t))))

(defun bb-agent-tests--list ()
  "Open the thread list and return its threads in order and its follow state."
  (bb-agent-tests--with-fake dir
    (bb-agent)
    (let ((buffer (get-buffer bb-agent-list-buffer-name)))
      (bb-agent-tests--wait (lambda () (buffer-local-value 'bb-agent-list--threads buffer)))
      (bb-agent-tests--wait (lambda () (eq bb-agent-list--events-state 'live)))
      (with-current-buffer buffer
        (goto-char (point-min))
        (let (ids)
          (while (not (eobp))
            (when-let* ((id (get-text-property (point) 'bb-agent-thread))) (push id ids))
            (forward-line 1))
          (list (nreverse ids) bb-agent-list--events-state
                (and (string-match-p "? Newer thread" (buffer-string)) t)))))))

(defun bb-agent-tests--list-marked-pin ()
  "Mark both threads in the list, pin them, and return the pin calls."
  (bb-agent-tests--with-fake dir
    (bb-agent)
    (let ((buffer (get-buffer bb-agent-list-buffer-name)))
      (bb-agent-tests--wait (lambda () (buffer-local-value 'bb-agent-list--threads buffer)))
      (with-current-buffer buffer
        (goto-char (point-min))
        (bb-agent-list-mark)
        (bb-agent-list-mark)
        (let ((marked (length bb-agent-list--marked)))
          (bb-agent-list-toggle-pin)
          (bb-agent-tests--wait (lambda () (= 2 (seq-count (lambda (line) (string-prefix-p "thread pin" line))
                                                           (bb-agent-tests--calls dir)))))
          (list marked
                (sort (seq-filter (lambda (line) (string-prefix-p "thread pin" line)) (bb-agent-tests--calls dir))
                      #'string<)))))))

(defun bb-agent-tests--thread ()
  "Open a thread and return its text once the events arrived, and the calls."
  (bb-agent-tests--with-fake dir
    (bb-agent-tests--write-events dir (bb-agent-tests--events))
    (let ((buffer (bb-agent-thread-open "thr_1")))
      (bb-agent-tests--wait (lambda () (string-match-p "Fixed the Makefile"
                                                       (with-current-buffer buffer (buffer-string)))))
      (bb-agent-tests--wait (lambda () (buffer-local-value 'bb-agent-thread--meta buffer)))
      (list (and (string-match-p "Fixed the Makefile" (with-current-buffer buffer (buffer-string))) t)
            (with-current-buffer buffer (and (string-match-p "feature" (bb-agent-thread--header)) t))
            (seq-find (lambda (line) (string-prefix-p "threads" line)) (bb-agent-tests--calls dir t))
            (and (member "thread read thr_1" (bb-agent-tests--calls dir)) t)
            (and (bb-agent-compose--find "thr_1") t)))))

(defun bb-agent-tests--resolve (decision)
  "Answer a pending approval with DECISION and return the recorded call."
  (bb-agent-tests--with-fake dir
    (bb-agent-tests--write-events dir (list (bb-agent-tests--approval-event 1 "pending")))
    (let ((buffer (bb-agent-thread-open "thr_1")))
      (bb-agent-tests--wait (lambda () (with-current-buffer buffer
                                         (bb-agent-timeline-pending-interactions bb-agent-thread--timeline))))
      (with-current-buffer buffer
        (bb-agent-thread--timeline-action 'resolve "pint_1" decision))
      (bb-agent-tests--wait
       (lambda () (seq-find (lambda (line) (string-match-p "interactions\\|resolve" line))
                            (append (bb-agent-tests--calls dir) (bb-agent-tests--calls dir t))))))))

(defun bb-agent-tests--send (running steer)
  "Send a message to a thread that is RUNNING, with STEER, and return the call and text."
  (bb-agent-tests--with-fake dir
    (cl-letf (((symbol-function 'bb-agent-thread-running-p) (lambda (_) running)))
      (with-current-buffer (bb-agent-compose--buffer "thr_1")
        (insert "-n is not an option")
        (bb-agent-compose--set :model "claude-haiku-5-5")
        (bb-agent-compose--set :plan t)
        (bb-agent-compose-send steer)
        (bb-agent-tests--wait (lambda () (bb-agent-tests--file dir "message")))
        (bb-agent-tests--wait (lambda () (= (buffer-size) 0)))
        (list (seq-find (lambda (line) (string-prefix-p "thread tell" line)) (bb-agent-tests--calls dir))
              (bb-agent-tests--file dir "message")
              (string-trim (bb-agent-tests--file dir "message.mode"))
              (buffer-size))))))

(defun bb-agent-tests--spawn (environment)
  "Start a new thread in ENVIRONMENT and return the spawn call."
  (bb-agent-tests--with-fake dir
    (with-temp-file (expand-file-name "events.ndjson" dir))
    (with-current-buffer (get-buffer-create "*bb new thread*")
      (bb-agent-compose-mode)
      (bb-agent-compose--set :project "proj_1")
      (bb-agent-compose--set :machine "host-a")
      (bb-agent-compose--set :environment environment)
      (insert "write a test")
      (bb-agent-compose-send nil))
    (bb-agent-tests--wait (lambda () (bb-agent-thread-buffer "thr_new")))
    (list (replace-regexp-in-string "--prompt-file [^ ]+" "--prompt-file F"
                                    (seq-find (lambda (line) (string-prefix-p "thread spawn" line))
                                              (bb-agent-tests--calls dir)))
          (bb-agent-tests--file dir "prompt"))))

(defun bb-agent-tests--old-events ()
  "Return the error that an old bb-events gives."
  (bb-agent-tests--with-fake dir
    (with-temp-file (expand-file-name "events-version" dir) (insert "0.1.0\n"))
    (condition-case err (progn (bb-agent) 'opened)
      (user-error (error-message-string err)))))

(cort-deftest bb-agent/queue-card
  '((:equal (with-temp-buffer
              (bb-agent-thread--insert-queue
               '(((id . "qmsg_1") (content . (((type . "text") (text . "Reply done"))))
                  (waitingOn . ((kind . "plugin") (reason . "6 of 6 running on host h"))))))
              (buffer-substring-no-properties (point-min) (point-max)))
            "\n  Queued (1)\n    Reply done  — waiting: 6 of 6 running on host h\n    [Send now] [Steer now] [Delete] \n")
    (:equal (with-temp-buffer
              (bb-agent-thread--insert-queue
               '(((id . "qmsg_2") (content . (((type . "text") (text . "Later"))))
                  (sendAt . 5400000))))
              (buffer-substring-no-properties (point-min) (point-max)))
            "\n  Queued (1)\n    Later  (scheduled for 01:30)\n    [Send now] [Steer now] [Delete] \n")))

(cort-deftest bb-agent/compose-edit-and-cancel
  '((:equal (with-temp-buffer
              (bb-agent-compose-mode)
              (bb-agent-compose-edit "First line\nSecond line")
              (let ((editing (list (buffer-string) (bb-agent-compose--get :edit))))
                (bb-agent-compose-cancel-edit)
                (append editing (list (buffer-string) (bb-agent-compose--get :edit)))))
            '("First line\nSecond line" t "" nil))))

(cort-deftest bb-agent/compose-header-fits
  '((:equal (with-temp-buffer
              (bb-agent-compose-mode)
              (setq-local bb-agent-compose-thread-id "thr_x")
              (bb-agent-compose--set :model "claude-sonnet-5-5")
              (bb-agent-compose--set :model-name "Sonnet 5.5")
              (bb-agent-compose--set :reasoning "high")
              (bb-agent-compose--set :permission "accept-edits")
              (list (substring-no-properties (bb-agent-compose--header 200))
                    (substring-no-properties (bb-agent-compose--header 40))))
            '(" Message  ·  model: Sonnet 5.5 high  ·  Accept Edits  ·  C-c C-c send"
              " Sonnet 5.5 high · Accept Edits"))))

(cort-deftest bb-agent/background-card
  '((:equal (with-temp-buffer
              (setq-local bb-agent-thread--timeline (bb-agent-timeline-create))
              (dolist (event (list (bb-agent-tests--event
                                    5 "item/started"
                                    '((item . ((type . "backgroundTask") (id . "i3") (status . "pending")
                                               (taskStatus . "running") (taskType . "local_bash")
                                               (description . "Run sleep 300")))))))
                (bb-agent-timeline-apply bb-agent-thread--timeline event))
              (bb-agent-thread--insert-background (bb-agent-thread--background-tasks))
              (buffer-substring-no-properties (point-min) (point-max)))
            "\n  Background (1)\n    Run sleep 300  local_bash\n    [Stop]\n")
    (:equal (with-temp-buffer
              (setq-local bb-agent-thread--timeline (bb-agent-timeline-create))
              (bb-agent-timeline-apply bb-agent-thread--timeline
                                       (bb-agent-tests--event
                                        5 "item/started"
                                        '((item . ((type . "backgroundTask") (id . "i4") (taskStatus . "running")
                                                   (taskType . "local_workflow") (workflowName . "review")
                                                   (workflow . ((agents . (((state . "done")) ((state . "running")))))))))))
              (bb-agent-thread--insert-background (bb-agent-thread--background-tasks))
              (buffer-substring-no-properties (point-min) (point-max)))
            "\n  Background (1)\n    Workflow review  1/2 agents\n    [Stop]\n")
    (:equal (with-temp-buffer
              (setq-local bb-agent-thread--timeline (bb-agent-timeline-create))
              (dolist (event (list (bb-agent-tests--event
                                    5 "item/started"
                                    '((item . ((type . "backgroundTask") (id . "i3") (taskStatus . "running")))))
                                   (bb-agent-tests--event
                                    9 "item/backgroundTask/completed"
                                    '((item . ((type . "backgroundTask") (id . "i3") (taskStatus . "stopped")))))))
                (bb-agent-timeline-apply bb-agent-thread--timeline event))
              (bb-agent-thread--background-tasks))
            nil)))

(cort-deftest bb-agent/timeline-unread-line
  '((:equal (let ((bb-agent-timeline-unread-cutoff 2500))
              (bb-agent-tests--render (bb-agent-tests--events)))
            "\n▾ You  00:00\n  Fix the build\n▸ Provisioned thread 0s\n▸ Ran 1 command, edited 1 file  1 error\n\n  NEW ────────────────────────────────────────\n\nFixed the Makefile.\n")
    (:equal (let ((bb-agent-timeline-unread-cutoff 2500))
              (with-temp-buffer
                (bb-agent-timeline-insert (bb-agent-timeline-create))
                (buffer-string)))
            "")))

(cort-deftest bb-agent/pull-request-card
  '((:equal (with-temp-buffer
              (bb-agent-thread--insert-pull-request
               '((number . 7) (state . "open") (isDraft . t) (title . "Fix the build")
                 (checks . ((state . "passing") (totalCount . 3) (passedCount . 3)))
                 (review . ((state . "none")))))
              (buffer-substring-no-properties (point-min) (point-max)))
            "\n  PR #7 open (draft)  ·  checks 3/3 passing\n    Fix the build\n    [Open on GitHub] [Copy link] [Mark ready] [Merge] \n")
    (:equal (bb-agent-thread--pull-request-actions '((state . "merged")))
            '(open copy))))

(cort-deftest bb-agent/context-details
  '((:equal (bb-agent-thread--number 1234567) "1,234,567")
    (:equal (bb-agent-thread--context-snapshot
             '((usage . ((estimated . t) (modelContextWindow . 1000000) (usedTokens . 52972)))))
            '((usedTokens . 52972) (contextWindowTokens . 1000000) (estimated . t)))
    (:equal (with-temp-buffer
              (bb-agent-thread--insert-context
               '((usedTokens . 103843) (contextWindowTokens . 1000000) (autoCompactAtTokens . 967000)
                 (estimated . t)
                 (categories . (((label . "Skills") (kind . "used") (tokens . 6865)
                                 (entries . (((label . "dataviz") (tokens . 120)))))
                                ((label . "Free space") (kind . "free") (tokens . 863157))))))
              (buffer-substring-no-properties (point-min) (point-max)))
            "Context window 10% used\n  103,843 of 1,000,000 tokens, autocompact at 967,000 (estimated)\n\nSkills                                  6,865\n  dataviz                                 120\nFree space                            863,157  (free)\n")))

(cort-deftest bb-agent/todo-and-environment-cards
  '((:equal (with-temp-buffer
              (bb-agent-thread--insert-todos '(((step . "Read") (status . "completed"))
                                               ((step . "Fix") (status . "active"))
                                               ((step . "Test") (status . "pending"))))
              (buffer-substring-no-properties (point-min) (point-max)))
            "\n  Todos (1/3)\n    ✓ Read\n    ▸ Fix\n    · Test\n")
    (:equal (with-temp-buffer
              (setq-local bb-agent-thread--meta '((thread . ((canRestoreEnvironment . t)))
                                                  (environment . ((status . "destroyed")))))
              (bb-agent-thread--insert-environment-gone)
              (buffer-substring-no-properties (point-min) (point-max)))
            "\n  Environment unavailable\n    You can still view this thread's history.\n    [Restore workspace]\n")
    (:equal (with-temp-buffer
              (setq-local bb-agent-thread--meta '((environment . ((status . "ready")))))
              (bb-agent-thread--insert-environment-gone)
              (buffer-string))
            "")))

(cort-deftest bb-agent/list-marks
  '((:equal (bb-agent-tests--list-marked-pin) '(2 ("thread pin thr_1" "thread pin thr_2")))))

(cort-deftest bb-agent/usage-and-updates
  '((:equal (with-temp-buffer
              (bb-agent-list--insert-usage
               '((claude-code . ((status . "ok") (planLabel . "Max")
                                 (windows . (((label . "Weekly limit") (usedPercent . 55)
                                              (resetsAt . "2026-01-02T03:04:00.000Z"))))))
                 (acp-cursor . ((status . "expired")))))
              (buffer-substring-no-properties (point-min) (point-max)))
            "claude-code  Max\n  Weekly limit            55%  resets 2026-01-02 03:04\nacp-cursor  expired\n")
    (:equal (with-temp-buffer
              (bb-agent-list--insert-updates
               '((app . ((currentVersion . "1.0.0") (latestVersion . "1.1.0") (updateAvailable . t)))
                 (machines . (((host . ((name . "host-a")))
                               (providerStatus . ((codex . ((displayName . "Codex") (installed . t)
                                                            (currentVersion . "0.1") (latestVersion . "0.2")
                                                            (needsUpdate . t))))))))))
              (buffer-substring-no-properties (point-min) (point-max)))
            "bb  1.0.0  →  1.1.0 available (a: update bb)\n\nhost-a\n  Codex          0.1           →  0.2 (p: update CLIs)\n")))

(cort-deftest bb-agent/list-fits-window
  '((:equal (with-temp-buffer (bb-agent-list--fit-layout)) '(70 project machine provider))
    (:equal (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) t))
                      ((symbol-function 'window-body-width) (lambda (&rest _) 100)))
              (bb-agent-list--fit-layout))
            '(53 project machine provider))
    (:equal (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) t))
                      ((symbol-function 'window-body-width) (lambda (&rest _) 63)))
              (bb-agent-list--fit-layout))
            '(38 project))
    (:equal (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) t))
                      ((symbol-function 'window-body-width) (lambda (&rest _) 30)))
              (bb-agent-list--fit-layout))
            '(23))))

(cort-deftest bb-agent/fake-preserves-existing-processes
  '((:equal (let ((pipe (make-pipe-process :name "unrelated" :noquery t)))
              (unwind-protect
                  (progn
                    (bb-agent-tests--with-fake dir nil)
                    (and (process-live-p pipe) t))
                (delete-process pipe)))
            t)))

(cort-deftest bb-agent/cache-empty-list
  '((:equal (let ((bb-agent--cache (make-hash-table :test #'equal)) (calls 0))
              (cl-letf (((symbol-function 'bb-agent--run-json)
                         (lambda (&rest _) (cl-incf calls) (vow-resolved nil))))
                (bb-agent--projects)
                (bb-agent--projects)
                (bb-agent-clear-cache)
                (bb-agent--projects)
                calls))
            2)))

(cort-deftest bb-agent/list-sort-direction
  '((:equal (let ((bb-agent-list-sort 'updated)
                  (bb-agent-list--descending t)
                  (threads '(((title . "B") (updatedAt . 2)) ((title . "a") (updatedAt . 1)))))
              (cl-letf (((symbol-function 'bb-agent-list-redraw) #'ignore))
                (mapcar (lambda (sort)
                          (bb-agent-list-choose-sort sort)
                          (alist-get 'title (car (bb-agent-list--sorted threads))))
                        '(title title updated))))
            '("a" "B" "B"))))

(cort-deftest bb-agent/diff-header-like-content
  '((:equal (bb-agent-timeline--change-stats
             '((diff . "--- a\n+++ b\n@@ -1,2 +1,2 @@\n---old\n--- old\n+++new\n+++ new\n")))
            '(2 . 2))))

(cort-deftest bb-agent/user-fold-limit
  '((:equal (let ((bb-agent-timeline-user-fold-lines 2))
              (mapcar (lambda (text)
                        (with-temp-buffer
                          (bb-agent-timeline--insert-user (bb-agent-item--create :id "u" :text text))
                          (and (string-search "body" (buffer-string)) t)))
                      '("body\ntwo" "body\ntwo\nthree")))
            '(t nil))))

(cort-deftest bb-agent/list-nests-children
  '((:equal (mapcar (lambda (entry) (cons (alist-get 'id (car entry)) (cdr entry)))
                    (bb-agent-list--nest '(((id . "a")) ((id . "b") (parentThreadId . "a"))
                                           ((id . "c")) ((id . "d") (parentThreadId . "b"))
                                           ((id . "e") (parentThreadId . "gone")))))
            '(("a" . 0) ("b" . 1) ("d" . 2) ("c" . 0) ("e" . 0)))))

(cort-deftest bb-agent/timeline-system-message
  '((:equal (bb-agent-tests--render
             (list (bb-agent-tests--event 1 "client/turn/requested"
                                          '((requestId . "creq_s") (initiator . "system")
                                            (systemMessageKind . "ownership-assigned")
                                            (systemMessageSubject . ((kind . "thread") (threadId . "thr_9")
                                                                     (threadName . "Child task")))
                                            (input . (((type . "text")
                                                       (text . "[bb system]\n\n@thread:thr_9 is now a child."))))))))
            "▸ Child task assigned to you  00:00\n")
    (:equal (bb-agent-timeline--system-message-title '((systemMessageKind . "unlabeled")))
            "System Message")))

(cort-deftest bb-agent/list-moves-one-row
  '((:equal (with-temp-buffer
              (insert (propertize "Pinned\n" 'bb-agent-group "Pinned"))
              (dolist (id '("a" "b" "c" "d"))
                (insert (propertize (format " row %s\n" id) 'bb-agent-thread id)))
              (goto-char (point-min))
              (forward-line 4)
              (let ((seen (list (get-text-property (point) 'bb-agent-thread))))
                (dotimes (_ 4)
                  (bb-agent-list-previous)
                  (push (get-text-property (point) 'bb-agent-thread) seen))
                (dotimes (_ 4)
                  (bb-agent-list-next)
                  (push (get-text-property (point) 'bb-agent-thread) seen))
                (nreverse seen)))
            '("d" "c" "b" "a" "a" "b" "c" "d" "d"))))

(defun bb-agent-tests--thought (seq id &optional turn)
  "Return the events SEQ and SEQ+1 of a finished thought ID in TURN."
  (list (bb-agent-tests--event seq "item/started" `((item . ((type . "reasoning") (id . ,id)))) turn)
        (bb-agent-tests--event (1+ seq) "item/completed"
                               `((item . ((type . "reasoning") (id . ,id) (summary . ()) (content . ("Hmm"))))) turn)))

(defun bb-agent-tests--reply (seq id text &optional turn)
  "Return the event SEQ of a finished reply ID with TEXT in TURN."
  (bb-agent-tests--event seq "item/completed" `((item . ((type . "agentMessage") (id . ,id) (text . ,text)))) turn))

(cort-deftest bb-agent/timeline-gui-grouping
  '((:equal (bb-agent-tests--render
             (append (bb-agent-tests--thought 1 "r1") (bb-agent-tests--thought 3 "r2")
                     (list (bb-agent-tests--reply 5 "m1" "Done"))))
            "▸ Thought 1s\n▸ Thought 1s\n\nDone\n")
    (:equal (bb-agent-tests--render
             (list (bb-agent-tests--event 1 "provider/error"
                                          '((message . "Provider error") (detail . "No such model")
                                            (errorInfo . ((category . "bad-request")))))))
            "\n  Provider rejected request  error\n    No such model\n")
    (:equal (bb-agent-tests--render
             (list (bb-agent-tests--event 1 "provider/warning"
                                          '((category . "config") (summary . "Ignoring 3 settings")))))
            "\n  Configuration warning\n    Ignoring 3 settings\n")
    (:equal (bb-agent-tests--render
             (list (bb-agent-tests--event 1 "provider/warning"
                                          '((category . "config") (summary . "Ignoring 3 settings")))
                   (bb-agent-tests--event 2 "provider/warning"
                                          '((category . "general") (summary . "Ignoring 3 settings")))))
            "\n  Configuration warning\n    Ignoring 3 settings\n")
    (:equal (bb-agent-tests--render
             (list (bb-agent-tests--event 1 "client/turn/requested"
                                          '((requestId . "creq_r") (initiator . "system")
                                            (input . (((type . "text") (text . "Please continue.")
                                                       (visibility . "agent-only"))))))))
            "")
    (:equal (bb-agent-timeline--resolution-text
             '((payload . ((subject . ((kind . "plan"))))) (resolution . ((decision . "deny")))))
            "kept planning")))

(cort-deftest bb-agent/timeline-denied-summary
  '((:equal (bb-agent-timeline-summary
             (list (bb-agent-tests--work-item 'reasoning)
                   (bb-agent-item--create :id "f" :kind 'fileChange :status "interrupted"
                                          :data '((approvalStatus . "denied") (changes . ())))))
            "Denied 1 file change  1 interrupted")
    (:equal (bb-agent-timeline-summary
             (list (bb-agent-item--create :id "c" :kind 'commandExecution :status "running"
                                          :data '((approvalStatus . "waiting_for_approval")))))
            "Waiting for approval on 1 command")))

(cort-deftest bb-agent/timeline-collapsed-turn
  '((:equal (let ((bb-agent-timeline-completed-turns 'collapse))
              (bb-agent-tests--render (bb-agent-tests--events)))
            "\n▾ You  00:00\n  Fix the build\n▸ Provisioned thread 0s\n▸ Worked for 13s\n\nFixed the Makefile.\n")
    (:equal (let ((bb-agent-timeline-completed-turns 'collapse))
              (bb-agent-tests--render
               (append (list (bb-agent-tests--event 1 "turn/started" nil "t1"))
                       (bb-agent-tests--thought 2 "r1" "t1")
                       (list (bb-agent-tests--reply 4 "m1" "First" "t1")
                             (bb-agent-tests--reply 5 "m2" "Second" "t1")
                             (bb-agent-tests--event 9 "turn/completed" '((status . "completed")) "t1")))))
            "▸ Worked for 8s\n\nFirst\n\nSecond\n")))

(cort-deftest bb-agent/anchor-between-items
  '((:equal (with-temp-buffer
              (insert (propertize "first\n" 'bb-agent-anchor "a") "\n\n" (propertize "second\n" 'bb-agent-anchor "b"))
              (bb-agent-thread--anchor-at 8))
            (quote ("a" . 7)))
    (:equal (with-temp-buffer
              (insert "\n" (propertize "first\n" 'bb-agent-anchor "a"))
              (bb-agent-thread--anchor-at 1))
            nil)))

(cort-deftest bb-agent/list
  '((:equal (bb-agent-tests--list) '(("thr_2" "thr_1") live t))))

(cort-deftest bb-agent/thread-follows-events
  '((:equal (bb-agent-tests--thread)
            '(t t "threads follow-events --thread-id thr_1 --after-seq 0" t t))))

(cort-deftest bb-agent/resolve
  '((:equal (bb-agent-tests--resolve "allow_once") "thread interactions approve pint_1 thr_1")
    (:equal (bb-agent-tests--resolve "deny") "thread interactions deny pint_1 thr_1")
    (:equal (bb-agent-tests--resolve "allow_for_session")
            "interactions resolve-interaction --thread-id thr_1 --interaction-id pint_1 --decision allow_for_session")))

(cort-deftest bb-agent/send
  '((:equal (replace-regexp-in-string "--message-file [^ ]+" "--message-file F" (car (bb-agent-tests--send nil nil)))
            "thread tell thr_1 --message-file F --mode auto --model claude-haiku-5-5 --plan --json")
    (:equal (cdr (bb-agent-tests--send nil nil)) '("-n is not an option" "600" 0))
    (:equal (replace-regexp-in-string "--message-file [^ ]+" "--message-file F" (car (bb-agent-tests--send t nil)))
            "thread tell thr_1 --message-file F --mode queue --model claude-haiku-5-5 --plan --json")
    (:equal (replace-regexp-in-string "--message-file [^ ]+" "--message-file F" (car (bb-agent-tests--send t t)))
            "thread tell thr_1 --message-file F --mode steer --model claude-haiku-5-5 --plan --json")))

(cort-deftest bb-agent/spawn
  '((:equal (bb-agent-tests--spawn 'checkout)
            '("thread spawn --prompt-file F --project proj_1 --machine host-a --environment-provider project-checkout --json"
              "write a test"))
    (:equal (car (bb-agent-tests--spawn 'worktree))
            "thread spawn --prompt-file F --project proj_1 --machine host-a --new-environment worktree --json")))

(cort-deftest bb-agent/old-bb-events
  '((:equal (bb-agent-tests--old-events) "The bb-events 0.1.0 is too old; bb-agent needs 0.3.0 or newer")))

(defun bb-agent-tests--stream-cleanup ()
  "Close the list and one thread while a second thread follows events."
  (bb-agent-tests--with-fake dir
    (bb-agent-tests--write-events dir
                                  (list (bb-agent-tests--event 1 "turn/started" nil "active")))
    (let* ((list-buffer (bb-agent))
           (first (bb-agent-thread-open "thr_1"))
           (second (bb-agent-thread-open "thr_2"))
           (list-process bb-agent-list--events-process)
           (first-process (buffer-local-value 'bb-agent-thread--process first))
           (second-process (buffer-local-value 'bb-agent-thread--process second)))
      (bb-agent-tests--wait (lambda () (buffer-local-value 'bb-agent-thread--tick-timer first)))
      (let ((tick (buffer-local-value 'bb-agent-thread--tick-timer first)))
        (with-current-buffer first
          (bb-agent--schedule-refresh first 20)
          (bb-agent-thread--schedule-redraw))
        (let ((refresh (buffer-local-value 'bb-agent--refresh-timer first))
              (redraw (buffer-local-value 'bb-agent-thread--redraw-timer first)))
          (kill-buffer list-buffer)
          (kill-buffer first)
          (let ((first-clean
                 (and (not (process-live-p first-process))
                      (process-live-p second-process)
                      (not (process-live-p list-process))
                      (not (bb-agent-compose--find "thr_1"))
                      (bb-agent-compose--find "thr_2")
                      (not (seq-some (lambda (timer) (memq timer timer-list))
                                     (list tick refresh redraw))))))
            (with-current-buffer (bb-agent-compose--find "thr_2")
              (insert "Unsent draft"))
            (kill-buffer second)
            (list first-clean
                  (not (process-live-p second-process))
                  (not (seq-some (lambda (buffer) (string-match-p "bb-events.*stderr" (buffer-name buffer)))
                                 (buffer-list)))
                  (with-current-buffer (bb-agent-compose--find "thr_2") (buffer-string)))))))))

(cort-deftest bb-agent/stream-cleanup
  '((:equal (bb-agent-tests--stream-cleanup) '(t t t "Unsent draft"))))

(cort-deftest bb-agent/stream-start-failure-cleans-stderr
  '((:equal
     (let ((bb-agent-events-command (list "/nonexistent/bb-agent-test")))
       (list (stringp (bb-agent--start-lines "bb-agent missing" nil #'ignore #'ignore))
             (get-buffer " *bb-agent missing stderr*")))
     '(t nil))))

(cort-deftest bb-agent/thread-redraw-while-narrowed
  '((:equal
     (with-temp-buffer
       (bb-agent-thread-mode)
       (setq bb-agent-thread--loaded t)
       (dolist (event (bb-agent-tests--events))
         (bb-agent-timeline-apply bb-agent-thread--timeline event))
       (bb-agent-thread-redraw)
       (goto-char (point-min))
       (search-forward "Fixed the Makefile")
       (narrow-to-region (match-beginning 0) (match-end 0))
       (bb-agent-thread-redraw)
       (list (buffer-narrowed-p) (buffer-string)
             (save-restriction (widen) (> (buffer-size) 40))))
     '(t "Fixed the Makefile" t))))

(cort-deftest bb-agent/thread-empty-and-disconnected
  '((:equal
     (with-temp-buffer
       (bb-agent-thread-mode)
       (setq bb-agent-thread--connection 'live)
       (bb-agent-thread-redraw)
       (let ((empty (buffer-string)))
         (setq bb-agent-thread--loaded t)
         (bb-agent-timeline-apply bb-agent-thread--timeline
                                  (bb-agent-tests--event 1 "turn/started" nil "active"))
         (bb-agent-thread-redraw)
         (let ((ticking (timerp bb-agent-thread--tick-timer)))
           (bb-agent-thread--on-record (current-buffer) '((Type . "disconnected")))
           (bb-agent-thread-redraw)
           (list empty ticking bb-agent-thread--tick-timer
                 (string-prefix-p "   ·  reconnecting" (bb-agent-thread--header))))))
     '("No events yet.\n" t nil t))))

(cort-deftest bb-agent/composer-retains-edits-during-send
  '((:equal
     (with-temp-buffer
       (bb-agent-compose-mode)
       (setq bb-agent-compose-thread-id "thr_1")
       (insert "Original")
       (pcase-let ((`(,promise ,resolve ,_) (vow-with-resolvers)))
         (cl-letf (((symbol-function 'bb-agent-thread-running-p) #'ignore)
                   ((symbol-function 'bb-agent--run-json) (lambda (&rest _) promise)))
           (let* ((send (bb-agent-compose-send nil))
                  (duplicate-blocked
                   (condition-case nil (progn (bb-agent-compose-send nil) nil)
                     (user-error t))))
             (insert " draft update")
             (funcall resolve '((delivery . "sent")))
             (vow-wait send)
             (list duplicate-blocked (buffer-string))))))
     '(t "Original draft update"))))

(cort-deftest bb-agent/list-keeps-displayed-view-while-switching
  '((:equal
     (with-temp-buffer
       (bb-agent-list-mode)
       (let ((buffer (current-buffer))
             (requests nil)
             (bb-agent-list-group-by 'none))
         (setq bb-agent-list--threads '(((id . "active") (title . "Active thread"))))
         (cl-letf (((symbol-function 'bb-agent--projects) #'ignore)
                   ((symbol-function 'bb-agent--machines) #'ignore)
                   ((symbol-function 'bb-agent--run-json)
                    (lambda (&rest args)
                      (pcase-let ((`(,promise ,resolve ,_) (vow-with-resolvers)))
                        (push (cons args resolve) requests)
                        promise))))
           (bb-agent-list-redraw)
           (let* ((refresh (bb-agent--refresh-now buffer))
                  (resolve-active (cdar requests)))
             (bb-agent-list-toggle-archived)
             (funcall resolve-active '(((id . "stale") (title . "Stale active thread"))))
             (bb-agent-tests--wait (lambda () (= (length requests) 2)))
             (let* ((retained (and (not bb-agent-list--archived)
                                   (equal (alist-get 'id (car bb-agent-list--threads)) "active")))
                    (requested (caar requests)))
               (funcall (cdar requests) '(((id . "archived") (title . "Archived example"))))
               (vow-wait refresh)
               (list retained requested bb-agent-list--archived
                     (bb-agent-list--thread-id)))))))
     '(t ("thread" "list" "--archived") t "archived"))))

(cort-deftest bb-agent/list-keeps-selected-thread-after-reordering
  '((:equal
     (with-temp-buffer
       (bb-agent-list-mode)
       (let ((bb-agent-list-group-by 'none)
             (bb-agent-list-sort 'updated))
         (cl-letf (((symbol-function 'bb-agent--projects) #'ignore)
                   ((symbol-function 'bb-agent--machines) #'ignore))
           (setq bb-agent-list--threads
                 (bb-agent--parse-json "[{\"id\":\"a\",\"title\":\"Thread A\",\"updatedAt\":20},
                                         {\"id\":\"b\",\"title\":\"Thread B\",\"updatedAt\":10}]"))
           (bb-agent-list-redraw)
           (goto-char (point-min))
           (setq bb-agent-list--threads
                 (bb-agent--parse-json "[{\"id\":\"a\",\"title\":\"Thread A\",\"updatedAt\":20},
                                         {\"id\":\"b\",\"title\":\"Thread B\",\"updatedAt\":30}]"))
           (bb-agent-list-redraw)
           (bb-agent-list--thread-id))))
     "a")))

(cort-deftest bb-agent/format-duration-boundaries
  '((:equal (bb-agent-timeline--format-duration 59.6) "1m 0s")
    (:equal (bb-agent-timeline--format-duration 119.6) "2m 0s")
    (:equal (bb-agent-timeline--format-duration 3599.7) "1h 0m")))

(cort-deftest bb-agent/respond-without-actions
  '((:equal
     (with-temp-buffer
       (bb-agent-thread-mode)
       (setq bb-agent-thread--connection 'live)
       (bb-agent-timeline-apply
        bb-agent-thread--timeline
        (bb-agent-tests--event
         1 "system/interaction/lifecycle"
         '((interaction . ((id . "pint_9")
                           (status . "pending")
                           (payload . ((kind . "plugin"))))))))
       (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "")))
         (condition-case nil
             (progn (bb-agent-thread-respond) nil)
           (user-error t))))
     t)))

(cort-deftest bb-agent/split-stream-chunks
  '((:equal (bb-agent--split-lines nil "{\"Type\":\"con")
            '(nil . "{\"Type\":\"con"))
    (:equal (bb-agent--split-lines "{\"Type\":\"con" "nected\"}\n\n{\"Type\"")
            '(("{\"Type\":\"connected\"}" "") . "{\"Type\""))))

(cort-deftest bb-agent/stream-delivers-final-record-before-exit
  '((:equal
     (let* ((lines (concat "\ninvalid json\n42\n[{\"Type\":\"array\"}]\n"
                           "{\"Type\":\"connected\"}\r\n{\"Type\":\"changed\"}"))
            (bb-agent-events-command
             (list (or (executable-find "sh") (error "No sh")) "-c"
                   (concat "printf '%s' " (shell-quote-argument lines))))
            records
            (process (bb-agent--start-lines
                      "bb-agent stream test" nil
                      (lambda (record) (push (alist-get 'Type record) records))
                      (lambda (_) (push 'exit records)))))
       (unwind-protect
           (progn
             (bb-agent-tests--wait (lambda () (eq (car records) 'exit)))
             (list (nreverse records)
                   (get-buffer " *bb-agent stream test stderr*")
                   (process-get process 'bb-agent-pending)))
         (bb-agent--stop-lines process)))
     '(("connected" "changed" exit) nil nil))))

(cort-deftest bb-agent/explicit-stream-stop-ignores-remaining-records
  '((:equal
     (let* ((bb-agent-events-command (list (or (executable-find "sh") (error "No sh"))
                                          "-c" "exec sleep 60"))
            records
            process)
       (setq process (bb-agent--start-lines
                      "bb-agent stream stop test" nil
                      (lambda (record)
                        (push (alist-get 'Type record) records)
                        (bb-agent--stop-lines process))
                      (lambda (_) (push 'exit records))))
       (unwind-protect
           (progn
             (funcall (process-filter process) process "{\"Type\":\"con")
             (funcall (process-filter process) process "nected\"}\n{\"Type\":\"changed\"}\n")
             (list records (process-live-p process)
                   (get-buffer " *bb-agent stream stop test stderr*")))
         (bb-agent--stop-lines process)))
     '(("connected") nil nil))))

(cort-deftest bb-agent/reconnect-resumes-from-last-event
  '((:equal
     (bb-agent-tests--with-fake dir
       (bb-agent-tests--write-events dir (list (bb-agent-tests--message 15 "a" "first")))
       (let ((buffer (bb-agent-thread-open "thr_1")))
         (with-current-buffer buffer
           (bb-agent-tests--wait (lambda () bb-agent-thread--loaded))
           (delete-process bb-agent-thread--process)
           (bb-agent-tests--wait (lambda () (null bb-agent-thread--process)))
           (let ((stopped (stringp bb-agent-thread--connection)))
             (bb-agent-tests--write-events
              dir (list (bb-agent-tests--message 15 "a" "duplicate")
                        (bb-agent-tests--message 16 "b" "second")))
             (bb-agent-thread-reconnect)
             (bb-agent-tests--wait (lambda () (= 16 (bb-agent-timeline-last-seq bb-agent-thread--timeline))))
             (list stopped
                   bb-agent-thread--connection
                   (mapcar #'bb-agent-item-text
                           (bb-agent-timeline-item-list bb-agent-thread--timeline))
                   (and (member "threads follow-events --thread-id thr_1 --after-seq 15"
                                (bb-agent-tests--calls dir t))
                        t))))))
     '(t live ("first" "second") t))))

(cort-deftest bb-agent/stale-approval-revalidated-after-choosing
  '((:equal
     (with-temp-buffer
       (bb-agent-thread-mode)
       (setq bb-agent-thread--connection 'live
             bb-agent-thread-id "thr_1")
       (bb-agent-timeline-apply bb-agent-thread--timeline (bb-agent-tests--approval-event 1 "pending"))
       (let (calls)
         (cl-letf (((symbol-function 'bb-agent--run)
                    (lambda (&rest args) (push args calls) (vow-resolved nil)))
                   ((symbol-function 'completing-read)
                    (lambda (&rest _)
                      (bb-agent-timeline-apply bb-agent-thread--timeline
                                               (bb-agent-tests--approval-event 2 "resolved"))
                      "Allow once")))
           (list (condition-case nil
                     (progn (bb-agent-thread-respond) nil)
                   (user-error t))
                 calls))))
     '(t nil))))

(cort-deftest bb-agent/approval-disabled-during-disconnect-and-send
  '((:equal
     (with-temp-buffer
       (bb-agent-thread-mode)
       (setq bb-agent-thread-id "thr_1")
       (bb-agent-timeline-apply bb-agent-thread--timeline (bb-agent-tests--approval-event 1 "pending"))
       (let ((attempt (lambda ()
                        (condition-case nil
                            (bb-agent-thread--resolve "pint_1" "allow_once")
                          (user-error 'blocked))))
             (calls 0))
         (pcase-let ((`(,promise ,resolve ,_) (vow-with-resolvers)))
           (cl-letf (((symbol-function 'bb-agent--run)
                      (lambda (&rest _) (cl-incf calls) promise)))
             (let ((offline (funcall attempt)))
               (setq bb-agent-thread--connection 'live)
               (let* ((first (funcall attempt))
                      (duplicate (funcall attempt)))
                 (funcall resolve nil)
                 (vow-wait first)
                 (list offline duplicate calls bb-agent-thread--responding)))))))
     '(blocked blocked 1 nil))))

(cort-deftest bb-agent/temp-text-cleaned-on-command-setup-error
  '((:equal
     (let (file)
       (condition-case nil
           (bb-agent--with-text-file "temporary text"
                                     (lambda (path) (setq file path) (error "Failed to start")))
         (error (list (stringp file) (file-exists-p file)))))
     '(t nil))))

(cort-deftest bb-agent/edit-restores-draft-on-success-and-cancel
  '((:equal
     (with-temp-buffer
       (bb-agent-compose-mode)
       (setq bb-agent-compose-thread-id "thr_1")
       (insert "Draft to keep")
       (goto-char 4)
       (bb-agent-compose--set :plan t)
       (bb-agent-compose-edit "Edit")
       (bb-agent-compose-cancel-edit)
       (let ((canceled (list (buffer-string) (point) (bb-agent-compose--get :plan))))
         ;; Editing a message that begins with a slash isn't a new command.
         (bb-agent-compose-edit "/handoff as literal text")
         (let (sent)
           (cl-letf (((symbol-function 'bb-agent--run)
                      (lambda (&rest args)
                        (setq sent (seq-take args 2))
                        (vow-resolved nil))))
             (vow-wait (bb-agent-compose-send nil))
             (list canceled sent (buffer-string) (point)
                   (bb-agent-compose--get :plan) (bb-agent-compose--get :edit))))))
     '(("Draft to keep" 4 t) ("thread" "edit-message") "Draft to keep" 4 t nil))))

(cort-deftest bb-agent/sending-narrowed-composer-clears-whole-draft
  '((:equal
     (with-temp-buffer
       (bb-agent-compose-mode)
       (setq bb-agent-compose-thread-id "thr_1")
       (insert "One\nTwo\nThree")
       (narrow-to-region 5 8)
       (let (sent)
         (cl-letf (((symbol-function 'bb-agent--run-json)
                    (lambda (&rest args)
                      (let ((file (cadr (member "--message-file" args))))
                        (setq sent (with-temp-buffer (insert-file-contents file) (buffer-string)))
                        (vow-resolved '((delivery . "sent")))))))
           (vow-wait (bb-agent-compose-send nil)))
         (list sent (save-restriction (widen) (buffer-string)))))
     '("One\nTwo\nThree" ""))))

(cort-deftest bb-agent/spawn-without-id-keeps-draft
  '((:equal
     (with-temp-buffer
       (bb-agent-compose-mode)
       (setq bb-agent-compose--settings '(:project "project" :machine "machine"))
       (insert "First prompt")
       (let (opened)
         (cl-letf (((symbol-function 'bb-agent--run-json)
                    (lambda (&rest _) (vow-resolved '((success . t)))))
                   ((symbol-function 'bb-agent-thread-open)
                    (lambda (&rest _) (setq opened t))))
           (vow-wait (bb-agent-compose-send nil))
           (list (buffer-string) bb-agent-compose--sending opened))))
     '("First prompt" nil nil))))

(cort-deftest bb-agent/list-filter-matches-literal-title-and-id-on-redraw
  '((:equal
     (with-temp-buffer
       (bb-agent-list-mode)
       (let ((bb-agent-list-group-by 'none)
             (bb-agent-list-sort 'updated))
         (cl-letf (((symbol-function 'bb-agent--projects) #'ignore)
                   ((symbol-function 'bb-agent--machines) #'ignore))
           (setq bb-agent-list--threads
                 '(((id . "one") (title . "Keep [x]") (updatedAt . 1) (hasPendingInteraction . t))
                   ((id . "two") (title . "Other x") (updatedAt . 2))))
           (setq bb-agent-list--marked '("one" "two"))
           (bb-agent-list-redraw)
           (bb-agent-list-filter "[X]")
           (let ((title (bb-agent-list--thread-id))
                 (targets (mapcar (lambda (thread) (alist-get 'id thread)) (bb-agent-list--targets))))
             (push '((id . "three") (title . "New thread [x]") (updatedAt . 3)) bb-agent-list--threads)
             (bb-agent-list-redraw)
             (let ((kept (bb-agent-list--thread-id))
                   (updated (and (string-search "2/3" (buffer-string)) t)))
               (bb-agent-list-filter "TWO")
               (let ((id (bb-agent-list--thread-id)))
                 (bb-agent-list-filter "not found")
                 (let ((empty (and (string-search "No matching threads" (buffer-string)) t)))
                   (bb-agent-list-filter "")
                   (list title targets kept updated id empty bb-agent-list--filter
                         (length bb-agent-list--threads)))))))))
     '("one" ("one") "one" t "two" t nil 3))))

(cort-deftest bb-agent/next-attention-wraps-to-first-row
  '((:equal
     (with-temp-buffer
       (bb-agent-list-mode)
       (let ((bb-agent-list-group-by 'none)
             (bb-agent-list-sort 'updated))
         (cl-letf (((symbol-function 'bb-agent--projects) #'ignore)
                   ((symbol-function 'bb-agent--machines) #'ignore))
           (setq bb-agent-list--threads
                 '(((id . "waiting") (title . "Waiting") (updatedAt . 2) (hasPendingInteraction . t))
                   ((id . "other") (title . "Other") (updatedAt . 1))))
           (bb-agent-list-redraw)
           (goto-char (point-min))
           (forward-line 1)
           (bb-agent-list-next-attention)
           (bb-agent-list--thread-id))))
     "waiting")))

(defun bb-agent-tests--answer (question &rest inputs)
  "Answer QUESTION with the minibuffer INPUTS; return the call or `rejected'."
  (with-temp-buffer
    (bb-agent-thread-mode)
    (setq bb-agent-thread--connection 'live
          bb-agent-thread-id "thr_1")
    (bb-agent-timeline-apply
     bb-agent-thread--timeline
     (bb-agent-tests--event
      1 "system/interaction/lifecycle"
      `((interaction . ((id . "pint_1") (status . "pending")
                        (payload . ((kind . "user_question") (questions . (,question)))))))))
    (let (call)
      (cl-letf (((symbol-function 'bb-agent--run)
                 (lambda (&rest args) (setq call args) (vow-resolved nil)))
                ((symbol-function 'read-from-minibuffer)
                 (lambda (&rest _) (or (pop inputs) (error "No more input"))))
                ((symbol-function 'read-string)
                 (lambda (&rest _) (or (pop inputs) (error "No more input")))))
        (condition-case nil
            (progn (vow-wait (bb-agent-thread--answer "pint_1")) (nthcdr 5 call))
          (user-error (if call 'sent 'rejected)))))))

(cort-deftest bb-agent/answer-requires-a-choice
  (let ((single '((id . "q1") (prompt . "Which?") (allowFreeText . t)
                  (options . (((value . "v1") (label . "Red")) ((value . "v2") (label . "Blue"))))))
        (multiple '((id . "q1") (prompt . "Which?") (multiSelect . t)
                    (options . (((value . "v1") (label . "Red")) ((value . "v2") (label . "Blue"))))))
        (text '((id . "q1") (prompt . "Why?"))))
    `((:equal (bb-agent-tests--answer ',single "") 'rejected)
      (:equal (bb-agent-tests--answer ',single "Blue") '("--choice" "q1=v2"))
      (:equal (bb-agent-tests--answer ',single "Other…" " ") 'rejected)
      (:equal (bb-agent-tests--answer ',single "Other…" "Green") '("--text" "q1=Green"))
      (:equal (bb-agent-tests--answer ',multiple "") 'rejected)
      (:equal (bb-agent-tests--answer ',multiple "Red,Blue") '("--choice" "q1=v1" "--choice" "q1=v2"))
      (:equal (bb-agent-tests--answer ',text "") 'rejected)
      (:equal (bb-agent-tests--answer ',text "Because") '("--text" "q1=Because")))))

(cort-deftest bb-agent/answer-chooses-labels-that-contain-commas
  '((:equal
     (bb-agent-tests--answer
      '((id . "q1") (prompt . "Which?") (multiSelect . t)
        (options . (((value . "v1") (label . "Yes, always")) ((value . "v2") (label . "No")))))
      "Yes, always; No")
     '("--choice" "q1=v1" "--choice" "q1=v2"))))

(cort-deftest bb-agent/list-respond-waits-for-the-whole-history
  '((:equal
     (bb-agent-tests--with-fake dir
       (bb-agent-tests--write-events dir (list (bb-agent-tests--message 1 "a" "first")))
       (with-temp-file (expand-file-name "late.ndjson" dir)
         (insert (json-encode `((Type . "event") (Event . ,(bb-agent-tests--approval-event 2 "pending")))) "\n"))
       (with-temp-file (expand-file-name "events" dir)
         (insert "#!/bin/sh\ncase \"$1\" in\n--version) echo 0.3.0 ;;\n"
                 "threads) echo '{\"Type\":\"connected\"}'; cat \"$BB_FAKE_DIR/events.ndjson\"\n"
                 "sleep 0.5; cat \"$BB_FAKE_DIR/late.ndjson\"; exec sleep 60 ;;\n"
                 "*) exec sleep 60 ;;\nesac\n"))
       (let ((bb-agent-events-command (list "sh" (expand-file-name "events" dir))))
         (with-temp-buffer
           (bb-agent-list-mode)
           (setq bb-agent-list--threads '(((id . "thr_1") (title . "One") (hasPendingInteraction . t))))
           (let ((inhibit-read-only t))
             (insert (propertize "One\n" 'bb-agent-thread "thr_1")))
           (goto-char (point-min))
           (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "Allow once")))
             (condition-case err
                 (progn (bb-agent-list-respond)
                        (bb-agent-tests--wait
                         (lambda () (and (member "thread interactions approve pint_1 thr_1"
                                                 (bb-agent-tests--calls dir))
                                         'answered))))
               (user-error (error-message-string err)))))))
     'answered)))

(cort-deftest bb-agent/list-respond-stops-waiting-when-the-stream-fails
  '((:equal
     (bb-agent-tests--with-fake dir
       (let ((bb-agent-events-command
              '("sh" "-c" "[ \"$1\" = --version ] && echo 0.3.0" "sh"))
             (start (float-time)))
         (with-temp-buffer
           (bb-agent-list-mode)
           (setq bb-agent-list--threads '(((id . "thr_1") (title . "One") (hasPendingInteraction . t))))
           (let ((inhibit-read-only t))
             (insert (propertize "One\n" 'bb-agent-thread "thr_1")))
           (goto-char (point-min))
           (list (condition-case nil (progn (bb-agent-list-respond) nil) (user-error 'refused))
                 (< (- (float-time) start) 5)))))
     '(refused t))))

(cort-deftest bb-agent/stream-exit-reports-stderr
  '((:equal
     (let* ((bb-agent-events-command
             '("sh" "-c" "echo 'loading' >&2; echo 'Error: no route to server' >&2; exit 3"))
            status
            (process (bb-agent--start-lines "bb-agent stderr test" nil #'ignore
                                            (lambda (text) (setq status text)))))
       (unwind-protect
           (progn (bb-agent-tests--wait (lambda () status))
                  (list (and (string-search "code 3" status) t)
                        (and (string-search "no route to server" status) t)
                        (get-buffer " *bb-agent stderr test stderr*")))
         (bb-agent--stop-lines process)))
     '(t t nil))))

(cort-deftest bb-agent/list-mode-line-shows-a-percent-sign-literally
  '((:equal
     (with-temp-buffer
       (bb-agent-list-mode)
       (let ((bb-agent-list--events-state "stopped: 100%b"))
         ;; `format-mode-line' returns an empty string in batch Emacs.
         (and (string-search "100%%b" (eval (cadr mode-line-process) t)) t)))
     t)))

(cort-deftest bb-agent/failed-refresh-keeps-queue-and-context
  '((:equal
     (with-temp-buffer
       (bb-agent-thread-mode)
       (setq bb-agent-thread-id "thr_1"
             bb-agent-thread--queue '(((id . "qmsg_1")))
             bb-agent-thread--context '(10 . 100))
       (cl-letf (((symbol-function 'bb-agent--run-json)
                  (lambda (&rest args)
                    (if (equal (seq-take args 2) '("thread" "show"))
                        (vow-resolved '((thread . ((id . "thr_1") (title . "One")))))
                      (vow-rejected '(error "offline"))))))
         (vow-wait (bb-agent-thread--fetch-meta))
         (let ((kept (list bb-agent-thread--queue bb-agent-thread--context)))
           (cl-letf (((symbol-function 'bb-agent--run-json)
                      (lambda (&rest args)
                        (vow-resolved (when (equal (seq-take args 2) '("thread" "show"))
                                        '((thread . ((id . "thr_1") (title . "One")))))))))
             (vow-wait (bb-agent-thread--fetch-meta))
             (append kept (list bb-agent-thread--queue))))))
     '((((id . "qmsg_1"))) (10 . 100) nil))))

(cort-deftest bb-agent/list-restart-ignores-the-exit-of-the-old-stream
  '((:equal
     (let ((bb-agent-list--events-process nil)
           (bb-agent-list--events-state 'stopped)
           (bb-agent-events-command '("sh" "-c" "exit 0")))
       (bb-agent-list-events-start)
       (let ((old bb-agent-list--events-process)
             (deadline (+ (float-time) 5)))
         ;; Only accepting output or waiting runs the sentinel.
         (while (and (process-live-p old) (< (float-time) deadline))
           (call-process "sleep" nil nil nil "0.05"))
         (setq bb-agent-events-command '("sh" "-c" "exec sleep 60"))
         (bb-agent-list-events-start)
         (let ((new bb-agent-list--events-process))
           (unwind-protect
               (list (bb-agent-tests--wait (lambda () (process-get old 'bb-agent-exited)))
                     (eq new bb-agent-list--events-process) (not (eq old new))
                     bb-agent-list--events-state)
             (bb-agent--stop-lines new)
             (bb-agent-list-events-stop)))))
     '(t t t connecting))))

(cort-deftest bb-agent/edit-last-message-takes-the-users-own-text
  '((:equal
     (let (edited)
       (with-temp-buffer
         (bb-agent-thread-mode)
         (setq bb-agent-thread-id "thr_1")
         (dolist (event
                  (list (bb-agent-tests--event
                         1 "client/turn/requested"
                         '((requestId . "creq_1") (initiator . "user")
                           (input . (((type . "text") (text . "Look at this"))
                                     ((type . "localImage") (path . "/tmp/shot.png"))))))
                        (bb-agent-tests--event
                         2 "client/turn/requested"
                         '((requestId . "creq_2") (initiator . "system")
                           (systemMessageKind . "child-completed")
                           (input . (((type . "text") (text . "[bb system] Child finished"))))))))
           (bb-agent-timeline-apply bb-agent-thread--timeline event))
         (cl-letf (((symbol-function 'bb-agent-thread-compose) #'ignore)
                   ((symbol-function 'bb-agent-compose--find) (lambda (_) (current-buffer)))
                   ((symbol-function 'bb-agent-compose-edit) (lambda (text) (setq edited text))))
           (bb-agent-thread-edit-last-message)))
       edited)
     "Look at this")))

(cort-deftest bb-agent/composer-header-does-not-run-the-cli
  '((:equal
     (with-temp-buffer
       (bb-agent-compose-mode)
       (setq bb-agent-compose--settings '(:project "proj_1" :machine "host-a"))
       (let ((calls 0))
         (clrhash bb-agent--cache)
         (cl-letf (((symbol-function 'bb-agent--run-json)
                    (lambda (&rest _) (cl-incf calls) (vow-rejected '(error "offline")))))
           (let ((offline (condition-case nil (bb-agent-compose--header 200) (error ""))))
             (puthash '("project" "list") '(((id . "proj_1") (name . "demo"))) bb-agent--cache)
             (let ((cached (condition-case nil (bb-agent-compose--header 200) (error ""))))
               (clrhash bb-agent--cache)
               (list calls (and (string-search "proj_1" offline) t)
                     (and (string-search "demo" cached) t)))))))
     '(0 t t))))

(cort-deftest bb-agent/new-thread-sets-up-again-after-a-failure
  '((:equal
     (bb-agent-tests--with-fake dir
       (cl-letf (((symbol-function 'bb-agent--local-machine) (lambda () (error "Offline"))))
         (ignore-errors (bb-agent-new-thread)))
       (cl-letf (((symbol-function 'bb-agent--local-machine) (lambda () "host-a")))
         (bb-agent-new-thread))
       (with-current-buffer "*bb new thread*"
         (list (bb-agent-compose--get :machine) (bb-agent-compose--get :environment))))
     '("host-a" checkout))))

(cort-deftest bb-agent/copy-link-needs-the-loaded-thread
  '((:equal
     (with-temp-buffer
       (bb-agent-thread-mode)
       (setq bb-agent-thread-id "thr_1")
       (let ((kill-ring nil) (kill-ring-yank-pointer nil)
             (interprogram-cut-function nil))
         (list (condition-case nil (progn (bb-agent-thread-copy-link) nil) (user-error 'refused))
               kill-ring)))
     '(refused nil))))

;;; bb-agent-tests.el ends here
