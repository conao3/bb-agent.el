;;; bb-agent-tests.el --- Test definitions for bb  -*- lexical-binding: t; -*-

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

;; Test definitions for `bb-agent'.  The integration tests run bb-agent.el against
;; test/fake-bb and test/fake-bb-events, which return canned output and
;; record how they were called.


;;; Code:

(require 'cort)
(require 'bb-agent)

(defconst bb-agent-tests--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory of this file.")

(defun bb-agent-tests--wait (predicate)
  "Wait up to 10 seconds for PREDICATE to return non-nil and return its value."
  (let ((deadline (+ (float-time) 10))
        value)
    (while (and (not (setq value (funcall predicate)))
                (< (float-time) deadline))
      (accept-process-output nil 0.05))
    value))

(defun bb-agent-tests--file (dir name)
  "Return the contents of NAME in DIR, or nil when it does not exist."
  (let ((file (expand-file-name name dir)))
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (buffer-string)))))

(defun bb-agent-tests--call (fake-dir function)
  "Call FUNCTION with the fake commands that record into FAKE-DIR."
  (let ((process-environment (cons (concat "BB_FAKE_DIR=" fake-dir) process-environment))
        (bb-agent-cli-command (list (expand-file-name "fake-bb" bb-agent-tests--directory)))
        (bb-agent-events-command (list (expand-file-name "fake-bb-events" bb-agent-tests--directory)))
        (bb-agent-refresh-delay 0.01))
    (unwind-protect
        (funcall function)
      (bb-agent-events-stop)
      (dolist (buffer (buffer-list))
        (when (buffer-local-value 'bb-agent--refresh-function buffer)
          (kill-buffer buffer))))))

(defmacro bb-agent-tests--with-fake (dir &rest body)
  "Run BODY with the fake commands, binding DIR to their record directory."
  (declare (indent 1))
  `(let ((,dir (make-temp-file "bb-agent-tests-" t)))
     (unwind-protect
         (bb-agent-tests--call ,dir (lambda () ,@body))
       (delete-directory ,dir t))))


;;; Pure functions

(cort-deftest bb-agent/split-lines
  '((:equal (bb-agent--split-lines "" "a\nb\n") '(("a" "b") . ""))
    (:equal (bb-agent--split-lines "par" "tial\nnext") '(("partial") . "next"))
    (:equal (bb-agent--split-lines "rest" "") '(nil . "rest"))))

(cort-deftest bb-agent/list-relevant-p
  '((:equal (and (bb-agent--list-relevant-p '((Changes "events-appended"))) t) nil)
    (:equal (and (bb-agent--list-relevant-p '((Changes "events-appended" "title-changed"))) t) t)
    (:equal (and (bb-agent--list-relevant-p '((Changes "events-appended")
                                        (Metadata (StatusChange (Status . "idle")))))
                 t)
            t)
    (:equal (and (bb-agent--list-relevant-p '((Changes "interactions-changed")
                                        (Metadata (HasPendingInteraction . t))))
                 t)
            t)))

(cort-deftest bb-agent/thread-entries
  '((:equal (mapcar #'car (bb-agent--thread-entries
                           '(((id . "thr_old") (updatedAt . 1))
                             ((id . "thr_new") (updatedAt . 2))
                             ((id . "thr_none")))
                           nil))
            '("thr_new" "thr_old" "thr_none"))
    (:equal (substring-no-properties
             (aref (cadr (bb-agent--thread-entry '((id . "thr_1") (hasPendingInteraction . t)) nil)) 0))
            "!")
    (:equal (aref (cadr (bb-agent--thread-entry '((id . "thr_1") (projectId . "proj_1"))
                                          '(("proj_1" . "demo"))))
                  2)
            "demo")
    (:equal (aref (cadr (bb-agent--thread-entry '((id . "thr_1")) nil)) 4) "thr_1")))

(cort-deftest bb-agent/interactions
  '((:equal (bb-agent--interaction-label
             '((payload (kind . "approval")
                        (subject (kind . "command") (command . "curl -sI https://example.test"))
                        (reason . "Fetch headers"))))
            "approval: curl -sI https://example.test: Fetch headers")
    (:equal (mapcar #'car (bb-agent--interaction-actions '((payload (kind . "approval")))))
            '("approve" "deny"))
    (:equal (bb-agent--interaction-actions '((payload (kind . "question")))) nil)))

(cort-deftest bb-agent/error-message
  '((:equal (bb-agent--error-message '(vow-process-failed ("bb" "thread" "show" "thr_x" "--json")
                                                    exit 1 "Error: HTTP 404\n"))
            "bb thread show exited with 1: Error: HTTP 404")))


;;; Against the fake commands

(defun bb-agent-tests--list ()
  "Open the thread list and return its ids, the events state and the events args."
  (bb-agent-tests--with-fake dir
    (bb-agent)
    (let ((buffer (get-buffer bb-agent--thread-list-buffer-name)))
      (bb-agent-tests--wait (lambda () (buffer-local-value 'tabulated-list-entries buffer)))
      (bb-agent-tests--wait (lambda () (eq bb-agent--events-state 'connected)))
      (list (mapcar #'car (buffer-local-value 'tabulated-list-entries buffer))
            bb-agent--events-state
            (string-trim (or (bb-agent-tests--file dir "events-args") ""))))))

(defun bb-agent-tests--list-refreshes-on-change ()
  "Return how many times the thread list was fetched before and after a change."
  (bb-agent-tests--with-fake dir
    (bb-agent)
    (let ((buffer (get-buffer bb-agent--thread-list-buffer-name))
          (count (lambda ()
                   (cl-count-if (lambda (line) (string-prefix-p "thread list" line))
                                (split-string (or (bb-agent-tests--file dir "calls") "") "\n")))))
      (bb-agent-tests--wait (lambda () (buffer-local-value 'tabulated-list-entries buffer)))
      (bb-agent-tests--wait (lambda () (eq bb-agent--events-state 'connected)))
      (bb-agent-tests--wait (lambda () (not (or (buffer-local-value 'bb-agent--refresh-running buffer)
                                          (buffer-local-value 'bb-agent--refresh-timer buffer)))))
      (let ((before (funcall count)))
        (bb-agent--dispatch-line
         "{\"Type\":\"changed\",\"Entity\":\"thread\",\"Id\":\"thr_1\",\"Changes\":[\"events-appended\"]}")
        (accept-process-output nil 0.2)
        (let ((after-appended (funcall count)))
          (bb-agent--dispatch-line
           "{\"Type\":\"changed\",\"Entity\":\"thread\",\"Id\":\"thr_1\",\"Metadata\":{\"HasPendingInteraction\":true},\"Changes\":[\"interactions-changed\"]}")
          (bb-agent-tests--wait (lambda () (> (funcall count) after-appended)))
          (list before after-appended (funcall count)))))))

(defun bb-agent-tests--thread-follows-log ()
  "Open a thread, change its log, notify, and return the buffer text twice."
  (bb-agent-tests--with-fake dir
    (with-temp-file (expand-file-name "log" dir)
      (insert "── User ──\nhello\n"))
    (bb-agent-thread-open "thr_1")
    (let ((buffer (car (bb-agent--thread-buffers "thr_1"))))
      (bb-agent-tests--wait (lambda () (> (buffer-size buffer) 0)))
      (let ((first (with-current-buffer buffer (buffer-string))))
        (with-temp-file (expand-file-name "log" dir)
          (insert "── User ──\nhello\n── Assistant ──\nhi\n"))
        (bb-agent--dispatch-line
         "{\"Type\":\"changed\",\"Entity\":\"thread\",\"Id\":\"thr_1\",\"Changes\":[\"events-appended\"]}")
        (bb-agent-tests--wait (lambda () (string-match-p "hi" (with-current-buffer buffer (buffer-string)))))
        (list first (with-current-buffer buffer (buffer-string)))))))

(defun bb-agent-tests--send ()
  "Send a message that starts with a dash and return what the fake bb received."
  (bb-agent-tests--with-fake dir
    (bb-agent-thread-send "thr_1" "--not an option")
    (bb-agent-tests--wait (lambda () (bb-agent-tests--file dir "message")))
    (let ((path (string-trim (bb-agent-tests--file dir "message.path"))))
      (bb-agent-tests--wait (lambda () (not (file-exists-p path))))
      (list (bb-agent-tests--file dir "message")
            (string-trim (bb-agent-tests--file dir "message.mode"))
            (file-exists-p path)))))

(defun bb-agent-tests--respond ()
  "Approve the pending interaction and return the call the fake bb received."
  (bb-agent-tests--with-fake dir
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "approve")))
      (bb-agent-thread-respond "thr_1"))
    (bb-agent-tests--wait (lambda () (string-match-p "interactions approve"
                                               (or (bb-agent-tests--file dir "calls") ""))))
    (car (seq-filter (lambda (line) (string-match-p "interactions approve" line))
                     (split-string (bb-agent-tests--file dir "calls") "\n")))))

(defun bb-agent-tests--spawn ()
  "Start a thread and return the prompt the fake bb received and the buffer."
  (bb-agent-tests--with-fake dir
    (with-temp-file (expand-file-name "log" dir)
      (insert "started\n"))
    (bb-agent-thread-spawn "proj_1" "host-a" "write a test")
    (bb-agent-tests--wait (lambda () (bb-agent--thread-buffers "thr_new")))
    (list (bb-agent-tests--file dir "prompt")
          (and (bb-agent--thread-buffers "thr_new") t))))

(defun bb-agent-tests--missing-commands ()
  "Open the thread list with missing commands and return what it shows."
  (let ((bb-agent-cli-command '("bb-agent-tests-no-such-bb"))
        (bb-agent-events-command '("bb-agent-tests-no-such-bb-events"))
        (inhibit-message t))
    (unwind-protect
        (progn
          (bb-agent)
          (let ((buffer (get-buffer bb-agent--thread-list-buffer-name)))
            (bb-agent-tests--wait (lambda () (not (buffer-local-value 'bb-agent--refresh-running buffer))))
            (list (and buffer t)
                  bb-agent--events-state
                  (and (string-match-p "bb-agent-tests-no-such-bb-events" bb-agent--events-detail) t))))
      (bb-agent-events-stop)
      (when (get-buffer bb-agent--thread-list-buffer-name)
        (kill-buffer bb-agent--thread-list-buffer-name)))))

(cort-deftest bb-agent/missing-commands
  '((:equal (bb-agent-tests--missing-commands) '(t stopped t))))

(cort-deftest bb-agent/list
  '((:equal (bb-agent-tests--list)
            '(("thr_2" "thr_1") connected "changes follow-changes --targets Kind=thread-list"))))

(cort-deftest bb-agent/list-refreshes-on-change
  '((:equal (let ((counts (bb-agent-tests--list-refreshes-on-change)))
              (list (= (nth 0 counts) (nth 1 counts))
                    (> (nth 2 counts) (nth 1 counts))))
            '(t t))))

(cort-deftest bb-agent/thread-follows-log
  '((:equal (bb-agent-tests--thread-follows-log)
            '("── User ──\nhello\n" "── User ──\nhello\n── Assistant ──\nhi\n"))))

(cort-deftest bb-agent/send
  '((:equal (bb-agent-tests--send) '("--not an option" "600" nil))))

(cort-deftest bb-agent/respond
  '((:equal (bb-agent-tests--respond) "thread interactions approve pint_1 thr_1")))

(cort-deftest bb-agent/spawn
  '((:equal (bb-agent-tests--spawn) '("write a test" t))))

;;; bb-agent-tests.el ends here
