;;; bb-agent.el --- Follow and drive bb agent threads  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Version: 0.1.0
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
;; the agent IDE that runs coding agents in threads, meant to be used
;; the way the bb GUI is used.  It treats bb as a headless component:
;; actions are calls to the `bb' CLI, and live updates come from
;; `bb-events' (https://github.com/conao3/ts-bb-events), which pushes the
;; server's change notifications and each thread's events as JSON lines.
;; Allowing a command or file change for the session also goes through
;; `bb-events', since the `bb' CLI has no command for it.
;;
;; M-x bb-agent lists the threads, as the GUI's sidebar does.  RET opens
;; a thread: its conversation streams in as the agent works, the work
;; between messages folds into summary lines (TAB opens them), and a
;; pending approval or question shows as a card with buttons.  The
;; composer below the conversation sends messages with the model,
;; reasoning, permission mode and Plan of your choice.  `+' starts a
;; new thread.

;;; Code:

(require 'bb-agent-core)
(require 'bb-agent-timeline)
(require 'bb-agent-compose)
(require 'bb-agent-thread)
(require 'bb-agent-list)

;;;###autoload
(defun bb-agent ()
  "List the bb threads and follow them, as the bb GUI's sidebar does."
  (interactive)
  (bb-agent-check-events-version)
  (bb-agent-list))

(provide 'bb-agent)

;;; bb-agent.el ends here
