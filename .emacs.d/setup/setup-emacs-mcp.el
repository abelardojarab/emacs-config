;;; setup-emacs-mcp.el --- Let AI agents use this Emacs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Abelardo Jara-Berrocal

;; Author: Abelardo Jara-Berrocal <abelardojarab@gmail.com>
;; Keywords: tools

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; github.com/rhblind/emacs-mcp-server, copied into .emacs.d/emacs-mcp-server
;; at commit 6509202 (2026-11-10).  It listens on a socket that only this user
;; can open; stack/emacs-mcp in the configfiles repository serves that to the
;; agents, with a token.
;;
;; eval-elisp runs Lisp as this user.  The package's list of blocked functions
;; is left as it comes, find-file included.  It stops slips, not intent:
;; (funcall (intern "delete-file") f) gets past it.
;; To cut the agents off: M-x mcp-server-stop.

;;; Code:

(defun my/mcp-allow-quit--advice (orig &rest args)
  "Call ORIG with ARGS so that \\[keyboard-quit] stops it.
Emacs handles the agents' requests in a process filter, where quitting
is off: without this, Lisp that never ends would hang Emacs for good."
  (condition-case nil
      (let ((inhibit-quit nil))
        (apply orig args))
    (quit (error "The user stopped this with C-g"))))

(use-package mcp-server
  :load-path (lambda () (expand-file-name "emacs-mcp-server/" user-emacs-directory))
  ;; Only the daemon: a second Emacs would take the socket over.
  :if (daemonp)
  :demand t
  :init (progn
          (setq mcp-server-socket-directory (concat (file-name-as-directory
                                                     my/emacs-cache-dir)
                                                    "mcp/"))
          (make-directory mcp-server-socket-directory t)
          (set-file-modes mcp-server-socket-directory #o700))
  :config (progn
            (advice-add 'mcp-server-security--execute-with-limits
                        :around #'my/mcp-allow-quit--advice)
            (mcp-server-start-unix)))

(provide 'setup-emacs-mcp)
;;; setup-emacs-mcp.el ends here
