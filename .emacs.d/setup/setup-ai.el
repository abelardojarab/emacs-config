;;; setup-ai.el --- AI commit messages and code questions  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Abelardo Jara-Berrocal

;; Author: Abelardo Jara-Berrocal <abelardojarab@gmail.com>
;; Keywords: convenience, tools, vc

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

;; Three things, the first two off one backend:
;;
;;   C-c C-a in a magit commit buffer or in `*jj describe*'
;;             -> write the commit message from the diff
;;   M-x my/ai-explain-region / my/ai-review-region
;;             -> ask about the code in front of you
;;   C-c i g   -> review-kit gate (and sweep, truth audit, churn) in a
;;             compilation buffer, from review-kit/editors/review-kit.el
;;
;; Code questions and commit messages carry the project's AGENTS.md and the
;; review-kit lenses for the buffer's language (`my/ai--with-instructions'),
;; so "review this" reviews against the same checklist the gate and the
;; coding agents use.  The lens choice mirrors review-kit/scripts/kit.py:
;; common for everything, cpp for C++ and headers, cpp+cuda for .cu/.cuh,
;; c+kernel inside a Linux tree (Kconfig and MAINTAINERS at the root).
;;
;; Backend, picked automatically by `my/ai--backend':
;;
;; * gptel, when it has a usable key.  gptel here reads it from auth-source
;;   for api.anthropic.com, so "installed" and "usable" are different
;;   questions -- `my/ai--gptel-usable-p' checks for the key rather than the
;;   package, otherwise every request would fail at the network layer with a
;;   message that does not mention the real problem.
;; * a headless Jetski turn otherwise, through `my/ai-jetski-runner': a script
;;   that takes the prompt on stdin and prints only the answer on stdout.
;;
;; Both are asynchronous.  A commit message takes a few seconds (a Jetski
;; turn about fifteen) and Emacs stays live throughout; the buffer is filled
;; in when the answer lands, so you can keep typing your own message and it
;; will simply be replaced.
;;
;; The prompt asks for the answer between two markers and `my/ai--extract'
;; pulls out what is between them, so a preamble or a stray status line
;; around the reply does not end up in the commit message.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'auth-source)

(defgroup my/ai nil
  "AI assistance for commits and code."
  :group 'tools
  :prefix "my/ai-")

(defcustom my/ai-backend nil
  "Which backend to use, or nil to pick the best available."
  :type '(choice (const :tag "Automatic" nil)
                 (const :tag "gptel"     gptel)
                 (const :tag "Jetski" jetski))
  :group 'my/ai)

(defcustom my/ai-jetski-runner
  (let ((p (expand-file-name "~/.local/share/jetski-run/jetski_run.py")))
    (and (file-readable-p p) p))
  "Script that runs one headless Jetski turn, or nil when there is none.
It reads the prompt on stdin, prints only the answer on stdout, and exits
non-zero with the reason on stderr when the turn fails."
  :type '(choice (const :tag "None" nil) file)
  :group 'my/ai)

(defcustom my/ai-jetski-model "opus"
  "Model passed to `my/ai-jetski-runner': an alias it knows, or a model id."
  :type 'string
  :group 'my/ai)

(defcustom my/ai-timeout 120
  "Seconds to wait for a reply before giving up."
  :type 'integer
  :group 'my/ai)

(defcustom my/ai-diff-limit 60000
  "Most diff characters to send.

A whole-repository commit runs to megabytes, which is slow, expensive and
worse at the job than the first part of the diff plus the file list."
  :type 'integer
  :group 'my/ai)

(defcustom my/ai-commit-instructions
  "You are writing a git/jj commit message for an experienced engineer.

Rules:
- Exactly two parts: a subject line, then a blank line, then ONE body line.
- Subject: imperative mood, no trailing period, at most 72 characters.
  Prefix with the touched area and a colon when one dominates, e.g.
  \"ide-layout: \" or \"c++: \".
- Body: one sentence saying WHY the change exists or what it fixes, not a
  restatement of the diff. No bullet points.
- Plain US English. No markdown, no code fences, no AI attribution,
  no \"Co-authored-by\", no emoji."
  "System instructions used when writing a commit message."
  :type 'string
  :group 'my/ai)

(declare-function gptel-request "gptel-request" (&optional prompt &rest keys))
(declare-function magit-toplevel "magit-git" (&optional directory))
(declare-function jj--root      "setup-jj" (&optional dir))
(declare-function jj--read      "setup-jj" (&rest args))
(defvar gptel-backend)


;;; Backend --------------------------------------------------------------------

(defun my/ai--gptel-usable-p ()
  "Whether gptel is present AND has a key it can actually use.

gptel is configured here to read the Anthropic key from auth-source.  A
gptel that loads but has no key fails at request time with a network
error that says nothing about the missing credential, so treat \"no
key\" as \"no gptel\" and fall through to the CLI."
  (and (or (featurep 'gptel) (locate-library "gptel"))
       (require 'gptel nil t)
       (or (getenv "ANTHROPIC_API_KEY")
           (ignore-errors
             (car (auth-source-search :host "api.anthropic.com" :max 1))))
       t))

(defun my/ai--backend ()
  "The backend to use, or nil if nothing is available."
  (or my/ai-backend
      (cond ((my/ai--gptel-usable-p) 'gptel)
            ((and my/ai-jetski-runner
                  (file-readable-p my/ai-jetski-runner))
             'jetski)
            (t nil))))

(defconst my/ai--begin "<<<ANSWER"
  "Opening marker the model is asked to wrap its answer in.")

(defconst my/ai--end "ANSWER>>>"
  "Closing marker the model is asked to wrap its answer in.")

(defun my/ai--strip-ansi (text)
  "Remove ANSI escape sequences from TEXT."
  (replace-regexp-in-string "\033\\[[0-9;?]*[a-zA-Z]" "" text))

(defun my/ai--extract (raw)
  "Pull the answer out of RAW, which may carry a CLI banner and colour."
  (let* ((clean (my/ai--strip-ansi raw))
         (start (string-search my/ai--begin clean)))
    (string-trim
     (if start
         (let* ((from (+ start (length my/ai--begin)))
                (stop (string-search my/ai--end clean from)))
           (substring clean from (or stop (length clean))))
       ;; No markers: drop a leading "> ..." banner line, if any, and hope.
       (replace-regexp-in-string "\\`\\(?:[ \t]*\n\\)*>[^\n]*\n" "" clean)))))

(defun my/ai--jetski (prompt callback)
  "Send PROMPT through one headless Jetski turn, calling CALLBACK with the answer."
  (let* ((buf (generate-new-buffer " *ai-jetski*"))
         ;; stderr on its own pipe: the runner prints its model and
         ;; conversation id there, which must not end up in the answer.
         ;; `ignore' keeps the pipe's own status line out of that text.
         (err (make-pipe-process :name "my-ai-stderr"
                                 :buffer (generate-new-buffer " *ai-jetski-err*")
                                 :noquery t
                                 :sentinel #'ignore))
         (proc (make-process
                :name "my-ai"
                :buffer buf
                :stderr err
                :noquery t
                :connection-type 'pipe
                :command (list (or (executable-find "python3") "python3")
                               my/ai-jetski-runner
                               "--model" my/ai-jetski-model
                               ;; Answers only: no file writes, CL or chat changes.
                               "--profile" "read-only"
                               "--cwd" (expand-file-name default-directory)
                               "--timeout" (number-to-string my/ai-timeout)
                               ;; Recorded, so the conversation is deleted later
                               ;; with the other automation conversations.
                               "--source" "emacs-ai"
                               "--title" "Emacs AI")
                :sentinel
                (lambda (proc _event)
                  (unless (process-live-p proc)
                    ;; stderr is a separate pipe, which can still hold the
                    ;; last lines when this runs: read it a moment later.
                    (run-at-time 0.2 nil #'my/ai--jetski-finish
                                 proc err callback))))))
    ;; The prompt goes in on stdin, which keeps a large diff off the command
    ;; line; closing stdin is what starts the turn.
    (process-send-string proc prompt)
    (process-send-eof proc)
    ;; The runner ends the turn itself after `my/ai-timeout'.  This is the
    ;; backstop for a runner that hangs before it gets that far.
    (run-with-timer (+ my/ai-timeout 30) nil
                    (lambda ()
                      (when (process-live-p proc)
                        (message "AI: timed out after %ds" my/ai-timeout)
                        (delete-process proc))))
    proc))

(defun my/ai--jetski-finish (proc err callback)
  "Pass the answer of the finished runner PROC to CALLBACK.
When PROC failed, report the first line it wrote to the stderr pipe ERR,
which is where the runner states the reason."
  (let ((raw (with-current-buffer (process-buffer proc) (buffer-string)))
        (why (with-current-buffer (process-buffer err)
               (string-trim (buffer-string)))))
    (kill-buffer (process-buffer proc))
    (kill-buffer (process-buffer err))
    (delete-process err)
    (if (zerop (process-exit-status proc))
        (funcall callback (my/ai--extract raw))
      (message "AI: Jetski run failed (exit %d): %s"
               (process-exit-status proc)
               (or (car (split-string why "\n" t))
                   "no reason given")))))

(defun my/ai--gptel (prompt system callback)
  "Send PROMPT with SYSTEM through gptel, calling CALLBACK with the answer."
  (gptel-request prompt
    :system system
    :callback (lambda (response info)
                (if (stringp response)
                    (funcall callback (my/ai--extract response))
                  (message "AI: gptel request failed (%s)"
                           (plist-get info :status))))))

(defun my/ai-request (prompt system callback)
  "Ask the available backend PROMPT under SYSTEM; call CALLBACK with the text."
  (pcase (my/ai--backend)
    ('gptel     (my/ai--gptel prompt system callback))
    ('jetski    (my/ai--jetski
                 ;; The runner has no system-prompt argument, so fold the
                 ;; instructions in and ask for delimiters we can find again.
                 (format "%s\n\nWrap your entire answer between %s and %s.\n\n%s"
                         system my/ai--begin my/ai--end prompt)
                 callback))
    (_ (user-error
        "No AI backend: gptel has no key and no Jetski runner was found"))))


;;; Commit messages ------------------------------------------------------------

(defun my/ai--shell (&rest args)
  "Run ARGS and return stdout, or nil when the command fails."
  (with-temp-buffer
    (when (zerop (apply #'call-process (car args) nil (list t nil) nil (cdr args)))
      (buffer-string))))

(defun my/ai-commit--context ()
  "Return (LABEL . DIFF) describing what is about to be committed.

Looks at jj first: in a jj workspace there is usually a .git directory
too, and asking git about it produces a diff of the wrong thing."
  (let ((default-directory (or (and (fboundp 'jj--root) (jj--root))
                               default-directory)))
    (cond
     ((and (fboundp 'jj--root) (jj--root))
      (cons "jj working copy"
            (or (my/ai--shell "jj" "--ignore-working-copy" "diff" "--git")
                "")))
     (t
      (let ((staged (my/ai--shell "git" "diff" "--cached")))
        (if (and staged (not (string-empty-p (string-trim staged))))
            (cons "staged changes" staged)
          (cons "unstaged changes"
                (or (my/ai--shell "git" "diff") ""))))))))

(defun my/ai-commit--prompt ()
  "The prompt describing the pending change, or nil when there is none."
  (pcase-let ((`(,label . ,diff) (my/ai-commit--context)))
    (when (string-empty-p (string-trim (or diff "")))
      (user-error "Nothing to describe: no %s" label))
    (let* ((files (or (my/ai--shell "sh" "-c"
                                    "git diff --cached --name-only 2>/dev/null || true")
                      ""))
           (trimmed (if (> (length diff) my/ai-diff-limit)
                        (concat (substring diff 0 my/ai-diff-limit)
                                "\n\n[diff truncated]\n")
                      diff)))
      (format "Write the commit message for these %s.\n\nFiles:\n%s\n\nDiff:\n%s"
              label (if (string-empty-p files) "(see diff)" files) trimmed))))

(defun my/ai-commit--replace (message)
  "Put MESSAGE at the top of the current commit buffer.

In a magit commit buffer everything from point-min to the first comment
line is the message; in `*jj describe*' the whole buffer is."
  (save-excursion
    (goto-char (point-min))
    (let ((end (if (derived-mode-p 'git-commit-mode)
                   (or (save-excursion
                         (when (re-search-forward "^#" nil t)
                           (line-beginning-position)))
                       (point-max))
                 (point-max))))
      (delete-region (point-min) end)
      (goto-char (point-min))
      (insert (string-trim message) "\n")
      (when (derived-mode-p 'git-commit-mode) (insert "\n")))))

;;;###autoload
(defun my/ai-commit-message ()
  "Write this commit's message from its diff, using the available AI backend."
  (interactive)
  (let ((prompt (my/ai-commit--prompt))
        (target (current-buffer)))
    (message "AI: writing a commit message via %s..." (my/ai--backend))
    (my/ai-request
     prompt (my/ai--with-instructions my/ai-commit-instructions 'none)
     (lambda (answer)
       (if (not (buffer-live-p target))
           (message "AI: commit buffer is gone; message was:\n%s" answer)
         (with-current-buffer target
           (my/ai-commit--replace answer))
         (message "AI: commit message written"))))))


;;; Review kit -----------------------------------------------------------------

(defconst my/ai--code-instructions
  "You are a careful senior engineer reviewing a colleague's code.
Be concrete and brief. Prefer naming the specific line or construct over
general advice. Plain US English, no markdown headings, no emoji."
  "System instructions for the code questions below.")

(defcustom my/ai-review-kit-home
  (or (getenv "REVIEWKIT_HOME")
      (let ((p (expand-file-name "~/workspace/configfiles/review-kit")))
        (and (file-directory-p p) p)))
  "The review-kit directory (scripts/, lenses/, editors/), or nil."
  :type '(choice (const :tag "None" nil) directory)
  :group 'my/ai)

(defcustom my/ai-use-review-kit t
  "Whether code questions carry AGENTS.md and the review-kit lenses.

Off, the prompts are what they were before the kit existed; on, a review
is judged against the same lenses as the pre-push gate."
  :type 'boolean
  :group 'my/ai)

(defvar review-kit-home)
(declare-function review-kit-gate         "review-kit" ())
(declare-function review-kit-sweep-staged "review-kit" ())
(declare-function review-kit-sweep-commit "review-kit" ())
(declare-function review-kit-truth-audit  "review-kit" ())
(declare-function review-kit-stack-churn  "review-kit" ())
(declare-function review-kit-local-review "review-kit" ())

(use-package review-kit
  :if (and my/ai-review-kit-home
           (file-exists-p (expand-file-name "editors/review-kit.el"
                                            my/ai-review-kit-home)))
  :load-path (lambda () (expand-file-name "editors/" my/ai-review-kit-home))
  :commands (review-kit-gate
             review-kit-sweep-staged
             review-kit-sweep-commit
             review-kit-truth-audit
             review-kit-stack-churn
             review-kit-local-review)
  :init (setq review-kit-home my/ai-review-kit-home))

(defun my/ai--project-root ()
  "The project root for the current buffer: jj, then projectile, then .git."
  (or (and (fboundp 'jj--root) (ignore-errors (jj--root)))
      (and (fboundp 'projectile-project-root)
           (ignore-errors (projectile-project-root)))
      (locate-dominating-file default-directory ".git")
      default-directory))

(defun my/ai--kernel-tree-p (root)
  "Whether ROOT is a Linux kernel tree, as review-kit decides it."
  (and root
       (file-exists-p (expand-file-name "Kconfig" root))
       (file-exists-p (expand-file-name "MAINTAINERS" root))))

(defun my/ai--lenses-for-buffer ()
  "Lens directory names for this buffer: \"common\" plus its language.

Decided by the file extension first, as review-kit/scripts/kit.py does,
and by the major mode for a buffer without a file."
  (let* ((ext (downcase (or (file-name-extension (or (buffer-file-name) ""))
                            "")))
         (kernel (my/ai--kernel-tree-p (my/ai--project-root)))
         (langs
          (cond ((member ext '("cu" "cuh")) '("cpp" "cuda"))
                ((equal ext "c") (if kernel '("c" "kernel") '("c")))
                ((equal ext "h") (if kernel '("c" "kernel") '("cpp")))
                ((member ext '("cc" "cpp" "cxx" "c++" "hh" "hpp" "hxx" "inl"))
                 '("cpp"))
                ((equal ext "go") '("go"))
                ((equal ext "proto") '("protobuf"))
                ((member ext '("py" "pyi")) '("python"))
                ((member ext '("ts" "tsx" "mts" "cts")) '("typescript"))
                ((derived-mode-p 'c++-mode 'c++-ts-mode) '("cpp"))
                ((derived-mode-p 'c-mode 'c-ts-mode)
                 (if kernel '("c" "kernel") '("c")))
                ((derived-mode-p 'go-mode 'go-ts-mode) '("go"))
                ((derived-mode-p 'python-mode 'python-ts-mode) '("python"))
                ((derived-mode-p 'typescript-mode 'typescript-ts-mode
                                 'tsx-ts-mode)
                 '("typescript"))
                (t nil))))
    (cons "common" langs)))

(defun my/ai--file-text (path)
  "Contents of PATH as a string."
  (with-temp-buffer
    (insert-file-contents path)
    (buffer-string)))

(defun my/ai--lens-text (names)
  "The lens files under NAMES, each behind a `### dir/file' line, or nil."
  (when my/ai-review-kit-home
    (let (parts)
      (dolist (name names)
        (let ((dir (expand-file-name (concat "lenses/" name)
                                     my/ai-review-kit-home)))
          (when (file-directory-p dir)
            (dolist (file (directory-files dir t "\\.md\\'"))
              (push (format "### %s/%s\n%s" name (file-name-nondirectory file)
                            (string-trim (my/ai--file-text file)))
                    parts)))))
      (and parts (string-join (nreverse parts) "\n\n")))))

(defun my/ai--project-instructions ()
  "The project's AGENTS.md (else CLAUDE.md) behind a heading, or nil."
  (let ((root (my/ai--project-root)))
    (seq-some (lambda (name)
                (let ((path (expand-file-name name root)))
                  (and (file-readable-p path)
                       (format "### %s\n%s" name
                               (string-trim (my/ai--file-text path))))))
              '("AGENTS.md" "CLAUDE.md"))))

(defun my/ai--with-instructions (system &optional lenses)
  "SYSTEM followed by the project's AGENTS.md and the review-kit LENSES.

LENSES is a list of lens directory names; nil means the lenses for this
buffer, and the symbol `none' adds AGENTS.md only, which is what a commit
message or an explanation needs.  Returns SYSTEM unchanged when
`my/ai-use-review-kit' is off or nothing was found."
  (if (not my/ai-use-review-kit)
      system
    (let ((extra (delq nil (list (my/ai--project-instructions)
                                 (my/ai--lens-text
                                  (cond ((eq lenses 'none) nil)
                                        (lenses lenses)
                                        (t (my/ai--lenses-for-buffer))))))))
      (if (null extra)
          system
        (concat system
                "\n\nFollow the project instructions and review lenses below. "
                "Where they conflict with the repository's own contributor "
                "rules, the repository wins; say so instead of picking "
                "silently.\n\n"
                (string-join extra "\n\n"))))))

(defun my/ai-review-kit-directive ()
  "gptel directive: the code-review instructions plus this buffer's lenses.

Select it in a gptel buffer with `gptel-menu' (the directive is named
review-kit); it is evaluated per request, so it follows the buffer."
  (my/ai--with-instructions my/ai--code-instructions))

(defvar gptel-directives)
(with-eval-after-load 'gptel
  (unless (assq 'review-kit gptel-directives)
    (add-to-list 'gptel-directives
                 (cons 'review-kit #'my/ai-review-kit-directive) t)))


;;; Asking about code ----------------------------------------------------------

(defun my/ai--region-or-defun ()
  "Return (DESCRIPTION . TEXT) for the region, or the surrounding defun."
  (if (use-region-p)
      (cons (format "%s lines %d-%d"
                    (or (buffer-file-name) (buffer-name))
                    (line-number-at-pos (region-beginning))
                    (line-number-at-pos (region-end)))
            (buffer-substring-no-properties (region-beginning) (region-end)))
    (save-excursion
      (let ((beg (progn (beginning-of-defun) (point)))
            (end (progn (end-of-defun) (point))))
        (cons (format "%s (enclosing definition)"
                      (or (buffer-file-name) (buffer-name)))
              (buffer-substring-no-properties beg end))))))

(defun my/ai--show (title text)
  "Show TEXT under TITLE in the AI output buffer."
  (let ((buf (get-buffer-create "*ai*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize (concat title "\n") 'face 'bold))
        (insert (propertize (make-string (min 72 (length title)) ?-) 'face 'shadow)
                "\n\n")
        (insert text "\n"))
      (goto-char (point-min))
      (special-mode))
    (display-buffer buf)))

(defun my/ai--ask-about-code (question title &optional with-lenses)
  "Ask QUESTION about the region or defun and show the reply under TITLE.

With WITH-LENSES, the system prompt carries the review-kit lenses for this
buffer; AGENTS.md is always included when the project has one."
  (pcase-let ((`(,what . ,code) (my/ai--region-or-defun)))
    (when (string-empty-p (string-trim code))
      (user-error "Nothing selected and no enclosing definition"))
    (message "AI: asking %s..." (my/ai--backend))
    (my/ai-request
     (format "%s\n\nThis is %s, in %s:\n\n%s"
             question what (symbol-name major-mode) code)
     (my/ai--with-instructions my/ai--code-instructions
                               (if with-lenses nil 'none))
     (lambda (answer) (my/ai--show title answer)))))

;;;###autoload
(defun my/ai-explain-region ()
  "Explain the region, or the definition around point."
  (interactive)
  (my/ai--ask-about-code
   "Explain what this does, and call out anything surprising about it."
   "AI: explanation"))

;;;###autoload
(defun my/ai-review-region ()
  "Review the region, or the definition around point, for problems."
  (interactive)
  (my/ai--ask-about-code
   (concat "Review this for real defects: bugs, wrong edge cases, "
           "performance traps, misuse of the language or its libraries. "
           "If you find nothing serious, say so rather than inventing nits. "
           "Judge against the review lenses below where they apply, and name "
           "the lens item a finding comes from.")
   "AI: review" t))

;;;###autoload
(defun my/ai-suggest-improvement ()
  "Suggest how to improve the region, or the definition around point."
  (interactive)
  (my/ai--ask-about-code
   (concat "Suggest the two or three highest-value improvements, most "
           "important first. Show the changed code for each.")
   "AI: suggestions" t))


;;; Wiring ---------------------------------------------------------------------

;; magit's commit buffer.
(with-eval-after-load 'git-commit
  (when (boundp 'git-commit-mode-map)
    (define-key git-commit-mode-map (kbd "C-c C-a") #'my/ai-commit-message)))

;; `jj-describe' builds its buffer with `local-set-key' rather than a real
;; mode map, so there is no keymap to extend -- bind into the buffer once it
;; exists instead.
(with-eval-after-load 'setup-jj
  (advice-add 'jj-describe :after
              (lambda (&rest _)
                (let ((buf (get-buffer "*jj describe*")))
                  (when buf
                    (with-current-buffer buf
                      (local-set-key (kbd "C-c C-a") #'my/ai-commit-message)
                      (setq-local header-line-format
                                  (concat (or header-line-format "")
                                          "  C-c C-a AI message"))))))
              '((name . my/ai-bind-in-jj-describe))))

(with-eval-after-load 'setup-jj
  (when (boundp 'jj-command-table)
    (dolist (entry '(("ai: write this commit message"   . my/ai-commit-message)
                     ("ai: explain region or defun"     . my/ai-explain-region)
                     ("ai: review region or defun"      . my/ai-review-region)
                     ("ai: suggest improvements"        . my/ai-suggest-improvement)))
      (unless (rassq (cdr entry) jj-command-table)
        (setq jj-command-table (append jj-command-table (list entry)))))))

;; C-c i, not C-c a: `setup-cursor' already binds C-c a to
;; `mc/mark-all-like-this'.
(defvar my/ai-map (make-sparse-keymap) "Keymap for the AI commands.")
(define-key my/ai-map (kbd "c") #'my/ai-commit-message)
(define-key my/ai-map (kbd "e") #'my/ai-explain-region)
(define-key my/ai-map (kbd "r") #'my/ai-review-region)
(define-key my/ai-map (kbd "s") #'my/ai-suggest-improvement)
;; review-kit checks, each in a compilation buffer (`next-error' jumps).
(define-key my/ai-map (kbd "g") #'review-kit-gate)
(define-key my/ai-map (kbd "w") #'review-kit-sweep-staged)
(define-key my/ai-map (kbd "t") #'review-kit-truth-audit)
(define-key my/ai-map (kbd "h") #'review-kit-stack-churn)
(define-key my/ai-map (kbd "l") #'review-kit-local-review)
(global-set-key (kbd "C-c i") my/ai-map)

(provide 'setup-ai)
;;; setup-ai.el ends here
