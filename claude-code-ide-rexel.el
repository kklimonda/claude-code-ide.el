;;; claude-code-ide-rexel.el --- Rex terminal backend for Claude Code IDE  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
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

;; The `rexel' value of `claude-code-ide-terminal-backend' runs Claude
;; Code in a terminal block of a Rex server (https://www.superlogical.com/rex)
;; and shows it with rexel, a Rex client built on ghostel.  The CLI then
;; keeps running when Emacs exits or crashes.
;;
;; Each instance gets a Rex session of its own, made with `rex new' and
;; labelled with the instance's session ID.  rexel shows its block as a
;; ghostel buffer, so the ghostel code paths of claude-code-ide (input,
;; key bindings, the reflow guard) apply to it unchanged.
;;
;; The CLI runs on the Rex server, so Emacs has no process of its own for
;; it.  A local `rex wait BLOCK' stands in for one: it ends when the CLI
;; exits, which runs the instance's sentinel as for a local process.  A
;; small shell wrapper ends the waiter when Emacs goes away, also when
;; Emacs is killed, so no waiter outlives it.
;;
;; Only this machine's Rex server is supported.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'claude-code-ide-debug)

(defvar rexel-undoable-close)
(defvar rexel-kill-buffer-action)
(defvar rexel-program)

(declare-function rexel-connect "rexel" (host &optional callback))
(declare-function rexel-show-block "rexel" (host session-id block-id &optional action))
(declare-function rexel-block-buffer "rexel" (block-id))
(declare-function rexel--program "rexel" ())

(defgroup claude-code-ide-rexel nil
  "Rex terminal backend for Claude Code IDE."
  :group 'claude-code-ide)

(defcustom claude-code-ide-rexel-attach-timeout 10
  "Seconds to wait for rexel to show a new Claude Code block.
Starting an instance fails, and closes its Rex session, when rexel has
not made a buffer for the block by then."
  :type 'number
  :group 'claude-code-ide-rexel)

(defconst claude-code-ide-rexel--waiter-script
  (concat "exec 3<&0; "
          "\"$0\" wait \"$1\" & w=$!; "
          "( read -r _ <&3; kill $w 2>/dev/null ) & c=$!; "
          "wait $w; s=$?; kill $c 2>/dev/null; exit $s")
  "Shell script that runs `rex wait' and ends it when Emacs goes away.
Called with the rex program as $0 and the block ID as $1.  Standard
input is a pipe from Emacs: when Emacs closes it, also by dying, the
reader ends the waiter.  The script exits with the waiter's status.")

(defvar-local claude-code-ide-rexel--instance-buffer nil
  "Non-nil in a rexel block buffer that shows a Claude Code instance.")

(defvar-local claude-code-ide-rexel--waiter nil
  "The process that stands in for the CLI of the instance in this buffer.")

(defun claude-code-ide-rexel-available-p ()
  "Return non-nil if rexel can be loaded."
  (or (featurep 'rexel) (require 'rexel nil t)))

(defun claude-code-ide-rexel--program ()
  "Return the path of the rex program, or signal a `user-error'."
  (or (and (fboundp 'rexel--program) (rexel--program))
      (executable-find (or (bound-and-true-p rexel-program) "rex"))
      (user-error "The rex program was not found.  Install Rex or set `rexel-program'")))

(defun claude-code-ide-rexel--new-args (label working-dir env-vars command)
  "Return the `rex new' arguments for a block that runs COMMAND.
LABEL names the Rex session, WORKING-DIR is the block's directory,
ENV-VARS a list of NAME=VALUE strings and COMMAND a shell command line.
The shell exports ENV-VARS again before COMMAND, as Rex sets some
variables itself, such as TERM_PROGRAM, over the ones given to it."
  (append (list "new" "--json" label "--cwd" (expand-file-name working-dir))
          (mapcan (lambda (var) (list "--env" var)) env-vars)
          (list "--" "/bin/sh" "-c"
                (concat (claude-code-ide-rexel--export-script env-vars) command))))

(defun claude-code-ide-rexel--export-script (env-vars)
  "Return shell commands that export ENV-VARS, NAME=VALUE strings.
Each command ends in a semicolon.  Return \"\" for no ENV-VARS."
  (mapconcat (lambda (var)
               (let ((pos (string-search "=" var)))
                 (format "export %s=%s; " (substring var 0 pos)
                         (shell-quote-argument (substring var (1+ pos))))))
             env-vars ""))

(defun claude-code-ide-rexel--run-rex (rex args)
  "Run REX with ARGS and return its parsed JSON output.
Signal an error with rex's output when it fails."
  (with-temp-buffer
    (let ((status (apply #'call-process rex nil t nil args)))
      (unless (eq status 0)
        (error "Command rex %s failed (%s): %s"
               (car args) status (string-trim (buffer-string))))
      (json-parse-string (buffer-string) :object-type 'alist))))

(defun claude-code-ide-rexel--created-ids (result)
  "Return (SESSION-ID . BLOCK-ID) of the session `rex new' made.
RESULT is the parsed JSON output of `rex new --json'."
  (let* ((session-id (alist-get 'session_id result))
         (window (let ((windows (alist-get 'initial_windows result)))
                   (and (> (length windows) 0) (aref windows 0))))
         (blocks (and window (alist-get 'block_ids window)))
         (block-id (and blocks (> (length blocks) 0) (aref blocks 0))))
    (unless (and (stringp session-id) (stringp block-id))
      (error "Unexpected output of rex new: %S" result))
    (cons session-id block-id)))

(defun claude-code-ide-rexel--kill-session (rex session-id)
  "Destroy the Rex session SESSION-ID with REX, ignoring failures."
  (ignore-errors (call-process rex nil nil nil "kill" session-id)))

(defun claude-code-ide-rexel--await-buffer (session-id block-id)
  "Show block BLOCK-ID of SESSION-ID with rexel and return its buffer.
The block is shown in no window.  Return nil when rexel has made no
buffer for it within `claude-code-ide-rexel-attach-timeout' seconds."
  (let ((deadline (+ (float-time) claude-code-ide-rexel-attach-timeout))
        buffer)
    (rexel-connect nil (lambda ()
                         (rexel-show-block nil session-id block-id
                                           '(display-buffer-no-window
                                             (allow-no-window . t)))))
    (while (and (not (setq buffer (rexel-block-buffer block-id)))
                (< (float-time) deadline))
      (accept-process-output nil 0.05))
    buffer))

(defun claude-code-ide-rexel--start-waiter (rex block-id)
  "Start the process that stands in for the CLI in block BLOCK-ID.
REX is the rex program.  The process ends when the block's program
exits or closes, and when Emacs goes away."
  (make-process :name (format "claude-rex-wait<%s>" block-id)
                :command (list "/bin/sh" "-c" claude-code-ide-rexel--waiter-script
                               rex block-id)
                :connection-type 'pipe
                :noquery t))

(defun claude-code-ide-rexel-show-terminal (buffer-name session-id block-id)
  "Show block BLOCK-ID of Rex session SESSION-ID and return (BUFFER . PROCESS).
BUFFER is rexel's buffer for the block, renamed to BUFFER-NAME.  PROCESS
stands in for the CLI: it ends when the block's program does, and has
the Rex IDs (SESSION-ID . BLOCK-ID) as its `claude-code-ide-rexel-ids'
property.  Signal an error when rexel shows no buffer in time."
  (let ((rex (claude-code-ide-rexel--program))
        (buffer (claude-code-ide-rexel--await-buffer session-id block-id)))
    (unless buffer
      (error "Rexel showed no buffer for Rex block %s within %s seconds"
             block-id claude-code-ide-rexel-attach-timeout))
    (with-current-buffer buffer
      (rename-buffer buffer-name t)
      ;; Stopping an instance kills its buffer: close the block at once,
      ;; without keeping it for `rexel-undo-close', so the CLI ends with
      ;; the instance.
      (setq-local rexel-kill-buffer-action 'close)
      (setq-local rexel-undoable-close nil)
      (setq claude-code-ide-rexel--instance-buffer t))
    (let ((process (claude-code-ide-rexel--start-waiter rex block-id)))
      (process-put process 'claude-code-ide-rexel-ids (cons session-id block-id))
      (with-current-buffer buffer
        (setq claude-code-ide-rexel--waiter process))
      (cons buffer process))))

(defun claude-code-ide-rexel-create-terminal (buffer-name working-dir command env-vars label)
  "Run COMMAND in a new Rex session and return (BUFFER . PROCESS).
See `claude-code-ide-rexel-show-terminal' for BUFFER, BUFFER-NAME and
PROCESS.  WORKING-DIR is the block's directory, ENV-VARS a list of
NAME=VALUE strings set in the block, and LABEL the Rex session's label.
When the block cannot be shown, the session is destroyed and an error is
signaled."
  (unless (claude-code-ide-rexel-available-p)
    (user-error "The package rexel is not installed.  Please install rexel or change `claude-code-ide-terminal-backend'"))
  (when (file-remote-p working-dir)
    (user-error "The rexel backend runs Claude Code on this machine's Rex server; %s is remote"
                working-dir))
  (let* ((rex (claude-code-ide-rexel--program))
         (ids (claude-code-ide-rexel--created-ids
               (claude-code-ide-rexel--run-rex
                rex (claude-code-ide-rexel--new-args label working-dir env-vars command)))))
    (claude-code-ide-debug "Rex session %s, block %s" (car ids) (cdr ids))
    (condition-case err
        (claude-code-ide-rexel-show-terminal buffer-name (car ids) (cdr ids))
      ((error quit)
       (claude-code-ide-rexel--kill-session rex (car ids))
       (signal (car err) (cdr err))))))

;;; Instances that outlive Emacs

(defun claude-code-ide-rexel--keep-block (buffer)
  "Make killing BUFFER, an instance's block buffer, keep its block running."
  (with-current-buffer buffer
    (setq-local rexel-kill-buffer-action 'keep)))

(defun claude-code-ide-rexel--keep-all-blocks ()
  "Keep the blocks of all instances running, for `kill-emacs-hook'.
The instances then outlive Emacs, and `claude-code-ide-rexel-reattach'
connects the next Emacs to them."
  (dolist (buffer (buffer-list))
    (when (buffer-local-value 'claude-code-ide-rexel--instance-buffer buffer)
      (claude-code-ide-rexel--keep-block buffer))))

;; Runs before the session cleanup of claude-code-ide, which kills the
;; instances' buffers
(add-hook 'kill-emacs-hook #'claude-code-ide-rexel--keep-all-blocks -90)

;;;###autoload
(defun claude-code-ide-rexel-detach (&optional buffer)
  "Disconnect Emacs from the instance shown in BUFFER, leaving it running.
BUFFER defaults to the current buffer.  The buffer is killed and the
instance keeps running in Rex; `claude-code-ide-rexel-reattach'
connects Emacs to it again."
  (interactive)
  (let ((buffer (or buffer (current-buffer))))
    (unless (buffer-local-value 'claude-code-ide-rexel--instance-buffer buffer)
      (user-error "%s does not show a Claude Code instance running in Rex"
                  (buffer-name buffer)))
    (let ((waiter (buffer-local-value 'claude-code-ide-rexel--waiter buffer)))
      (claude-code-ide-rexel--keep-block buffer)
      (let ((kill-buffer-query-functions nil))
        (kill-buffer buffer))
      (when (process-live-p waiter)
        (delete-process waiter)))))

(defcustom claude-code-ide-rexel-state-file
  (locate-user-emacs-file "claude-code-ide-rexel.eld")
  "File that records the instances running in Rex.
`claude-code-ide-rexel-reattach' reads it to connect Emacs to instances
again after Emacs restarted."
  :type 'file
  :group 'claude-code-ide-rexel)

(defun claude-code-ide-rexel--read-state ()
  "Return the instances recorded in `claude-code-ide-rexel-state-file'.
Each is a plist; see `claude-code-ide-rexel-record-session'."
  (when (file-readable-p claude-code-ide-rexel-state-file)
    (with-temp-buffer
      (insert-file-contents claude-code-ide-rexel-state-file)
      (condition-case nil
          (let ((state (read (current-buffer))))
            (and (listp state) state))
        (error nil)))))

(defun claude-code-ide-rexel--write-state (entries)
  "Write ENTRIES to `claude-code-ide-rexel-state-file'."
  (let ((print-length nil)
        (print-level nil))
    (with-temp-file claude-code-ide-rexel-state-file
      (insert ";; Claude Code instances running in Rex  -*- mode: lisp-data -*-\n")
      (prin1 entries (current-buffer))
      (insert "\n"))))

(defun claude-code-ide-rexel-record-session (process info)
  "Record the instance whose stand-in process is PROCESS.
INFO is a plist with :session-id, :directory, :port, :tools-port,
:instance-name and :buffer-name.  The Rex IDs are taken from PROCESS.
An earlier record with the same :session-id is replaced."
  (when-let* ((ids (process-get process 'claude-code-ide-rexel-ids)))
    (let ((entry (append info (list :rex-session (car ids) :rex-block (cdr ids)
                                    :started (format-time-string "%F %T")))))
      (condition-case err
          (claude-code-ide-rexel--write-state
           (cons entry
                 (cl-remove (plist-get info :session-id)
                            (claude-code-ide-rexel--read-state)
                            :key (lambda (e) (plist-get e :session-id))
                            :test #'equal)))
        (error (message "claude-code-ide: cannot record Rex instance: %s"
                        (error-message-string err)))))))

(defun claude-code-ide-rexel--live-sessions ()
  "Return the IDs of the sessions of this machine's Rex server."
  (let ((result (claude-code-ide-rexel--run-rex
                 (claude-code-ide-rexel--program) '("ls" "--json"))))
    (delq nil (mapcar (lambda (s) (alist-get 'session_id s))
                      (alist-get 'sessions result)))))

(defun claude-code-ide-rexel--process-environments ()
  "Return the command lines with environment of this user's processes.
Return nil where they cannot be read: only macOS and GNU/Linux are
supported."
  (cond
   ((eq system-type 'darwin)
    (process-lines "ps" "-E" "-ww" "-U" (number-to-string (user-uid))
                   "-o" "command="))
   ((eq system-type 'gnu/linux)
    (delq nil (mapcar (lambda (file)
                        (ignore-errors
                          (with-temp-buffer
                            (insert-file-contents-literally file)
                            (subst-char-in-region (point-min) (point-max) 0 ?\s)
                            (buffer-string))))
                      (file-expand-wildcards "/proc/[0-9]*/environ"))))))

(defun claude-code-ide-rexel--cli-running-p (port environments)
  "Return non-nil if one of ENVIRONMENTS has the IDE port PORT.
ENVIRONMENTS is the result of `claude-code-ide-rexel--process-environments'.
A process with CLAUDE_CODE_SSE_PORT=PORT in its environment is the CLI
of the instance on PORT, or a program it started.  With no ENVIRONMENTS
to go by, assume it is running."
  (or (null environments)
      (let ((re (format "\\(?:^\\| \\)CLAUDE_CODE_SSE_PORT=%d\\(?: \\|$\\)" port)))
        (seq-some (lambda (line) (string-match-p re line)) environments))))

(defun claude-code-ide-rexel-orphans (live-session-ids)
  "Return the recorded instances that Emacs can connect to again.
Those are the instances whose Rex session still exists, whose session
ID is not in LIVE-SESSION-IDS, the instances Emacs runs, and whose CLI
still runs.  Records of instances that are gone are dropped from
`claude-code-ide-rexel-state-file'."
  (let* ((entries (claude-code-ide-rexel--read-state))
         (rex-sessions (claude-code-ide-rexel--live-sessions))
         (environments (ignore-errors (claude-code-ide-rexel--process-environments)))
         (kept nil)
         (orphans nil))
    (dolist (entry entries)
      (when (and (member (plist-get entry :rex-session) rex-sessions)
                 (claude-code-ide-rexel--cli-running-p
                  (plist-get entry :port) environments))
        (push entry kept)
        (unless (member (plist-get entry :session-id) live-session-ids)
          (push entry orphans))))
    (unless (= (length kept) (length entries))
      (ignore-errors (claude-code-ide-rexel--write-state (nreverse kept))))
    (nreverse orphans)))

(provide 'claude-code-ide-rexel)

;;; claude-code-ide-rexel.el ends here
