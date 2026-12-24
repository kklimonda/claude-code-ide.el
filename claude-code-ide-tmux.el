;;; claude-code-ide-tmux.el --- tmux terminal backend for Claude Code IDE  -*- lexical-binding: t; -*-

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

;; The `tmux' value of `claude-code-ide-terminal-backend' runs Claude Code
;; in tmux and shows it with ghostel-tmux, a tmux control mode client
;; built on ghostel.  The CLI then keeps running when Emacs exits or
;; crashes.
;;
;; Each instance gets a tmux session of its own, named after its session
;; ID, on a tmux server only these instances use; see
;; `claude-code-ide-tmux-socket'.  ghostel-tmux shows its pane as a
;; ghostel buffer, so the ghostel code paths of claude-code-ide (input,
;; key bindings, the reflow guard) apply to it unchanged.
;;
;; The CLI is a child of the tmux server, so Emacs has no process of its
;; own for it.  A small shell script that watches the CLI's process stands
;; in for one: it ends when the CLI does, which runs the instance's
;; sentinel as for a local process.  It also ends when Emacs goes away.
;;
;; What Emacs needs to connect to an instance again is kept in a user
;; option of its tmux session, so the record goes away with the session.
;;
;; Only tmux on this machine is supported.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'claude-code-ide-debug)

(defvar ghostel-tmux-program)
(defvar ghostel-tmux-pane-mode)

(declare-function ghostel-tmux-attach "ghostel-tmux" (session &optional socket no-display))
(declare-function ghostel-tmux-detach "ghostel-tmux" (&optional keep buffer))
(declare-function ghostel-tmux-controller "ghostel-tmux" (&optional buffer))
(declare-function ghostel-tmux-pane-buffer "ghostel-tmux" (pane-id &optional buffer))

(defgroup claude-code-ide-tmux nil
  "Tmux terminal backend for Claude Code IDE."
  :group 'claude-code-ide)

(defcustom claude-code-ide-tmux-socket "claude-code-ide"
  "Socket name of the tmux server that runs Claude Code instances.
The server is separate from the default one, so the instances are not
among your other tmux sessions, and it does not read your tmux
configuration.  Attach to it from a terminal with `tmux -L NAME attach'."
  :type 'string
  :group 'claude-code-ide-tmux)

(defcustom claude-code-ide-tmux-attach-timeout 10
  "Seconds to wait for ghostel-tmux to show a Claude Code pane.
Starting an instance fails, and ends its tmux session, when ghostel-tmux
has not made a buffer for the pane by then."
  :type 'number
  :group 'claude-code-ide-tmux)

(defcustom claude-code-ide-tmux-history-limit 50000
  "Lines of scrollback tmux keeps for a Claude Code instance.
Reattaching an instance restores its scrollback from them, up to
`ghostel-tmux-history-lines'."
  :type 'integer
  :group 'claude-code-ide-tmux)

(defconst claude-code-ide-tmux--waiter-script
  (concat "exec 3<&0; "
          "( while kill -0 \"$0\" 2>/dev/null; do sleep 1; done ) & w=$!; "
          "( read -r _ <&3; kill $w 2>/dev/null ) & c=$!; "
          "wait $w; s=$?; kill $c 2>/dev/null; exit $s")
  "Shell script that ends when the process with ID $0 does.
Standard input is a pipe from Emacs: when Emacs closes it, also by
dying, the script ends too.")

(defconst claude-code-ide-tmux--record-option "@claude-code-ide"
  "The tmux session option that holds the record of an instance.")

(defvar-local claude-code-ide-tmux--waiter nil
  "The process that stands in for the CLI of the instance in this buffer.")

(defun claude-code-ide-tmux-available-p ()
  "Return non-nil if ghostel-tmux can be loaded."
  (or (featurep 'ghostel-tmux) (require 'ghostel-tmux nil t)))

;;; Running tmux

(defun claude-code-ide-tmux--program ()
  "Return the path of the tmux program, or signal a `user-error'."
  (or (executable-find (or (bound-and-true-p ghostel-tmux-program) "tmux"))
      (user-error "The tmux program was not found.  Install tmux or set `ghostel-tmux-program'")))

(defun claude-code-ide-tmux--run (&rest args)
  "Run tmux with ARGS on the instances' server and return its output.
Signal an error with that output when tmux fails."
  (with-temp-buffer
    (let* ((coding-system-for-read 'utf-8)
           (status (apply #'call-process (claude-code-ide-tmux--program) nil t nil
                          "-u" "-L" claude-code-ide-tmux-socket "-f" "/dev/null"
                          args)))
      (unless (eq status 0)
        (error "Command tmux failed (%s): %s" status (string-trim (buffer-string))))
      (string-trim-right (buffer-string) "\n+"))))

(defun claude-code-ide-tmux--session-name (label)
  "Return LABEL as a tmux session name.
tmux takes colons and periods for separators in a target."
  (replace-regexp-in-string "[^[:alnum:]_-]" "_" label))

(defun claude-code-ide-tmux--export-script (env-vars)
  "Return shell commands that export ENV-VARS, NAME=VALUE strings.
Each command ends in a semicolon.  Return \"\" for no ENV-VARS."
  (mapconcat (lambda (var)
               (let ((pos (string-search "=" var)))
                 (format "export %s=%s; " (substring var 0 pos)
                         (shell-quote-argument (substring var (1+ pos))))))
             env-vars ""))

(defun claude-code-ide-tmux--new-args (name working-dir env-vars command)
  "Return the tmux arguments that run COMMAND in a new session NAME.
WORKING-DIR is the pane's directory, ENV-VARS a list of NAME=VALUE
strings and COMMAND a shell command line.  The shell exports ENV-VARS,
as tmux sets some variables itself, such as TERM_PROGRAM.  tmux prints
the pane's ID and the process ID of its shell."
  (list "start-server"
        ;; Taken by a pane when it is made, so set before that.
        ";" "set-option" "-g" "history-limit"
        (number-to-string claude-code-ide-tmux-history-limit)
        ";" "set-option" "-g" "default-terminal" "tmux-256color"
        ";" "set-option" "-g" "status" "off"
        ";" "set-option" "-g" "automatic-rename" "off"
        ";" "set-option" "-g" "focus-events" "on"
        ";" "set-option" "-s" "escape-time" "0"
        ";" "new-session" "-d" "-P" "-F" "#{pane_id} #{pane_pid}"
        "-s" name "-n" "claude" "-x" "120" "-y" "40"
        "-c" (expand-file-name working-dir)
        "/bin/sh" "-c"
        ;; tmux passes the output on unchanged, so more than the 256
        ;; colors assumed in tmux reach ghostel.
        (concat (claude-code-ide-tmux--export-script
                 (append '("COLORTERM=truecolor" "CLAUDE_CODE_TMUX_TRUECOLOR=1")
                         env-vars))
                command)))

(defun claude-code-ide-tmux--parse-pane (output)
  "Return (PANE-ID . PID) from OUTPUT of tmux's `new-session'."
  (unless (string-match "\\`\\(%[0-9]+\\) \\([0-9]+\\)\\'" output)
    (error "Unexpected output of tmux new-session: %S" output))
  (cons (match-string 1 output) (string-to-number (match-string 2 output))))

(defun claude-code-ide-tmux--kill-session (name)
  "End the tmux session NAME and the CLI in it, ignoring failures."
  (ignore-errors
    (claude-code-ide-tmux--run "kill-session" "-t" (concat "=" name))))

;;; Showing an instance

(defun claude-code-ide-tmux--await-buffer (name pane-id)
  "Attach to the tmux session NAME and return the buffer of pane PANE-ID.
The buffer is shown in no window.  Signal an error when ghostel-tmux has
made none within `claude-code-ide-tmux-attach-timeout' seconds."
  (let* ((default-directory (expand-file-name "~/"))
         (deadline (+ (float-time) claude-code-ide-tmux-attach-timeout))
         (controller (ghostel-tmux-attach name claude-code-ide-tmux-socket t))
         (buffer nil))
    (unwind-protect
        (while (and (buffer-live-p controller)
                    (not (setq buffer (ghostel-tmux-pane-buffer pane-id controller)))
                    (< (float-time) deadline))
          (accept-process-output nil 0.05))
      (when (and (not buffer) (buffer-live-p controller))
        (ignore-errors (ghostel-tmux-detach nil controller))))
    (or buffer
        (error "Ghostel-tmux showed no buffer for tmux session %s" name))))

(defun claude-code-ide-tmux--start-waiter (pid)
  "Start the process that stands in for the CLI with process ID PID."
  (make-process :name (format "claude-tmux-wait<%d>" pid)
                :command (list "/bin/sh" "-c" claude-code-ide-tmux--waiter-script
                               (number-to-string pid))
                :connection-type 'pipe
                :noquery t))

(defun claude-code-ide-tmux--setup-pane ()
  "Make the current pane buffer show a lone program.
The tmux prefix key goes to the program, and there is no tab line."
  (setq-local minor-mode-overriding-map-alist
              (cons (cons 'ghostel-tmux-pane-mode (make-sparse-keymap))
                    minor-mode-overriding-map-alist))
  (setq-local tab-line-format nil))

(defun claude-code-ide-tmux-show-terminal (buffer-name name pane-id pid)
  "Show pane PANE-ID of tmux session NAME and return (BUFFER . PROCESS).
BUFFER is ghostel-tmux's buffer for the pane, renamed to BUFFER-NAME.
PROCESS stands in for the CLI, whose process ID is PID: it ends when the
CLI does.  Signal an error when no buffer appears in time."
  (let ((buffer (claude-code-ide-tmux--await-buffer name pane-id))
        (process (claude-code-ide-tmux--start-waiter pid)))
    (process-put process 'claude-code-ide-tmux
                 (list :tmux-session name :tmux-pane pane-id :tmux-pid pid))
    (with-current-buffer buffer
      (rename-buffer buffer-name t)
      (claude-code-ide-tmux--setup-pane)
      (setq claude-code-ide-tmux--waiter process))
    (add-hook 'ghostel-tmux-detach-hook #'claude-code-ide-tmux--detached)
    (cons buffer process)))

(defun claude-code-ide-tmux-create-terminal (buffer-name working-dir command env-vars label)
  "Run COMMAND in a new tmux session and return (BUFFER . PROCESS).
See `claude-code-ide-tmux-show-terminal' for BUFFER, BUFFER-NAME and
PROCESS.  WORKING-DIR is the pane's directory, ENV-VARS a list of
NAME=VALUE strings set in the pane, and LABEL names the tmux session.
When the pane cannot be shown, the session is ended and an error is
signaled."
  (unless (claude-code-ide-tmux-available-p)
    (user-error "The package ghostel-tmux is not installed.  Please install ghostel-tmux or change `claude-code-ide-terminal-backend'"))
  (when (file-remote-p working-dir)
    (user-error "The tmux backend runs Claude Code in tmux on this machine; %s is remote"
                working-dir))
  (let* ((name (claude-code-ide-tmux--session-name label))
         (pane (claude-code-ide-tmux--parse-pane
                (apply #'claude-code-ide-tmux--run
                       (claude-code-ide-tmux--new-args name working-dir env-vars command)))))
    (claude-code-ide-debug "Tmux session %s, pane %s" name (car pane))
    (condition-case err
        (claude-code-ide-tmux-show-terminal buffer-name name (car pane) (cdr pane))
      ((error quit)
       (claude-code-ide-tmux--kill-session name)
       (signal (car err) (cdr err))))))

;;; Ending an instance, or leaving it running

(defun claude-code-ide-tmux-keep (process)
  "Leave the CLI running when the instance of PROCESS is cleaned up.
PROCESS is the process that stands in for the CLI."
  (when (processp process)
    (process-put process 'claude-code-ide-tmux-keep t)))

(defun claude-code-ide-tmux-terminate (process)
  "End the CLI that PROCESS stands in for, unless it is to be kept.
Do nothing for a process of another backend."
  (when-let* (((processp process))
              (ids (process-get process 'claude-code-ide-tmux)))
    (unless (process-get process 'claude-code-ide-tmux-keep)
      (claude-code-ide-tmux--kill-session (plist-get ids :tmux-session)))))

(defun claude-code-ide-tmux--detached ()
  "Clean up the instances whose tmux client ended, leaving the CLI running.
For `ghostel-tmux-detach-hook', which runs in the controller buffer
while its pane buffers are still there.  The client also ends when the
CLI has exited; there is nothing left to keep then."
  (let ((controller (current-buffer)))
    (dolist (buffer (buffer-list))
      (when-let* ((waiter (buffer-local-value 'claude-code-ide-tmux--waiter buffer))
                  ((eq (ghostel-tmux-controller buffer) controller)))
        (claude-code-ide-tmux-keep waiter)
        ;; The sentinel cleans up, once ghostel-tmux is done here
        (run-at-time 0 nil (lambda ()
                             (when (process-live-p waiter)
                               (delete-process waiter))))))))

(defun claude-code-ide-tmux--keep-all ()
  "Keep all instances running, for `kill-emacs-hook'.
`claude-code-ide-tmux-reattach' connects the next Emacs to them."
  (dolist (buffer (buffer-list))
    (claude-code-ide-tmux-keep
     (buffer-local-value 'claude-code-ide-tmux--waiter buffer))))

;; Runs before the session cleanup of claude-code-ide
(add-hook 'kill-emacs-hook #'claude-code-ide-tmux--keep-all -90)

;;;###autoload
(defun claude-code-ide-tmux-detach (&optional buffer)
  "Disconnect Emacs from the instance shown in BUFFER, leaving it running.
BUFFER defaults to the current buffer.  The buffer is killed and the
instance keeps running in tmux; `claude-code-ide-tmux-reattach' connects
Emacs to it again."
  (interactive)
  (let* ((buffer (or buffer (current-buffer)))
         (waiter (buffer-local-value 'claude-code-ide-tmux--waiter buffer)))
    (unless waiter
      (user-error "%s does not show a Claude Code instance running in tmux"
                  (buffer-name buffer)))
    (claude-code-ide-tmux-keep waiter)
    (ghostel-tmux-detach nil buffer)))

;;; Finding instances again

(defun claude-code-ide-tmux-record-session (process info)
  "Record the instance whose stand-in process is PROCESS in its tmux session.
INFO is a plist with :session-id, :directory, :port, :tools-port,
:instance-name and :buffer-name.  The tmux IDs are taken from PROCESS."
  (when-let* ((ids (process-get process 'claude-code-ide-tmux)))
    (let ((entry (append info ids (list :started (format-time-string "%F %T"))))
          (print-length nil)
          (print-level nil))
      (condition-case err
          (claude-code-ide-tmux--run
           "set-option" "-t" (concat "=" (plist-get ids :tmux-session) ":")
           claude-code-ide-tmux--record-option
           ;; Encoded, as tmux would change some characters on output
           (base64-encode-string
            (encode-coding-string (prin1-to-string entry) 'utf-8) t))
        (error (message "claude-code-ide: cannot record tmux instance: %s"
                        (error-message-string err)))))))

(defun claude-code-ide-tmux--decode-record (text)
  "Return the plist recorded as TEXT, or nil when it is not one."
  (ignore-errors
    (let ((entry (car (read-from-string
                       (decode-coding-string (base64-decode-string text) 'utf-8)))))
      (and (plist-get entry :session-id) (plist-get entry :tmux-session) entry))))

(defun claude-code-ide-tmux-orphans (live-session-ids)
  "Return the instances running in tmux that Emacs can connect to again.
Those are the recorded ones whose session ID is not in LIVE-SESSION-IDS,
the instances Emacs runs."
  (let ((output (condition-case nil
                    (claude-code-ide-tmux--run
                     "list-sessions" "-F"
                     (format "#{%s}" claude-code-ide-tmux--record-option))
                  ;; No server runs when there are no instances
                  (error ""))))
    (cl-remove-if (lambda (entry)
                    (member (plist-get entry :session-id) live-session-ids))
                  (delq nil (mapcar #'claude-code-ide-tmux--decode-record
                                    (split-string output "\n" t))))))

(provide 'claude-code-ide-tmux)

;;; claude-code-ide-tmux.el ends here
