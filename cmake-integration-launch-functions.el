;;; cmake-integration-launch-functions.el --- Run a target (with or without debugging) -*- lexical-binding: t -*-

;; Copyright (C) 2025 Darlan Cavalcante Moreira

;; Author: Darlan Cavalcante Moreira <darcamo@gmail.com>

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs

;; This file is part of cmake-integration.

;; cmake-integration is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; cmake-integration is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with cmake-integration. If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Define different "launch functions" to run or debug a target in different
;; ways.
;;
;; "Launcher functions" can be assigned to
;; `cmake-integration-program-launcher-function' and affect how the program is
;; run.
;;
;; "Debug launch functions" can be assigned to
;; `cmake-integration-debug-launcher-function' and affect how the program is run
;; in the debugger

;;; Code:

(require 'comint)
(require 'compile)  ;; For compilation-always-kill
(require 'eshell)
(require 'esh-mode)  ;; For eshell-send-input
(require 'cmake-integration-comint)
(require 'cmake-integration-variables)

(declare-function dape "dape")


(defun ci-default-program-launch-function (command &optional buffer-name)
  "Launch COMMAND in a compilation buffer with name BUFFER-NAME.

If BUFFER-NAME is nil, use the default compilation buffer name."
  (let ((compilation-buffer-name-function (if buffer-name
                                              (lambda (_) buffer-name)
                                            compilation-buffer-name-function)))
    (compile command)))


(defun ci-comint-program-launch-function (command &optional buffer-name)
  "Launch COMMAND in a comint buffer with name BUFFER-NAME.

If BUFFER-NAME is nil, use the default compilation buffer name."
  (let* ((buffer-name (or buffer-name "*compilation*"))
         (compilation-buffer-name-function (lambda (_) buffer-name)))
    (compile command t)
    (pop-to-buffer buffer-name)))


(defun ci--split-run-command (command)
  "Split COMMAND into a program and its list of arguments.

COMMAND is a shell-like command line string, such as
\"./bin/myprog -a --opt=b\".

Return a cons cell (PROGRAM . ARGS), where PROGRAM is the name of the
program to run and ARGS is a list of strings with its command line
arguments.  Quoted arguments are handled by `split-string-and-unquote'."
  (let ((parts (split-string-and-unquote command)))
    (cons (car parts) (cdr parts))))


(defun ci--comint-insert-banner (command)
  "Insert the comint banner for COMMAND at point.

The banner is inserted at the beginning of the comint buffer used by
`cmake-integration-custom-comint-program-launch-function', before the output
of the program.  It shows the target being run, the working directory, the
command and the start date.

The banner is inserted as plain text.  It is styled by Font Lock through
`cmake-integration-comint-font-lock-keywords' (see
`cmake-integration-comint-mode'), since Font Lock would remove any `face' text
property when the major mode is set.

The target name is taken from `cmake-integration-current-target' and the
working directory from `default-directory'."
  (let ((target (or ci-current-target "unknown"))
        (directory (or default-directory ""))
        (date (format-time-string "%Y-%m-%d %H:%M:%S")))
    (insert "===== cmake-integration =====\n")
    (insert (format "Target:    %s\n" target))
    (insert (format "Directory: %s\n" directory))
    (insert (format "Command:   %s\n" command))
    (insert (format "Started:   %s\n" date))
    (insert "=============================\n\n")))


(defun ci--comint-scroll-to-bottom (buffer)
  "Scroll all windows showing BUFFER to the end of the buffer.

Also move point to the end of BUFFER, so the buffer shows its end when
it is displayed again."
  (with-current-buffer buffer
    (goto-char (point-max))
    (dolist (window (get-buffer-window-list buffer nil t))
      (with-selected-window window
        (goto-char (point-max))
        (recenter -1)))))


(defun ci--comint-process-sentinel (proc msg)
  "Sentinel used for comint processes started by cmake-integration.

This mirrors `internal-default-process-sentinel', which inserts a
\"Process NAME STATUS\" message at the process mark when the process
stops.  Instead, this inserts a message of the form \"Target TARGET
process STATUS\", where TARGET is taken from the process property
`cmake-integration-target-name' (set by
`cmake-integration-custom-comint-program-launch-function').

When `cmake-integration-comint-scroll-to-bottom-on-finish' is non-nil, the
buffer is scrolled to its end so the process-finished message is visible."
  (let ((buffer (process-buffer proc)))
    (when (and buffer (buffer-live-p buffer)
               (not (eq (process-status proc) 'run)))
      (with-current-buffer buffer
        (let ((inhibit-read-only t)
              (moving (= (point) (process-mark proc))))
          (save-excursion
            (goto-char (process-mark proc))
            (insert (format "\nTarget %s process %s"
                            (or (process-get proc 'ci-target-name) "unknown")
                            msg)))
          (set-marker (process-mark proc) (point))
          (when moving (goto-char (process-mark proc)))))
      (when ci-comint-scroll-to-bottom-on-finish
        (ci--comint-scroll-to-bottom buffer)))))


(defun ci-custom-comint-program-launch-function (command &optional buffer-name)
  "Launch COMMAND in a dedicated comint buffer with name BUFFER-NAME.

Unlike `cmake-integration-comint-program-launch-function', which runs the
command in a compilation buffer with comint enabled, this runs the program
directly in a comint buffer using the `cmake-integration-comint-mode' major
mode.  The buffer is displayed (see `display-buffer') but not selected.

If BUFFER-NAME is nil, \"*Running*\" is used as the buffer name.

If a process is already running in the buffer, what happens is controlled
by `cmake-integration-comint-kill': the running process may be killed
without asking, the user may be asked whether to kill it, or the user may
be asked and, when answering no, nothing happens (the running process is
left alone and the buffer is not displayed).  Otherwise the buffer is
cleared and a new process is started, with a banner (see
`cmake-integration--comint-insert-banner') inserted before the program
output.

The buffer is read-only by default (see
`cmake-integration-comint-read-only'), but program output is still inserted.
Use `read-only-mode' (bound to \\[read-only-mode]) to make the buffer
writable when the program is waiting for input."
  (let* ((buffer-name (or buffer-name "*Running*"))
         (buffer (get-buffer-create buffer-name))
         (program-args (ci--split-run-command command))
         (program (car program-args))
         (args (cdr program-args))
         (kill (if (eq ci-comint-kill 'same-as-compilation)
                   compilation-always-kill
                 ci-comint-kill)))
    (if (and (comint-check-proc buffer)
             (not kill)
             (not (yes-or-no-p (format "Target %s is still running; kill it? "
                                       (or ci-current-target "unknown")))))
        ;; The user does not want to kill the running process: abort
        ;; silently, leaving the process and the buffer untouched.
        nil
      (when (comint-check-proc buffer)
        (delete-process (get-buffer-process buffer)))
      (with-current-buffer buffer
        ;; The buffer may still be read-only from a previous run (see
        ;; `ci-comint-read-only'), so inhibit read-only while clearing it and
        ;; inserting the new banner.
        (let ((inhibit-read-only t))
          (erase-buffer)
          (ci--comint-insert-banner command))
        (apply #'make-comint-in-buffer "cmake-integration" buffer program nil args)
        (let ((proc (get-buffer-process buffer)))
          (process-put proc 'ci-target-name (or ci-current-target "unknown"))
          (set-process-sentinel proc #'ci--comint-process-sentinel))
        (ci-comint-mode)
        (font-lock-ensure))
      (display-buffer buffer))))


(defun ci-eshell-program-launch-function (command &optional buffer-name)
  "Launch COMMAND in an eshell buffer with name BUFFER-NAME.

If BUFFER-NAME is nil, use the default eshell buffer name is used."
  (let ((eshell-buffer-name (or buffer-name "*eshell*")))
    (unless (get-buffer eshell-buffer-name)
      (eshell))
    (let ((eshell-buffer (get-buffer eshell-buffer-name)))
      (with-current-buffer eshell-buffer
        (goto-char (point-max))
        (insert command)
        (eshell-send-input))
      (pop-to-buffer eshell-buffer))))


(defun ci-default-debug-launch-function (executable-path &optional args run-dir)
  "Debug EXECUTABLE-PATH passign ARGS and in directory RUN-DIR using `gdb'.

Start debugging the executable in EXECUTABLE-PATH with gdb and pass it
the command line arguments in ARGS. The RUN-DIR is passed to gdb with
the \"--cd\" option."
  (let* ((default-directory (or run-dir default-directory))
         (gdb-command (format "gdb -i=mi --cd=%s --args %s %s"
                              default-directory
                              executable-path
                              (or args ""))))
    (gdb gdb-command)))


(defun ci-dape-debug-launch-function (executable-path &optional args run-dir)
  "Debug EXECUTABLE-PATH with dape, passign ARGS and using RUN-DIR as cwd.

Note: This is EXPERIMENTAL and has not been tested much. It may also
break in the future in case dap changes, since there is no official
documentation on how to call it from Lisp."

  (let ((default-directory (or run-dir default-directory))
        (args-vector (if args
                         (vconcat (split-string args " " t))
                       [])))
    ;; Dape documentaton does not tell us how to call it from lisp. Hence, this
    ;; could break in the future. The current approach was taken from the dape's
    ;; author information in this github issue:
    ;; https://github.com/svaante/dape/issues/193
    (dape `( command "gdb"
             command-args ("--interpreter=dap")
             command-cwd ,default-directory
             :request "launch"
             :type "debug"
             :cwd ,default-directory
             :program ,executable-path
             :args ,args-vector))))


(provide 'cmake-integration-launch-functions)

;;; cmake-integration-launch-functions.el ends here

;; Local Variables:
;; read-symbol-shorthands: (("ci-" . "cmake-integration-"))
;; End:
