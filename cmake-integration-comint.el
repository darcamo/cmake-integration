;;; cmake-integration-comint.el --- Comint mode to run target programs -*- lexical-binding: t -*-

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

;; Define a major mode, derived from `comint-mode', used to run a target
;; program in a dedicated comint buffer.
;;
;; This mode is used by
;; `cmake-integration-custom-comint-program-launch-function' (which can be
;; selected by setting `cmake-integration-program-launcher-function' to the
;; symbol `custom-comint').  Since it is a regular major mode, its appearance
;; and behavior can be customized through `cmake-integration-comint-mode-hook',
;; `cmake-integration-comint-mode-map' and the faces used in the buffer.
;;
;; Buffers in this mode are read-only by default (see
;; `cmake-integration-comint-read-only').  Program output keeps being inserted
;; even when the buffer is read-only, because `comint-output-filter' inserts
;; with `inhibit-read-only' bound.  When the program is waiting for input, the
;; buffer can be made writable with `read-only-mode' (bound to
;; \\[read-only-mode]).

;;; Code:

(require 'comint)


(defvar ci-comint-mode-map
  (let ((map (nconc (make-sparse-keymap) comint-mode-map)))
    map)
  "Keymap for `cmake-integration-comint-mode'.

It inherits from `comint-mode-map', so all the usual comint keybindings
are available.")


(defvar ci-comint-font-lock-keywords
  '(("^====+.*====+$" 0 'ci-comint-banner-face)
    ("^\\(Target:\\)\\s-+\\(.*\\)$"
     (1 'ci-comint-info-name-face)
     (2 'ci-comint-banner-command-face))
    ("^\\(Directory:\\)\\s-+\\(.*\\)$"
     (1 'ci-comint-info-name-face)
     (2 'ci-comint-banner-directory-face))
    ("^\\(Command:\\)\\s-+\\(.*\\)$"
     (1 'ci-comint-info-name-face)
     (2 'ci-comint-banner-command-face))
    ("^\\(Started:\\)\\s-+\\(.*\\)$"
     (1 'ci-comint-info-name-face)
     (2 'ci-comint-banner-date-face))

    ;; Recognize process finish
    ("^Target .* process finished"
     0
     'ci-comint-banner-process-finished-successfully-face)
    ("^Target .* process exited abnormally with code .*"
     0
     'ci-comint-banner-process-finished-with-error-face))
  "Font-lock keywords for the banner in `cmake-integration-comint-mode'.

The banner is inserted by
`cmake-integration-custom-comint-program-launch-function' before the
program output.  Since Font Lock unfontifies the buffer when the major
mode is set, the banner styling cannot rely on text properties and must
be provided through Font Lock instead.")


(defcustom ci-comint-read-only t
  "Whether buffers in `cmake-integration-comint-mode' are read-only by default.

Program output keeps being inserted in a read-only buffer, since
`comint-output-filter' inserts with `inhibit-read-only' bound.  When the
program is waiting for input, make the buffer writable with
`read-only-mode' (bound to \\[read-only-mode]) to type and send input."
  :type 'boolean
  :group 'cmake-integration)


(defcustom ci-comint-scroll-to-bottom-on-finish t
  "Whether to scroll to the end of the buffer when the process finishes.

When non-nil, after the process running in a `cmake-integration-comint-mode'
buffer finishes, point is moved to the end of the buffer and all windows
showing it are scrolled so that the process-finished message is
visible.  This is done by `cmake-integration--comint-process-sentinel'."
  :type 'boolean
  :group 'cmake-integration)


(define-derived-mode ci-comint-mode comint-mode "CMake-Integration"
  "Major mode to run a target program in a dedicated comint buffer.

This is a thin wrapper around `comint-mode' that provides a dedicated
mode for buffers running a target program.  This allows customizing the
buffer (through `cmake-integration-comint-mode-hook',
`cmake-integration-comint-mode-map' and faces)
without affecting other comint buffers.

The buffer is read-only by default (see
`cmake-integration-comint-read-only').  Program output keeps being inserted
even when the buffer is read-only.  Use `read-only-mode' (bound to
\\[read-only-mode]) to make the buffer writable when the program is waiting
for input.

\\<cmake-integration-comint-mode-map>"
  ;; Since the program being run is arbitrary, it might not print any
  ;; recognizable prompt.  Do not rely on a prompt regular expression to
  ;; detect the end of the program output.
  (setq comint-use-prompt-regexp nil)
  (setq font-lock-defaults '(ci-comint-font-lock-keywords t))
  (goto-address-mode 1)
  (when ci-comint-read-only
    (setq buffer-read-only t)))


(provide 'cmake-integration-comint)

;;; cmake-integration-comint.el ends here

;; Local Variables:
;; read-symbol-shorthands: (("ci-" . "cmake-integration-"))
;; End:
