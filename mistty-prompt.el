;;; mistty-prompt.el --- Prompt type MisTTY -*- lexical-binding: t -*-

;; This program is free software: you can redistribute it and/or
;; modify it under the terms of the GNU General Public License as
;; published by the Free Software Foundation; either version 3 of the
;; License, or (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see
;; `http://www.gnu.org/licenses/'.

;;; Commentary:
;;
;; This file define a prompt type, to be used in terminal
;; implementations.

(require 'cl-lib)
(require 'subr-x)
(require 'text-property-search)
(require 'mistty-scrolline)

;;; Code:

;; A detected prompt.
;;
;; This datastructure is shared between the work and term buffer and
;; uses scrollines as units.
;;
;; Use (mistty--register-prompt) to create and register new prompts.
(cl-defstruct (mistty--prompt
               (:constructor mistty--make-prompt)
               (:copier nil))
  input-id

  ;; prompt source:
  ;;  - regexp
  ;;  - bracketed paste
  source

  ;; Non-nil once the prompt has been accepted by MisTTY
  realized

  ;; Start scrolline. Shouldn't be nil.
  start

  ;; End scrolline, or nil if prompt is open-ended.
  ;;
  ;; This is the first scrolline on which the prompt is *not* present, so
  ;; a single-line prompt starting at 10 would end at 11.
  end

  ;; Text of the prompt, used when source=regexp.
  text

  ;; Position of the start of the user input, if known.
  ;; This is a (cons scrolline column).
  user-input-start

  ;; The command executed, as reported by the shell (OSC 133)
  cmdline

  ;; nil - move left and right, including through lines, possibly using C-a and C-e
  ;; 'line - move left and right, on a single line
  ;; 'multiline - move left and right, including through lines
  ;; 'vertical - move left, right, up, or down
  ;; 'click - to move, emit clicks in SGR formats with terminal coordinates
  movement-type

  ;; Terminal sequence to send to move left. Defaults to the left arrow.
  left-key

  ;; Terminal sequence to send to move right. Defaults to the right arrow.
  right-key)

(defun mistty--prompt-contains (prompt scrolline)
  "Return non-nil if SCROLLINE is inside of PROMPT."
  (and (>= scrolline (mistty--prompt-start prompt))
       (or (null (mistty--prompt-end prompt))
           (< scrolline (mistty--prompt-end prompt)))))

(defun mistty--prompt-overlaps (prompt other)
  "Return non-nil if PROMPT range overlaps with OTHER's."
  (or (mistty--prompt-contains
       prompt (mistty--prompt-start other))
      (mistty--prompt-contains
       other (mistty--prompt-start prompt))))

(defun mistty--prompt-user-input-start-pos (prompt)
  "Return the position of PROMPT's user-input-start in the current buffer.

Return nil if PROMPT has no user-input-start or its scrolline is not in
the current buffer. The current buffer must have scrollines initialized
\(e.g. a backstage buffer)."
  (when-let* ((start (mistty--prompt-user-input-start prompt))
              (start-scrolline (car start))
              (start-chars (cdr start))
              (bol (mistty--find-scrolline start-scrolline)))
    (save-excursion
      (goto-char bol)
      (min (mistty--scrolline-end-pos) (+ bol start-chars)))))

(cl-defstruct (mistty--prompt-cell
               (:constructor mistty--make-prompt-cell
                             (&aux (counter 0))))
  current
  archive
  counter)

(defsubst mistty--get-prompt (cell)
  "Get current prompt from CELL."
  (mistty--prompt-cell-current cell))

(defsubst mistty--set-prompt (cell prompt)
  "Set current prompt of CELL to PROMPT.

PROMPT may be a `mistty--prompt' instance or nil.

The old prompt, if any, is pushed into the archive."
  (when prompt
    (setf (mistty--prompt-input-id prompt)
          (cl-incf (mistty--prompt-cell-counter cell))))
  (when-let* ((old (mistty--prompt-cell-current cell)))
    (push old (mistty--prompt-cell-archive cell)))
  (setf (mistty--prompt-cell-current cell) prompt))

(defun mistty--all-prompts (cell)
  "Return a list containing all prompts in CELL.

The list is sorted from oldest (higher in the buffer) to most
recent (lower in the buffer).

This includes current and archived prompts. Overlapping or out-of-order
prompts are skipped, keeping the most recent one."
  (let* ((archive (mistty--prompt-cell-archive cell))
         (raw (if-let* ((current (mistty--prompt-cell-current cell)))
                  (cons current archive)
                archive))
         (result nil)
         (prev-start nil))
    (dolist (p raw)
      (when (or (null prev-start)
                (and (< (mistty--prompt-start p) prev-start)
                     (mistty--prompt-end p)
                     (<= (mistty--prompt-end p) prev-start)))
        (push p result)
        (setq prev-start (mistty--prompt-start p))))
    result))

(defvar-local mistty--prompt-cell nil
  "A `mistty--prompt-cell' instance.

This is used to share prompts between the mistty-mode buffer and the
terminal implementations. It is passed to eterm or alacritty when
creating the terminal.

This local variable is only available in `mistty-mode' buffers. In other
contexts, such as in terminal implementations, the prompt cell is passed
around explicitly.")

(defun mistty--active-prompt ()
  "Get the active prompt from `mistty--prompt-cell'.

The prompt must have been realized."
  (when-let* ((cell mistty--prompt-cell)
              (p (mistty--prompt-cell-current cell)))
    (when (mistty--prompt-realized p)
      p)))

(provide 'mistty-prompt)

;;; mistty-prompt.el ends here
