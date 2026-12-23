;;; Utilities for testing mistty -*- lexical-binding: t -*-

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

(require 'mistty)
(require 'term)
(require 'ert)
(require 'ert-x)
(require 'seq)
(eval-when-compile
  (require 'cl-lib))
(require 'turtles nil 'noerror)
(require 'color)

(require 'mistty-changeset)
(require 'mistty-log)
(require 'mistty-queue)
(require 'mistty-util)

(defvar mistty-test-bash-exe (executable-find "bash"))
(defvar mistty-test-zsh-exe (executable-find "zsh")) ;; optional
(defvar mistty-test-fish-exe (executable-find "fish"));; optional
(defvar mistty-test-nushell-exe (or (executable-find "nushell")
                                    (executable-find "nu"))) ;; optional
(defvar mistty-test-ipython-exe (or (executable-find "ipython3")
                                    (executable-find "ipython"))) ;; optional
(defvar mistty-test-log nil
  "Set to t to enable logging for all tests using mistty-with-test-buffer.")

(defconst mistty-test-fish-right-prompt
  "function fish_right_prompt; printf '< right'; end")

(defconst mistty-test-zsh-right-prompt "RPS1='< right'")

(defconst mistty-test-nushell-right-prompt
  "$env.PROMPT_COMMAND_RIGHT = '< right'; ")

(defconst mistty-test-nobracketed-paste-setup
  "bind 'set enable-bracketed-paste off';"
  "Disable bracketed paste in a Bash shell.")

(defconst mistty-test-zsh-fancy-prompt
  (concat "precmd() { \n"
          " print 'left...............................right'\n"
          " }\n"))

(defconst mistty-test-zsh-osc133 "
function osc133_precmd() {
      printf '\033]133;A\007'
}
precmd_functions+=(osc133_precmd)

function osc133_preexec() {
      printf '\033]133;C\007'
}
preexec_functions+=(osc133_preexec)
")


(defconst mistty-test-zsh-osc133-multiline-prompt "
setopt no_prompt_sp
setopt no_prompt_cr

function prompt_header() {
      echo '<--->'
}
precmd_functions+=(prompt_header)

")

(when (eval-when-compile (featurep 'turtles))
  (turtles-definstance mistty (:width 80 :height 24 :forward '(mistty-test-bash-exe
                                                               mistty-test-zsh-exe
                                                               mistty-test-fish-exe
                                                               mistty-test-nushell-exe
                                                               mistty-test-log
                                                               mistty-development-mode))
    "Emacs instance that runs mistty tests."
    (clear-minibuffer-message)
    (setq mistty-log-to-messages t)

    ;; Prevent minibuffer window from changing size and interfering with
    ;; window size tests
    (setq resize-mini-windows nil)

    ;; Don't show line number in mode line; useful when testing mode lines
    (line-number-mode -1)

    ;; Define a white-on-black terminal, to allow color query to work,
    ;; as the terminal used by turtles doesn't support color queries.
    (set-face-attribute 'default nil
                        :background "black" :foreground "white")))

(defvar mistty-wait-for-output-timeout-s
  (if noninteractive 10 3)
  "Time, in seconds, to wait for expected output in tests.

When running tests automatically, a larger value is useful to
avoid falkey tests in case the machine running the tests is slow.

When running tests manually, a smaller value is useful to avoid
waiting for failing test results.")

(defvar mistty-test-max-try-count
  (if noninteractive 5 mistty-max-try-count)
  "Value of `mistty-max-try-count' active in tests.

Tests are strict by default, that is, every problem reported to
`mistty--report-issue-function' is treated as fatal. Tests might
want to clear or customize this function if they expect specific
problems.")

(defvar mistty-test-timeout-s
  (if noninteractive 3 mistty-timeout-s)
  "Value of `mistty-timeout-s' active in tests.")

(defvar mistty-test-stable-delay-s mistty-stable-delay-s
  "Value of `mistty-stable-delay-s' active in tests.")

(defvar mistty-test-prompt-re nil
  "Current test prompt regexp.

This is set by `mistty-test-setup', usually by
`mistty-test-set-prompt-re'.")

(defvar mistty-test-had-issues nil
  "When this is non-nil, the test will fail.

This is used to work around errors being swallowed and then
silently ignored by the test.")

(defvar-local mistty-test-content-start nil
  "Start of the buffer for `mistty-test-content'.

Defaults to (point-min).")

(defvar mistty-expected-issues nil
  "A certain number of expected issues.

This is handled by `mistty-test-report-issue' and must contain
the symbol of the expected issues, in order.")

(cl-defmacro mistty-deftest (name (&key shell type selected term-size turtles slow features) &body body)
  "Declare multi-shell, multi-terminal emulator tests with a mistty buffer.

To select one or more shells, pass a list to the :shell argument
containing the symbol of the shell (bash, fish, zsh, nushell, ipython)
instead of a single symbol.

For example: :shell (bash zsh fish)

If there is more than one test, multiple variant of the test are created
with the shell name appended to it, separated by a slash. For example to
run my-test on bash and zsh, two tests are created, my-test/bash and
my-test/zsh.

The name of the shell is added as a tag to the test that runs with this
shell.

To initialize the shell, replace the symbol with a list containing the
symbol and then one or more init sequences to be concatenated together.

For example: :shell ((zsh init-zsh) (fish init-fish-1 init-fish-2))

To select multiple terminal types, pass a list to the :type argument.

For example: :type (eterm alacritty)

If there is more than one terminal type to run on, multiple variant of
the test are created with the terminal type appended to it, separated by
a slash. For example to run my-test on eterm and alacritty, two tests
are created, my-test/eterm and my-test/alacritty.

The name of the terminal type is added as a tag to the test that runs
with this terminal type.

If :turtles is non-nil, run a turtles test with the mistty instance.
This also adds the tag :turtles.

If :slow is non nil, tag the test as slow

This is a wrapper around `ert-deftest' and `mistty-with-test-buffer'
that will generate one identical test per shell."
  (declare (indent 2))
  `(progn
     ,@(let* ((shell (cond ((eq 'none shell) '(nil))
                           ((null shell) '(bash))
                           ((listp shell) shell)
                           (t (list shell))))
              (multishell (length> shell 1))
              (type (cond ((null type) '(nil))
                          ((eq type 'all) '(alacritty eterm))
                          ((listp type) type)
                          (t (list type))))
              (tags (append (when slow '(:slow))
                            (when turtles '(:turtles))))
              (multitype (length> type 1))
              (features (append (if (and (not (null features)) (symbolp features))
                                    (list features)
                                  features)
                                (if turtles '(turtles) nil))))
         (mapcar
          (lambda (arg)
            (let* ((shell (car arg))
                   (type (cadr arg))
                   (shell-name (if (symbolp shell) shell (car shell)))
                   (shell-init (if (symbolp shell) nil (cdr shell)))
                   (test-name (mistty--testing-test-name
                               name
                               (when multishell shell-name)
                               (when multitype type)))
                   (tags (append tags
                                 (when (symbolp shell-name)
                                   (list shell-name))
                                 (when (symbolp type)
                                   (list type)))))
              (if (null (delq t (mapcar #'featurep features)))
                  `(,(if turtles 'turtles-ert-deftest 'ert-deftest)
                    ,test-name
                    ,(if turtles '(:instance 'mistty) ())
                    :tags
                    ,(when tags `(quote ,tags))
                    ,(if shell-name
                         `(mistty-with-test-buffer
                              (:shell ,shell-name :type ,type
                                      :init ,(if (length> shell-init 1)
                                                 (cons 'concat shell-init)
                                               (car shell-init))
                                      :selected ,selected :term-size ,term-size)
                            ,@body)
                       `(progn ,@body)))
                ;; feature not available
                `(ert-deftest ,test-name () (skip-unless nil)))
              ))
          (mistty--combine shell type)))))

(defun mistty--testing-test-name (name shell type)
  "Built a test name based on NAME, including SHELL and/or TYPE.

SHELL or TYPE appear as parameters in the test name, separated with a /
instead of the usual -."
  (if (and (null shell) (null type))
      name
    (intern
     (concat
      (symbol-name name)
      (if shell (concat "/" (symbol-name shell)))
      (if type (concat "/" (symbol-name type)))))))

(defun mistty--combine (lista listb)
  "Return LISTA x LISTB.

If, for example LISTA contains (a b) and LISTB contains (c d e) the
result will be ((a c) (a d) (a e) (b c) (b d) (b e))."
  (mapcan
   (lambda (elta)
     (mapcar
      (lambda (eltb) (list elta eltb))
      listb))
   lista))

(cl-defmacro mistty-with-test-buffer
    ((&key (shell 'bash) type selected init term-size cd) &body body)
  "Run BODY in a MisTTY buffer.

SHELL specifies the program that is run in that buffer, bash,
zsh, fish, nushell, or ipython.

TYPE sets `mistty-terminal-type', which selects either the eterm or
alacritty terminal emulator.

INIT is a string to append to the shell RC file.

If SELECTED is non-nil, make sure the buffer is in a selected
window while BODY is running.

TERM-SIZE specifies either \\='window, to track window size or a fixed
terminal size, detached from window size, as (cons WIDTH HEIGHT).
Defaults to 80x24.

If specified CD is the default directory active during the test. By
default, the default directory is a temp directory created for the test."
  (declare (indent 1))
  (let ((exec-var (intern (concat "mistty-test-" (symbol-name shell) "-exe"))))
    `(prog1 nil
       ,(if (memq shell '(bash))
            `(should ,exec-var)
          `(skip-unless ,exec-var))
       (ert-with-test-buffer ()
         (let ((mistty--report-issue-function #'mistty-test-report-issue)
               (mistty-max-try-count mistty-test-max-try-count)
               (mistty-timeout-s mistty-test-timeout-s)
               (mistty-stable-delay-s mistty-test-stable-delay-s)
               (mistty-backlog-size 500)
               (mistty-test-ok nil)
               (mistty-test-had-issues nil)
               (mistty--inhibit-fake-nl-cleanup t)
               (mistty-test-prompt-re nil)
               (mistty-after-process-start-hook nil)
               (mistty-after-process-end-hook nil)
               (mistty-entered-fullscreen-hook nil)
               (mistty-left-fullscreen-hook nil)
               (mistty-default-terminal-size nil)
               (mistty-terminal-type (quote ,type))
               (mistty-alacritty-term-name "xterm-256color")
               (mistty-exit-capture-keyboard-key "C-g")
               (mistty-log mistty-test-log)
               (mistty-tag-theme 'unicode)
               (mistty-allow-mouse-reporting t)
               (mistty-allow-mwheel-support t)
               (mistty-allow-click-to-move nil)
               ;; avoid interference with previous tests
               (this-command nil)
               (last-command nil))
           (mistty-test-running)
           (ert-with-temp-directory mistty-tmpdir
             (let ((default-directory ,(if cd cd 'mistty-tmpdir)))
               (unwind-protect
                   (prog1
                       ,(if selected
                            `(with-selected-window (display-buffer (current-buffer))
                               (mistty-test-setup (quote ,shell) mistty-tmpdir ,init ,term-size)
                               ,@body)
                          `(progn
                             (mistty-test-setup (quote ,shell) mistty-tmpdir ,init ,term-size)
                             ,@body))
                     (should-not mistty-test-had-issues)
                     (setq mistty-test-ok 'ok))
                 (unless mistty-test-ok (mistty-start-log))))))))))

(defun mistty-test-running ()
  "Output a message reporting the current test name."
  (message "RUNNING: %s" (ert-test-name (ert-running-test))))

(defmacro mistty-run-command (&rest body)
  `(progn
     (mistty-test-pre-command)
     (progn ,@body)
     (mistty-test-after-command)))

(defmacro mistty-run-command-nowait (&rest body)
  `(progn
     (mistty-test-pre-command)
     (progn ,@body)
     (mistty-test-after-command 'noempty-queue)))

(defun mistty-test-find-p (str &optional start)
  "Returns non-nil if STR is found in the current buffer."
  (save-excursion
    (goto-char (or start (point-min)))
    (search-forward str nil 'noerror)))

(defun mistty-test-goto (str)
  "Search for STR, got to its beginning and return that position."
  (mistty-test-goto-after str)
  (goto-char (match-beginning 0)))

(defun mistty-test-pos (str)
  "Search for STR, returns its position."
  (save-excursion
    (mistty-test-goto-after str)
    (match-beginning 0)))

(defun mistty-test-pos-after (str)
  "Search for STR, returns its end position."
  (save-excursion
    (mistty-test-goto-after str)
    (match-end 0)))

(defun mistty-test-goto-after (str)
  "Search for STR, got to its end and return that position."
  (goto-char (point-min))
  (search-forward str))

(defun mistty-test-narrow (start)
  "Narrow to region START to end of buffer."
  (setq mistty-test-content-start start)
  (narrow-to-region start (point-max)))

(defun mistty-test-setup (shell tmpdir init term-size)
  (mistty-mode)
  (cond
   ((eq shell 'bash)
    (mistty-test-setup-bash tmpdir init term-size))

   ((eq shell 'zsh)
    (mistty-test-setup-zsh tmpdir init term-size))

   ((eq shell 'fish)
    (mistty-test-setup-fish tmpdir init term-size))

   ((eq shell 'nushell)
    (mistty-test-setup-nushell tmpdir init term-size))

   ((eq shell 'ipython)
    (mistty-test-setup-ipython tmpdir init term-size))

   (t (error "Unsupported shell %s" shell))))

(defun mistty-test-setup-bash (tmpdir init term-size)
  (let ((rcfile (concat tmpdir "bashrc")))
    (with-temp-file rcfile
      (insert "PS1='$ '\n")
      (when init
        (insert init)))
    (mistty-test-set-prompt-re "$ ")
    (mistty-exec
     (list mistty-test-bash-exe "--noprofile" "--rcfile" rcfile "-i")
     :width (if (eq 'window term-size)
                nil
              (or (car term-size) 80))
     :height (if (eq 'window term-size)
                 nil
               (or (cdr term-size) 24)))
    (mistty-run-command) ;; detect early foreign overlay
    (mistty-wait-for-output :str "$ " :cursor-at-end t)))

(defun mistty-test-setup-zsh (tmpdir init term-size)
  (let ((orig-zdotdir (getenv "ZDOTDIR"))
        (orig-prompt-eol-mark (getenv "PROMPT_EOL_MARK")))
    (unwind-protect
        (progn
          (setenv "ZDOTDIR" tmpdir)
          (setenv "PROMPT_EOL_MARK" nil)
          (with-temp-file (concat tmpdir ".zshrc")
            (insert "PS1='$ '\n")
            (when init
              (insert init)))
          (mistty-exec (list mistty-test-zsh-exe "-i" "+d")
                        :width (car term-size) :height (cdr term-size))
          (mistty-run-command) ;; detect early foreign overlay
          (mistty-test-set-prompt-re "$ ")
          (when (and init (string-match-p "< right" init))
            (mistty-wait-for-output :str "< right"))
          (mistty-wait-for-output :str "$ " :cursor-at-end t))
      (setenv "ZDOTDIR" orig-zdotdir)
      (setenv "PROMPT_EOL_MARK" orig-prompt-eol-mark))))

(defun mistty-test-setup-fish (_tmpdir init term-size)
  (mistty-exec
   (list
    mistty-test-fish-exe
    "-i" "-N" "-C"
    (concat "function fish_prompt; printf '$ '; end; "
            ;; This enables bracketed-paste; this is normally done in
            ;; __fish_config_interactive.fish but is disabled by -N.
            "function __fish_enable_bracketed_paste --on-event fish_prompt --on-event fish_read; "
            "  printf \"\\e[?2004h\";"
            "end;"
            "function __fish_disable_bracketed_paste --on-event fish_preexec --on-event fish_exit; "
            "  printf \"\\e[?2004l\";"
            "end; "
            ;; Older version of fish, such as 3.3.1, ignore termcap
            ;; entries. \eOA-\eOD is part of the default key binding,
            ;; bypassed here by -N, so it's only a problem in these
            ;; tests
            "bind \\eOA up-line; "
            "bind \\eOB down-line; "
            "bind \\eOC forward-char; "
            "bind \\eOD backward-char; "
            "bind \\ca beginning-of-line; "
            "bind \\ce end-of-line; "
            "bind \\cg cancel; "
            "bind \\cl clear-screen; "
            "bind \\b delete-char; " ;; simulate fish 4.0.0
            "bind \\ch backward-delete-char; "
            init))
   :width (car term-size) :height (cdr term-size))
  (mistty-run-command) ;; detect early foreign overlay
  (mistty-test-set-prompt-re "$ ")
  (mistty-wait-for-output :test (lambda () mistty-bracketed-paste))
  (when (and init (string-match-p "< right" init))
    (mistty-wait-for-output :str "< right"))
  (mistty-wait-for-output :regexp mistty-test-prompt-re :cursor-at-end t))

(defun mistty-test-setup-nushell (_tmpdir init term-size)
  (mistty-exec
   (list
    mistty-test-nushell-exe
    "--no-config-file"
    "--no-history"
    "-i"
    "-e"
    (concat "$env.config.show_banner = false; "
            "$env.PROMPT_COMMAND = ''; "
            "$env.PROMPT_COMMAND_RIGHT = ''; "
            "$env.PROMPT_INDICATOR = '$ '; "
            init))
   :width (car term-size) :height (cdr term-size))
  (mistty-run-command) ;; detect early foreign overlay
  (mistty-test-set-prompt-re "$ ")
  (when (and init (string-match-p "< right" init))
    (mistty-wait-for-output :str "< right"))
  (mistty-wait-for-output :str "$ " :cursor-at-end t))

(defun mistty-test-setup-ipython (tmpdir init term-size)
  (when init
    (error "Test setup of ipython doesn't support :INIT yet."))
  (mistty-exec (list mistty-test-ipython-exe
                      "--quick"
                      "--no-banner"
                      "--no-confirm-exit"
                      (concat "--BaseIPythonApplication.ipython_dir=" tmpdir))
                :width (car term-size) :height (cdr term-size))
  (setq mistty-test-prompt-re "^\\(In \\[[0-9]+\\]\\|   ...\\): ")
  (mistty-run-command))

(defun mistty-test-set-prompt-re (prompt)
  "Tell MisTTY to expect the given PROMPT."
  (setq mistty-test-prompt-re (concat "^" (regexp-quote prompt))))

(defun mistty-test-pre-command ()
  (run-hooks 'pre-command-hook)
  (when (and (listp buffer-undo-list) (car buffer-undo-list))
    (push nil buffer-undo-list)))

(defun mistty-test-after-command (&optional noempty-queue)
  (run-hooks 'post-command-hook)
  (ert-run-idle-timers)
  (unless noempty-queue
    (mistty-wait-for-empty-queue)))

(defun mistty-wait-for-empty-queue ()
  (mistty-wait-for-output
   :test (lambda ()
           (mistty--queue-empty-p mistty--queue))))

(cl-defun mistty-wait-for-output
    (&key (test nil) (str nil) (regexp nil) (start (point-min))
          (cursor-at-end nil)
          (proc mistty-proc) (on-error nil))
  "Wait for process output.

With TEST set to a function, keep waiting for process output
until the function evaluates to true.

With STR set to a string, keep waiting for process output until
the text can be found. If START is set, always go back to START
to search for the text instead of (point-min)

With REGEXP set to a string, keep waiting for process output
until the regexp matches. If START is set, always go back to
START to search for the text instead of (point-min).

When checking STR or REGEXP and CURSOR-AT-END is non-nil, also
require the cursor to be at the end of the matched string."
  (ert-run-idle-timers)
  (let ((condition nil)
        (condition-descr nil))
    (when str
      (setq regexp (regexp-quote str))
      (setq condition-descr (format ":str \"%s\"" str)))
    (cond
     (regexp
      (setq condition
            (lambda ()
              (save-excursion
                (when start (goto-char start))
                (if cursor-at-end
                    (cl-block nil
                      (prog1 nil
                        (while (search-forward-regexp regexp nil 'noerror)
                          (when (= (match-end 0) (mistty-cursor))
                            (cl-return t)))))
                  (search-forward-regexp regexp nil 'noerror)))))
      (unless condition-descr
        (setq condition-descr (format ":regexp \"%s\"" regexp)))
      (when cursor-at-end
        (setq condition-descr (concat condition-descr " :cursor-at-end t"))))
     (test
      (setq condition test)
      (setq condition-descr (format ":test %s" test)))

     (t (error "mistty-wait-for-output: no condition specified")))

    (let ((time-limit (time-add (current-time) mistty-wait-for-output-timeout-s)))
      ;; Let the process settle if it's doing something.
      (while (and (process-live-p proc)
                  (accept-process-output proc 0 0 t)))
      (while (not (funcall condition))
        (unless (time-less-p (current-time) time-limit)
          (if on-error
              (funcall on-error)
            (mistty-test-report-issue
             (format "condition not met after %ss (wait-for-output@%s %s)"
                     mistty-wait-for-output-timeout-s
                     (if (markerp start)
                         (marker-position start)
                       start)
                     condition-descr))))
        (if (process-live-p proc)
            (when (accept-process-output proc 0 100 t)
              (while (accept-process-output proc 0 0 t)))
          (when (accept-process-output nil 0 100)
            (while (accept-process-output nil 0 0))))
        (ert-run-idle-timers)))))


(defun mistty-send-and-capture-command-output (&optional send-command-func narrow nopointer prompt)
  "Send the current commanhd line with SEND-COMMAND-FUNC and return its output.

This function sends RET to the process, then waits for the next
prompt to appear. Once the prompt has appeared, it captures
everything between the two prompts, return it, and narrow the
buffer to a new region at the beginning of the new prompt."
  (let ((first-prompt-end (point))
        output-start next-prompt-start output)
    (setq next-prompt-start (mistty-send-and-wait-for-prompt
                             :send send-command-func :prompt prompt))
    (setq output-start
          (save-excursion
            (goto-char first-prompt-end)
            ;; If BACKSPACE was used, there could be leftover spaces
            ;; at the end of the line when the tty overwrites intead
            ;; of deleting.
            (goto-char (pos-eol))
            (1+ (point))))
    (setq output (mistty-test-content :start output-start :end next-prompt-start
                                      :show (unless nopointer (point))
                                      :strip-last-prompt t))
    (when narrow
      (mistty-test-narrow next-prompt-start))
    output))

(cl-defun mistty-send-and-wait-for-prompt (&key send prompt proc start)
  "Send the current command line and wait for a prompt to appear.

Puts the point at the end of the prompt and return the position
of the beginning of the prompt."
  (let ((before-send (or start (if mistty-proc (mistty-cursor) (point)))))
    (funcall (or send #'mistty-send-command))
    (mistty-wait-for-output
     :regexp (or (if prompt (concat "^" (regexp-quote prompt)))
                 mistty-test-prompt-re
                 (error "mistty-test-prompt-re not set"))
     :start before-send
     :proc (or proc mistty-proc))
    (match-beginning 0)))

(defun mistty-test-report-issue (issue)
  "Report ISSUE with extra debugging information.

This is meant to be assigned to `mistty--report-issue-function'
 as well as called directly from tests."
  (let ((mistty-log mistty-log))
    (if (eq issue (car mistty-expected-issues))
        (progn
          (mistty-log "EXPECTED %s" issue)
          (setq mistty-expected-issues (cdr mistty-expected-issues)))

      ;; unexpected
      (save-excursion (mistty-start-log))
      (let ((error-message
             (format "%s: BUF[%s,%s]<<EOF%sEOF"
                     issue
                     (point-min)
                     (point-max)
                     (mistty-test-content
                      :show-property '(mistty-skip t)
                      :show (list (point) (ignore-errors (mistty-cursor)) mistty-sync-marker)))))
        (mistty-log "%s" error-message)
        ;; Errors might get caught. This makes sure
        (setq mistty-test-had-issues t)
      (error "%s" error-message)))))

(cl-defun mistty-test-content (&key (start (or mistty-test-content-start (point-min)))
                                    (end (point-max))
                                    (show nil)
                                    (show-property '(nil nil))
                                    (strip-last-prompt nil)
                                    (trim-left nil)
                                    (trim t))
  "Return buffer content, post-processed.

START and END specify the region to extract.

SHOW might be a specific position to highlight with <> in the
string, often just the output of `point' or `mistty-cursor', or
a list of such positions. Positions that are nil are ignored.

STRIP-LAST-PROMPT, if t, removes the last, empty prompt from the
returned content.

SHOW-PROPERTY \\='(PROP VAL) puts section with text-property PROP
set to VAL within brackets.

Unless TRIM is set to nil, trailing newlines are always stripped
out from the output.

If TRIM-LEFT is non-nil, strip spaces at the beginning of each line.
This is useful to ignore indentation added by fish."
  (interactive)
  (let ((output (buffer-substring start end)))
    (when show
      (setq output (mistty-show-point
                    output start end
                    (if (listp show) show (list show)))))
    (pcase-let ((`(,prop ,val) show-property))
      (when prop
        (setq output (mistty-show-property prop val output))))
    (set-text-properties 0 (length output) nil output)

    (when strip-last-prompt
      (setq output (replace-regexp-in-string "\\$ \\(<>\\)?\n?$" "" output)))
    (when trim
      (setq output (replace-regexp-in-string "[ \t]*$" "" output))
      (setq output (replace-regexp-in-string "[ \t\n]*\\'" "" output)))
    (when trim-left
      (setq output (replace-regexp-in-string "^[ \t]*" "" output)))
    output))

(defun mistty-wait-for-proc-to-die (proc)
  (should (not (null proc)))
  (mistty-wait-for-output
   :test
   (lambda ()
     (and
      (not (process-live-p proc))
      (not (buffer-live-p (process-buffer proc)))))
   :on-error
   (lambda ()
     (cond ((process-live-p proc)
            (error "Process %s didn't die. Status: %s" proc (process-status proc)))
           ((buffer-live-p (process-buffer proc))
            (error "Buffer %s wasn't killed or detached." (process-buffer proc)))
           (t (error "Something else went wrong."))))))

(defun mistty-send-text (text &optional start)
  "Send TEXT and wait until it appears after START.

If START is not specified, the current cursor is used; expecting
text to be inserted there."
  (let ((start (or start (copy-marker (mistty-cursor)))))
    (mistty--send-string mistty-proc text)
    (mistty-wait-for-output
     :start start
     :cursor-at-end t
     :regexp (mapconcat #'regexp-quote
                        (split-string text "[ \t\n\r]" 'omit-nulls)
                        "[ \t\n\r]+"))))

(defun mistty-show-property (prop val text)
  "Put section with property PROP set to VAL within []."
  (let ((idx 0)
        (len (length text))
        found output)
    (while (and
            (< idx len)
            (setq found (text-property-any idx len prop val text)))
      (push (substring text idx found) output)
      (push "[" output)
      (setq idx (next-single-property-change found prop text len))
      (push (substring text found idx) output)
      (push "]" output))
    (push (substring text idx len) output)
    (apply #'concat (nreverse output))))

(defun mistty-show-point (text start end positions)
  "Highlight positions with mistty-point property with '<>'."
  (let ((idx 0)
        (len (length text))
        (position-alist
         (delq nil
               (seq-map-indexed
                (lambda (pos idx)
                  (when (number-or-marker-p pos)
                    (cons (if (zerop idx) "<>" (format "<%d>" idx))
                          (- pos start))))
                positions)))
        output)
    (setq position-alist
          (seq-filter
           (lambda (elt)
             (and (>= (cdr elt) 0) (<= (cdr elt) (- end start))))
           position-alist))
    (setq position-alist
          (sort position-alist
                (lambda (a b)
                  (< (cdr a) (cdr b)))))
    (pcase-dolist (`(,show-str . ,pos) position-alist)
      (push (substring text idx pos) output)
      (push show-str output)
      (setq idx pos))
    (push (substring text idx len) output)
    (apply #'concat (nreverse output))))

(defun mistty-ert-explain-string-match (a b)
  `(string-match ,a ,b))
(put 'equal 'ert-explainer 'mistty-ert-explain-string-match)

(defun mistty--stuck-interaction (text)
  "Returns a mistty--interact that waits for TEXT.

The interaction waits for TEXT, but never sends it, so it'll wait
forever - or until the test calls mistty--send-text directly."
  (mistty--interact stuck (interact)
    (cl-labels ((loopit (&optional _)
                  (save-excursion
                    (goto-char (mistty-cursor))
                    (if (looking-back (regexp-quote text) nil)
                        (mistty--interact-done)
                    (throw 'mistty--interact-return #'loopit)))))
      (loopit))))

(defun mistty-test-freeze-queue ()
  "Freezes `mistty-queue'.

Add an interaction into the queue that'll get stuck until
the function returned by this function is called.

This should only be used when the shell is bash, as it sends a
^G, which bash answers with another ^G, but cause other shells to
redraw everything."
  (let ((can-continue nil))
    (mistty--enqueue
     mistty--queue
     (mistty--interact freeze (interact)
       (cl-labels ((loopit (&optional _)
                     (if can-continue
                         (mistty--interact-done)
                       (throw 'mistty--interact-return #'loopit))))
         (loopit))))

    (lambda ()
      (setq can-continue t)
      ;; make sure we get something back from the shell right away.
      (mistty--send-string mistty-proc "\C-g"))))

(defun mistty-test-tramp-methods ()
  "A value for `test-tramp-methods' with a dummy test protocol."
  '(("dummy"
     (tramp-login-program "/bin/sh")
     (tramp-login-args nil)
     (tramp-remote-shell "/bin/sh")
     (tramp-remote-shell-args ("-c"))
     (tramp-connection-timeout 10))))

(defun mistty-test-tramp-prefix ()
  "Build a TRAMP file prefix for a remote file for testing."
  (format "/dummy:%s:" (system-name)))

(defun mistty-test-tramp-protocol ()
  "The TRAMP protocol used for testing."
  '(:protocol "dummy"))

(defun mistty-test-remote-command ()
  "Return the remote command, as reported by TRAMP or nil."
  ;; tramp-handle-make-process sets remote-command on the processes
  ;; it starts.
  (pcase-let ((`("/bin/sh" "-c" ,_ ".." ,command . _)
               (process-get mistty-proc 'remote-command)))
    command))

(defmacro mistty-test-with-isolated-buffers (&rest body)
  "Run BODY with isolated buffers.

Within BODY, only buffers created within BODY are visible, and they're
killed at the end.

Isolation only covers the most basic buffer-related commands. It isn't
complete; other C commands accept a buffer or a name as an argument that
aren't covered here. This is just enough to fool `mistty' and
`mistty-create'."
  `(mistty-test--with-isolated-buffers
    (lambda ()
      ,@body)))

(defun mistty-test--with-isolated-buffers (body-func)
  "Implement `mistty-test-with-isolated-buffers' running BODY-FUNC."
  (let ((prefix (mistty-test--isolated-buffer-name-prefix))
        (orig-buffer-list (symbol-function 'buffer-list))
        (orig-get-buffer (symbol-function 'get-buffer))
        (orig-get-buffer-create (symbol-function 'get-buffer-create))
        (orig-generate-new-buffer-name (symbol-function 'generate-new-buffer-name))
        (orig-buffer-name (symbol-function 'buffer-name))
        (orig-rename-buffer (symbol-function 'rename-buffer))
        (orig-set-buffer (symbol-function 'set-buffer)))
    (unwind-protect
        (cl-letf (((symbol-function 'buffer-list)
                   (lambda (&rest args)
                     (delq nil (mapcar
                                (lambda (buf)
                                  (when (and (string-prefix-p
                                              prefix (funcall orig-buffer-name buf))
                                             (not (string-prefix-p
                                                   (concat prefix " ") (funcall orig-buffer-name buf))))
                                    buf))
                                (apply orig-buffer-list args)))))

                  ((symbol-function 'get-buffer)
                   (lambda (buffer-or-name &rest args)
                     (apply orig-get-buffer (if (stringp buffer-or-name)
                                                (concat prefix buffer-or-name)
                                              buffer-or-name)
                            args)))

                  ((symbol-function 'get-buffer-create)
                   (lambda (name &rest args)
                     (apply orig-get-buffer-create (concat prefix name) args)))

                  ((symbol-function 'generate-new-buffer-name)
                   (lambda (name &rest args)
                     (string-remove-prefix
                      prefix (apply orig-generate-new-buffer-name (concat prefix name) args))))

                  ((symbol-function 'buffer-name)
                   (lambda (&rest args)
                     (string-remove-prefix prefix (apply orig-buffer-name args))))

                  ((symbol-function 'rename-buffer)
                   (lambda (name &rest args)
                     (apply orig-rename-buffer (concat prefix name) args)))

                  ((symbol-function 'set-buffer)
                   (lambda (buffer-or-name &rest args)
                     (apply orig-set-buffer
                            (if (stringp buffer-or-name)
                                (concat prefix buffer-or-name)
                              buffer-or-name)
                            args))))
          (with-selected-window (display-buffer (current-buffer))
            (funcall body-func)))

      ;; Delete buffers created within body-func.
      (dolist (buf (buffer-list))
        (when (string-prefix-p prefix (buffer-name buf))
          (let ((kill-buffer-query-functions nil))
            (ignore-errors (kill-buffer buf))))))))

(defun mistty-test-run-in-selected-window (command)
  "Run COMMAND with the selected window buffer as current buffer.

After COMMAND has run, current buffer is the new selected window buffer.

This simulates what happens in the command loop."
  (set-buffer (window-buffer (selected-window)))
  (unwind-protect
      (call-interactively command)
    (set-buffer (window-buffer (selected-window)))))

(defun mistty-test--isolated-buffer-name-prefix ()
  (let* ((prefix (concat
                  "*"
                  (when-let* ((test (ert-running-test)))
                    (concat (symbol-name (ert-test-name test)) "-"))
                  "isolated"))
         full-prefix)
    (while
        (progn
          (setq full-prefix (format "%s<%s>" prefix (random 1000)))
          (delq nil (mapcar (lambda (buf)
                              (string-prefix-p full-prefix (buffer-name buf)))
                          (buffer-list)))))

    full-prefix))

(defun mistty-test-line-at-scrolline (scrolline)
  (save-excursion
    (let ((pos (mistty--find-scrolline scrolline)))
      (unless pos
        (error "Scrolline at %s outside of range [%s, %s].<<EOF%sEOF"
               scrolline mistty--scrolline-home-num
               (mistty--scrolline-at (point-max))
               (mistty-test-content :start mistty-sync-marker)))
      (goto-char pos)
      (string-trim-right (buffer-substring-no-properties (pos-bol) (pos-eol))))))

(defun mistty-test-all-inputs ()
  "Returns the position of all input, from point-min to point-max."
  (save-excursion
    (let ((inputs))
      (goto-char (point-max))
      (mistty-previous-input 0)
      (push (point) inputs)
      (while (ignore-errors
               (mistty-previous-input 1)
               (push (point) inputs)
               t))
      inputs)))

(defun mistty-reload-all ()
  "Force a reload of all mistty .el files.

This is useful after files have changed, such as after checking
 out a new branch."
  (interactive)
  (dolist (file '("mistty-accum-macros.el"
                  "mistty-accum.el"
                  "mistty-alacritty.el"
                  "mistty-autoloads.el"
                  "mistty-changeset.el"
                  "mistty-custom.el"
                  "mistty-eterm.el"
                  "mistty-install.el"
                  "mistty-kbd.el"
                  "mistty-launch.el"
                  "mistty-log.el"
                  "mistty-osc-colors.el"
                  "mistty-osc7.el"
                  "mistty-project.el"
                  "mistty-prompt.el"
                  "mistty-queue.el"
                  "mistty-scrolline.el"
                  "mistty-sync.el"
                  "mistty-term.el"
                  "mistty-undo.el"
                  "mistty-util.el"
                  "mistty.el"))
    (load file nil 'nomessage 'nosuffix)))

(cl-defmacro mistty-with-test-process ((proc-var) &rest body)
  "Evaluate BODY with a pipe process running.

The process is accessible from within BODY as PROC-VAR."
  (declare (indent 1))
  `(mistty-with-test-process-1 (lambda (,proc-var) ,@body)))

(defun mistty-with-test-process-1 (body)
  "Call BODY with a pipe process running.

Kill the process and its buffer once BODY returns."
  (let* ((proc-buf (generate-new-buffer (concat " *proc ")))
         (proc (make-process
                :name (buffer-name proc-buf)
                :buffer proc-buf
                :noquery t
                :connection-type 'pipe
                :coding 'binary
                :command (list "cat"))))
    (unwind-protect
        (funcall body proc)
      (when (process-live-p proc)
        (delete-process proc)
        (when (buffer-live-p proc-buf)
          (let ((kill-buffer-query-functions nil))
            (kill-buffer proc-buf)))))))

(defun mistty-test-proc-buffer-string (proc)
  "Return the content of PROC's buffer."
  (with-current-buffer (process-buffer proc)
    (buffer-string)))

(defun mistty-color-hex (c)
  "Transform color name to hexadecimal representation.

Lets unspecified-fg and unspecified-bg through."
  (if (and (stringp c) (string-prefix-p "unspecified-" c))
      ;; let unspecified-fg and unspecified-bg through
      c
    (let ((c (color-name-to-rgb c)))
      (color-rgb-to-hex (nth 0 c) (nth 1 c) (nth 2 c) 2))))

(defun mistty-colors-at-point ()
  "Return the foreground and background color at point, in hex."
  (list (mistty-color-hex (foreground-color-at-point))
        (mistty-color-hex (background-color-at-point))))

(defun mistty-face-colors (fg &optional bg)
  "Get the foreground and background of the two given faces.

This is meant to be compared with the output of `mistty-color-at-point'."
  (list (mistty-color-hex (face-foreground fg))
        (mistty-color-hex (face-background (or bg fg)))))

(defun mistty-test-rename-buffer (name)
  "Rename current buffer to NAME.

Kill any other buffer with that name."
  (when-let* ((buf (get-buffer name)))
    (unless (eq buf (current-buffer))
      (let ((kill-buffer-query-functions nil))
        (kill-buffer buf))))
  (rename-buffer name))

(defun mistty-test-trim-mode-line (&optional mode-line)
  "Standardize the mode-line, ignoring extra spaces and ---.

This is necessary as different version of Emacs have different idea of
how to display the mode-line nicely. Doing it this way allows capturing
the mode-line from one version and seeing that in tests.

MODE-LINE is the mode-line string. If nil, the content of the current
buffer is used."
  (let ((mode-line (or mode-line (buffer-string))))
    (if (string-match "\\(.*\\)(\\(.*\\))\\(.*\\)" mode-line)
        (let ((before (match-string 1 mode-line))
              (process (match-string 2 mode-line))
              (after (match-string 3 mode-line)))
          (concat (replace-regexp-in-string
                   "\\(All\\|Top\\|Bot\\|[0-9]?[0-9]%\\)"
                   "\\\\(All\\\\|Top\\\\|Bot\\\\|[0-9]?[0-9]%\\\\)"
                   (replace-regexp-in-string "[ \t]+" " " before))
                  "(" process ")"
                  (replace-regexp-in-string "---+" "---" after)))
      (error "Invalid mode-line: %S" mode-line))))

(defun mistty-test-trim-menu (&rest lines)
  "Trim separators in menus as needed.

Different Emacs versions treat separators differently. This function
accounts for that."
  (let ((text (apply #'concat lines)))
    (if (< emacs-major-version 31)
      (replace-regexp-in-string "---*\n" "--\n" text)
      text)))

(provide 'test/mistty-testing)
