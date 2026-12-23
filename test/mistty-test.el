;;; Tests mistty.el -*- lexical-binding: t -*-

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

(require 'ert)
(require 'ert-x)
(require 'term)
(defvar term-width) ;; term.el
(defvar term-height) ;; term.el
(defvar term-home-marker) ;; term.el
(require 'turtles nil 'noerror)
(require 'nerd-icons nil 'noerror)

(eval-when-compile
  (require 'cl-lib))

(require 'mistty)
(require 'test/mistty-testing)
(require 'mistty-changeset)
(require 'mistty-log)
(require 'mistty-queue)
(require 'mistty-util)

(mistty-deftest mistty-test-simple-command (:shell (bash zsh fish nushell) :type all)
  (mistty-send-text "echo hello")
  (should (equal "hello" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-keystrokes (:selected t :type all)
  (execute-kbd-macro (kbd "e c h o SPC o k"))
  (should (equal "ok" (mistty-send-and-capture-command-output
                       (lambda () (execute-kbd-macro (kbd "RET")))))))

(mistty-deftest mistty-test-keystrokes-backspace (:selected t :type all)
  (execute-kbd-macro (kbd "e c h o SPC f o o DEL DEL DEL o k"))
  (should (equal "ok" (mistty-send-and-capture-command-output
                       (lambda () (execute-kbd-macro (kbd "RET")))))))

(mistty-deftest mistty-test-reconcile-insert (:type all :shell (bash zsh fish nushell))
  (mistty-run-command
   (insert "echo hello"))
  (should (equal "$ echo hello<>" (mistty-test-content :show (point))))
  (should (equal "hello" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-reconcile-delete (:type all :shell (bash zsh fish nushell))
  (mistty-send-text "echo hello")

  (mistty-run-command
   (mistty-test-goto "hello")
   (delete-region (point) (+ 3 (point))))

  (should (equal "$ echo <>lo" (mistty-test-content :show (point))))
  (should (equal "lo" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-reconcile-delete-last-word (:type all :shell (bash zsh fish nushell))
  (mistty-send-text "echo hello world")
  (mistty-run-command
   (save-excursion
     (mistty-test-goto " world")
     (delete-region (point) (point-max))))
  (should (equal "$ echo hello<>" (mistty-test-content :show (point))))
  (should (equal "hello" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-reconcile-delete-on-long-prompt (:term-size '(20 . 20) :type all)
  (mistty-run-command
   (insert "echo one two three four five six seven eight nine"))
  (mistty-wait-for-output :str "nine" :cursor-at-end t)

  (mistty-run-command
   (mistty-test-goto-after "nine"))
  (mistty-run-command
   (backward-kill-word 1))
  (should (equal (concat "$ echo one two three\n"
                         " four five six seven\n"
                         " eight <>")
                 (mistty-test-content :show (point))))

  (mistty-run-command
   (backward-kill-word 1))
  (should (equal (concat "$ echo one two three\n"
                         " four five six seven\n"
                         " <>")
                 (mistty-test-content :show (point)))))

(mistty-deftest mistty-test-reconcile-delete-nobracketed-paste
    (:shell ((bash mistty-test-nobracketed-paste-setup)) :type all)
  (mistty-run-command (insert "echo"))

  (mistty-run-command
   (delete-region (mistty-test-pos "echo")
                  (mistty-test-pos-after "echo")))

  (should (equal "$ <>" (mistty-test-content :show (point)))))

(mistty-deftest mistty-test-fish-reconcile-large-multiline-delete (:shell fish :type all)
  (mistty-send-text "for idx in (seq 10)\necho this is a very long string to be deleted $idx\nend")

  (mistty-run-command
   (goto-char (point-min))
   (search-forward "this is a very long string to be deleted")
   (goto-char (match-beginning 0))
   (delete-region (match-beginning 0) (match-end 0))
   (insert "foo"))
  (mistty-wait-for-output :str "foo")

  (should (equal (concat "$ for idx in (seq 10)\n"
                         "      echo foo $idx\n"
                         "  end")
                 (mistty-test-content))))

(mistty-deftest mistty-test-reconcile-replace (:type all :shell (bash fish zsh nushell))
  (mistty-send-text "echo hello")
  (mistty-run-command
   (goto-char (point-min))
   (search-forward "hello")
   (replace-match "bonjour" nil t))

  (should (equal "$ echo bonjour<>" (mistty-test-content :show (point))))
  (should (equal "bonjour" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-reconcile-replace-with-point-outside-of-change
    (:type all :shell (bash fish zsh))
  (mistty-send-text "echo hello, hello")
  (mistty-run-command
   (goto-char (point-min))
   (while (search-forward "hello" nil t)
     (replace-match "bonjour" nil t))
   (mistty-test-goto "echo"))

  (should (equal "$ <>echo bonjour, bonjour" (mistty-test-content :show (point))))
  (should (equal "bonjour, bonjour" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-reconcile-replace-with-point-after-change
    (:type all :shell (bash fish zsh))
  (mistty-send-text "echo hello, hello world")
  (mistty-run-command
   (goto-char (point-min))
   (while (search-forward "hello" nil t)
     (replace-match "bonjour" nil t))
   (mistty-test-goto "world"))

  (should (equal "$ echo bonjour, bonjour <>world"
                 (mistty-test-content :show (point)))))

(mistty-deftest mistty-test-reconcile-multiple-replace
    (:type all :shell (bash fish zsh))
  (mistty-send-text "echo boo boo, white goat")
  (mistty-run-command
   (goto-char (point-min))
   (while (search-forward "boo" nil t)
     (replace-match "baa" nil t))
   (goto-char (point-min))
   (search-forward "white goat")
   (replace-match "black sheep" nil t)
   (mistty-test-goto "black"))

  (should (equal "$ echo baa baa, <>black sheep" (mistty-test-content :show (point))))
  (should (equal "baa baa, black sheep"
                 (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-reconcile-multiple-replace-keep-pointer
    (:type all :shell (bash fish zsh))
  (mistty-send-text "echo boo boo, black sheep")

  (mistty-run-command
   (mistty-test-goto "echo"))
  (should (equal (point) (mistty-cursor)))

  (mistty-run-command
   (goto-char (point-min))
   (while (search-forward "boo" nil t)
     (replace-match "baa" nil t))
   (mistty-test-goto "echo"))
  ;; At the end of this command, replay runs. The point is at cursor
  ;; at the beginning, but it doesn't mean that it the point must be
  ;; moved to the cursor at the end.

  (should (equal "$ <>echo baa baa, black sheep"
                 (mistty-test-content :show (point)))))

(mistty-deftest mistty-test-reconcile-with-autosuggestions (:shell fish :type all)
  ;; seed autosuggestions
  (mistty-send-text "echo hello, world")
  (mistty-send-and-wait-for-prompt)
  (let ((start (mistty--bol (point))))
    ;; The suggestions could confuse the algorithm that detects what
    ;; was inserted, causing timeout. This is the worst case: insertions
    ;; look just like cursor movements.
    (mistty-run-command
     (insert "echo h"))
    (mistty-wait-for-output :str "world" :start start)
    (should (equal "$ echo h<>ello, world"
                   (mistty-test-content :show (point) :start start)))
    (mistty-run-command
     (insert "el"))
    (should (equal "$ echo hel<>lo, world"
                   (mistty-test-content :show (point) :start start)))
    (mistty-run-command
     (insert "lo"))
    (should (equal "$ echo hello<>, world"
                   (mistty-test-content :show (point) :start start)))))

(mistty-deftest mistty-test-reconcile-quick-single-char-changes
    (:type all :shell (bash fish zsh nushell))
  (goto-char (mistty-cursor))

  ;; nowait lets mistty join the replays together.
  (cl-loop for key across "echo ok"
           do (mistty-run-command-nowait
               (self-insert-command 1 key)))

  (should (equal "$ echo ok<>" (mistty-test-content :show (point))))
  (should (equal "ok" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-reconcile-quick-single-insert-changes (:type all)
  ;; nowait lets mistty join the replays together.
  (mistty-run-command-nowait
   (goto-char (mistty-cursor))
   (insert "echo"))
  (mistty-run-command-nowait
   (insert " baa"))
  (mistty-run-command-nowait
   (insert " baa"))
  (mistty-run-command-nowait
   (insert " black"))
  (mistty-run-command
   (insert " sheep"))
  (should (equal "$ echo baa baa black sheep<>" (mistty-test-content :show (point))))
  (should (equal "baa baa black sheep" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-reconcile-quick-bad-single-insert-changes (:type all)
  ;; nowait lets mistty join and queue the replays.
  (mistty-run-command-nowait
   (goto-char (mistty-cursor))
   (insert "echo "))
  (mistty-run-command-nowait
   (insert "baa "))
  ;; This replay is made in such a way that it cannot be appended on
  ;; purpose, to test that this case is handled properly.
  (mistty-run-command-nowait
   (delete-region (- (point) 3) (point))
   (insert "baa "))
  (mistty-run-command-nowait
   (insert "black "))
  (mistty-run-command
   (insert "sheep"))
  (should (equal "$ echo bbaa black sheep<>" (mistty-test-content :show (point))))
  (should (equal "bbaa black sheep" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-reconcile-empty-modification (:type all)
  (mistty-run-command
   (insert "echo world")
   (mistty-test-goto "world"))

  ;; This empty modification will just be skipped
  (mistty-run-command
   (insert "j")
   (delete-region (1- (point)) (point)))

  ;; Make sure reconciliation still works.
  (mistty-run-command
   (insert "hello "))

  (should (equal "$ echo hello <>world"
                 (mistty-test-content :show (point)))))

(mistty-deftest mistty-test-change-before-prompt (:type all)
  (let (beg end)
    (mistty-send-text "echo hello")
    (save-excursion
      (setq beg (mistty-test-goto "hello"))
      (setq end (mistty-test-goto-after "hello")))
    (mistty-send-and-wait-for-prompt)
    (mistty-send-text "echo world")
    (should (equal "$ echo hello\nhello\n$ echo world<>" (mistty-test-content :show (point))))
    (mistty-run-command
     (delete-region beg end)
     (goto-char beg)
     (insert "bonjour"))
    ;; the modification is available and the point is after the insertion
    (should (equal "$ echo bonjour<>\nhello\n$ echo world" (mistty-test-content :show (point))))

    ;; the next command executes normally and doesn't revert the
    ;; modification, though it moves the point.
    (mistty-test-goto "world")
    (mistty-send-and-wait-for-prompt)
    (should (equal "$ echo bonjour\nhello\n$ echo world\nworld\n$ <>"
                   (mistty-test-content :show (point))))))

(mistty-deftest mistty-test-send-command-because-at-prompt (:selected t :type all)
  (mistty-send-text "echo hello")
  (should (equal "hello" (mistty-send-and-capture-command-output
                          (lambda ()
                            (execute-kbd-macro (kbd "RET"))))))
  (should (equal "$ echo hello\nhello\n$" (mistty-test-content))))

(mistty-deftest mistty-test-send-command-is-queued (:type all)
  (mistty--enqueue mistty--queue (mistty--stuck-interaction "echo ok"))
  (mistty-send-and-wait-for-prompt
   :send (lambda ()
           (mistty-send-command)
           ;; send-command is added to the queue. It must not execute, not
           ;; even partially, until 'echo ok' has appeared.
           (should-not mistty-goto-cursor-next-time)
           (should (equal "$ <>" (mistty-test-content :show (point))))
           (mistty--send-string mistty-proc "echo ok")))
  (should (equal "$ echo ok\nok\n$ <>" (mistty-test-content :show (point)))))

(mistty-deftest mistty-test-send-newline-because-not-at-prompt (:selected t :type all)
  (mistty-send-text "echo hello")
  (mistty-send-and-wait-for-prompt)
  (mistty-run-command
   (mistty-test-goto "hello"))
  (execute-kbd-macro (kbd "RET"))
  (should (equal "$ echo\n<>hello\nhello\n$" (mistty-test-content :show (point)))))

(mistty-deftest mistty-test-send-newline-because-not-at-prompt-multiline (:selected t :type all)
  (mistty-run-command
   (insert "echo hello\necho world"))
  (mistty-send-and-wait-for-prompt)
  (mistty-run-command
   (mistty-test-goto "hello"))
  (execute-kbd-macro (kbd "RET"))
  (should (equal "$ echo\n<>hello\necho world\nhello\nworld\n$" (mistty-test-content :show (point)))))

(ert-deftest mistty-test-send-tab-to-complete  ()
  (mistty-with-test-buffer ()
    (mistty-send-text "ech world")
    ;; Move the point before doing completion, to make sure that
    ;; mistty-send-if-at-prompt moves the cursor to the right position
    ;; before sending TAB.
    (mistty-run-command
     (mistty-test-goto-after "ech"))
    (should (equal "$ ech<> world" (mistty-test-content :show (point))))
    (mistty-send-key 1 "\t")
    (mistty-wait-for-output :str "echo")
    (should (equal "$ echo<> world" (mistty-test-content :show (point))))))

(mistty-deftest mistty-test-tab-command (:type all)
  (mistty-send-text "ech world")
  (mistty-run-command
   (mistty-test-goto-after "ech"))
  (should (equal "$ ech<> world" (mistty-test-content :show (point))))
  (mistty-run-command
   (mistty-tab-command))
  (mistty-wait-for-output :str "echo")
  (should (equal "$ echo<> world" (mistty-test-content :show (point)))))

(mistty-deftest mistty-test-tab-command-inhibited (:type all)
  (mistty-send-text "ech world")
  (mistty-run-command
   (mistty-test-goto-after "ech"))
  (should (equal "$ ech<> world" (mistty-test-content :show (point))))
  (mistty-report-long-running-command 'test t)
  (mistty-run-command
   (mistty-tab-command))
  (mistty-wait-for-output :str "ech\t")
  (should (equal "$ ech\t<> world" (mistty-test-content :show (point)))))

(ert-deftest mistty-test-process-hooks-with-normal-exit/eterm ()
  (let ((mistty-after-process-start-hook nil)
        (mistty-after-process-end-hook nil)
        (mistty-terminal-type 'eterm)
        calls term-proc)
    (add-hook 'mistty-after-process-start-hook
              (lambda () (push `(start
                                 ,(eq 'mistty-mode major-mode)
                                 ,(and (process-live-p mistty-proc) t))
                               calls)))
    (add-hook 'mistty-after-process-end-hook
              (lambda (proc) (push `(end
                                     ,(eq 'mistty-mode major-mode)
                                     ,(not (and (process-live-p proc) t))
                                     ,(eq 'exit (and (processp proc) (process-status proc)))
                                     ,(null mistty-proc))
                                   calls)))

    (ert-with-test-buffer ()
      ;; mistty-with-test-buffer clears
      ;; mistty-after-process-start-hook, so can't be used here.
      (mistty-mode)
      (mistty-exec (list mistty-test-bash-exe "--noprofile" "--norc" "-i"))
      (setq term-proc mistty-proc)
      (should (equal (length calls) 1))
      (mistty-wait-for-output :str "$")
      (mistty-send-text "exit")
      (mistty-send-command)
      (mistty-wait-for-proc-to-die term-proc)
      (should (equal '((start t t) (end t t t t)) (nreverse calls))))))

(ert-deftest mistty-test-process-hooks-with-normal-exit/alacritty ()
  (let ((mistty-after-process-start-hook nil)
        (mistty-after-process-end-hook nil)
        (mistty-terminal-type 'alacritty)
        calls term-proc)
    (add-hook 'mistty-after-process-start-hook
              (lambda () (push `(start
                                 ,(eq 'mistty-mode major-mode)
                                 ,(and (process-live-p mistty-proc) t))
                               calls)))
    (add-hook 'mistty-after-process-end-hook
              (lambda (proc) (push `(end
                                     ,(eq 'mistty-mode major-mode)
                                     ,(not (and (process-live-p proc) t))
                                     ,(eq 'exit (and (processp proc) (process-status proc)))
                                     ,(null mistty-proc))
                                   calls)))

    (ert-with-test-buffer ()
      ;; mistty-with-test-buffer clears
      ;; mistty-after-process-start-hook, so can't be used here.
      (mistty-mode)
      (mistty-exec (list mistty-test-bash-exe "--noprofile" "--norc" "-i"))
      (setq term-proc mistty-proc)
      (should (equal (length calls) 1))
      (mistty-wait-for-output :str "$")
      (mistty-send-text "exit")
      (mistty-send-command)
      (mistty-wait-for-proc-to-die term-proc)
      (should (equal '((start t t) (end t t t t)) (nreverse calls))))))

(ert-deftest mistty-test-kill-proc-when-work-buffer-is-killed/eterm ()
  (let (proc)
    (mistty-with-test-buffer (:type eterm)
      (setq proc mistty-proc))
    (mistty-wait-for-proc-to-die proc)))

(ert-deftest mistty-test-kill-proc-when-work-buffer-is-killed/alacritty ()
  (let (proc)
    (mistty-with-test-buffer (:type alacritty)
      (setq proc mistty-proc))
    (mistty-wait-for-proc-to-die proc)))

(mistty-deftest mistty-test-kill-term-buffer-but-keep-work-buffer/eterm (:type eterm)
  (let ((calls (list)))
    (add-hook 'mistty-after-process-end-hook
              (lambda (proc)
                (push `(end ,(and (processp proc) (process-status proc)))
                      calls)))

    (let ((term-proc mistty-proc))
      (kill-buffer (process-buffer term-proc))
      (mistty-wait-for-proc-to-die term-proc)
      (mistty-wait-for-output :str "Terminal killed." :start (point-min))
      (should (equal (point) (point-max))))
    (should (equal '((end signal)) calls))))

(mistty-deftest mistty-test-kill-term-buffer-but-keep-work-buffer/alacritty (:type alacritty)
  (mistty-run-command
   (insert "echo one"))
  (mistty-send-and-wait-for-prompt)
  (let ((term-buffer (mistty--term-alacritty-buf mistty--term)))
    ;; There should be one, since the buffer was modified
    (should term-buffer)
    (kill-buffer term-buffer))
  (mistty-run-command
   (insert "echo two"))
  (mistty-send-and-wait-for-prompt)
  (should (equal "$ echo one\none\n$ echo two\ntwo\n$"
                 (mistty-test-content))))

(mistty-deftest mistty-test-proc-exits (:type all)
  (let ((proc mistty-proc))
    (mistty-send-text "exit")
    (mistty-send-command)
    (mistty-wait-for-output :str "finished" :start (point-min))
    (mistty-wait-for-proc-to-die proc)))

(mistty-deftest mistty-test-scroll-with-long-command (:type all)
  (let ((loop-command "for i in {0..49}; do echo line $i; done"))
    (mistty-send-text loop-command)
    (should (equal (concat "$ " loop-command "<>") (mistty-test-content :show (point))))
    (mistty-send-and-wait-for-prompt)
    (should
     (equal
      (concat
       "$ for i in {0..49}; do echo line $i; done\n"
       (mapconcat (lambda (i)
                    (format "line %d" i))
                  (number-sequence 0 49)
                  "\n"))
      (mistty-test-content :strip-last-prompt t)))))

(mistty-deftest mistty-test-scroll-with-many-commands (:type all)
  (let ((loop-command "for i in {0..4}; do echo line $i; done"))
    (dotimes (_ 10)
      (mistty-send-text loop-command)
      (should (equal (mapconcat (lambda (i) (format "line %d" i)) (number-sequence 0 4) "\n")
                     (mistty-send-and-capture-command-output nil nil 'nopointer))))))

(mistty-deftest mistty-test-bracketed-paste (:type all)
  (should (equal mistty-bracketed-paste t))
  (mistty-send-text "printf '(%s/%s) ? ' y n && read yesorno && echo answer: $yesorno")
  (mistty-send-and-wait-for-prompt :prompt "(y/n) ? ")
  (should (equal mistty-bracketed-paste nil))
  (mistty-send-text "no")
  (should (equal "answer: no" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-bol-eol-outside-of-prompt (:type all)
  (mistty-send-text "for i in a b c; do echo line $i; done")
  (mistty-send-and-wait-for-prompt)

  ;; outside of a prompt, just call beginning of line/end of line
  (mistty-test-goto "line b")
  (goto-char (+ 4 (point)))
  (should (equal
           (concat "$ for i in a b c; do echo line $i; done\n"
                   "line a\n"
                   "line<> b\n"
                   "line c\n"
                   "$")
           (mistty-test-content :show (point))))
  (mistty-run-command
   (mistty-beginning-of-line))
  (should (equal
           (concat "$ for i in a b c; do echo line $i; done\n"
                   "line a\n"
                   "<>line b\n"
                   "line c\n"
                   "$")
           (mistty-test-content :show (point))))

  (mistty-run-command
   (let ((this-command 'mistty-end-of-line-or-goto-cursor)
         (last-command nil))
     (mistty-end-of-line-or-goto-cursor)))
  (should (equal
           (concat "$ for i in a b c; do echo line $i; done\n"
                   "line a\n"
                   "line b<>\n"
                   "line c\n"
                   "$")
           (mistty-test-content :show (point))))

  ;; the second time it's called, mistty-end-of-line-or-goto-cursor goes
  ;; to the cursor
  (mistty-run-command
   (let ((this-command 'mistty-end-of-line-or-goto-cursor)
         (last-command 'mistty-end-of-line-or-goto-cursor))
     (mistty-end-of-line-or-goto-cursor)))
  (should (equal
           (concat "$ for i in a b c; do echo line $i; done\n"
                   "line a\n"
                   "line b\n"
                   "line c\n"
                   "$ <>")
           (mistty-test-content :show (point)))))

(mistty-deftest mistty-test-bol-eol-in-prompt (:type all)
  (mistty-send-text "echo hello, world")

  (mistty-test-goto "hello")
  (mistty-run-command
   (call-interactively #'mistty-beginning-of-line))
  (mistty-wait-for-output :str "$ " :cursor-at-end t)
  (should (equal (point) (mistty-test-goto "echo")))

  (mistty-run-command
   (call-interactively #'mistty-end-of-line-or-goto-cursor))
  (mistty-wait-for-output :str "world" :cursor-at-end t)
  (should (equal (point) (mistty-test-goto-after "world"))))

(mistty-deftest mistty-test-no-bracketed-paste-bol-eol-in-possible-prompt
    (:shell ((bash mistty-test-nobracketed-paste-setup)) :type all)

  (mistty-send-text "txt=world; echo hello $txt")
  (mistty-send-and-wait-for-prompt)
  (mistty-send-text "echo foo")

  ;; on an old prompt
  (mistty-test-goto "hello $txt")
  (should (equal
           "$ txt=world; echo <>hello $txt\nhello world\n$ echo foo"
           (mistty-test-content :show (point))))
  (mistty-run-command
   (let ((last-command nil)
         (this-command 'mistty-end-of-line-or-goto-cursor))
     (call-interactively #'mistty-end-of-line-or-goto-cursor)))
  (should (equal
           "$ txt=world; echo hello $txt<>\nhello world\n$ echo foo"
           (mistty-test-content :show (point))))

  (mistty-run-command
   (let ((last-command nil)
         (this-command 'mistty-beginning-of-line))
     (call-interactively #'mistty-beginning-of-line)))
  (should (equal
           "<>$ txt=world; echo hello $txt\nhello world\n$ echo foo"
           (mistty-test-content :show (point))))

  ;; not on any prompt
  (mistty-test-goto "hello world")
  (mistty-run-command
   (let ((last-command nil)
         (this-command 'mistty-beginning-of-line))
     (call-interactively #'mistty-beginning-of-line)))
  (should (equal
           "$ txt=world; echo hello $txt\n<>hello world\n$ echo foo"
           (mistty-test-content :show (point))))

  (mistty-test-goto "hello world")
  (mistty-run-command
   (let ((last-command nil)
         (this-command 'mistty-end-of-line-or-goto-cursor))
     (call-interactively #'mistty-end-of-line-or-goto-cursor)))
  (should (equal
           "$ txt=world; echo hello $txt\nhello world<>\n$ echo foo"
           (mistty-test-content :show (point))))

  ;; on the (new) prompt (sending C-a/C-e, so the BOL position
  ;; doesn't include the prompt and we must use wait-for-output.)
  (mistty-test-goto "foo")
  (mistty-run-command
   (let ((last-command nil)
         (this-command 'mistty-beginning-of-line))
     (call-interactively #'mistty-beginning-of-line)))
  (mistty-wait-for-output
   :test (lambda ()
           (equal (point) (mistty-test-goto "echo foo"))))

  (mistty-test-goto "foo")
  (mistty-run-command
   (let ((last-command nil)
         (this-command 'mistty-beginning-of-line))
     (call-interactively #'mistty-end-of-line-or-goto-cursor)))
  (mistty-wait-for-output
   :test (lambda ()
           (equal (point) (mistty-test-goto-after "echo foo")))))

(mistty-deftest mistty-test-eol-empty-prompt (:type all :slow t)
  (goto-char (point-min))
  (let ((mistty-expected-issues '(hard-timeout)))
    (mistty-run-command
     (mistty-end-of-line-or-goto-cursor)))

  (should
   (equal "$ <>"
          (mistty-test-content :show (point)))))

(mistty-deftest mistty-test-bol-is-queued (:type all)
  (mistty-send-text "echo hello")
  (goto-char (point-min))
  (mistty--enqueue mistty--queue (mistty--stuck-interaction " world"))
  (mistty-beginning-of-line)
  ;; insert # at the beginning of the line
  (mistty--enqueue-str mistty--queue "#")
  ;; mistty-beginning-of-line should be queued should not have an
  ;; effect until "world' has been written.
  (should (equal "<>$ echo hello" (mistty-test-content :show (point))))
  (should-not mistty-goto-cursor-next-time)
  (mistty--send-string mistty-proc " world")
  (mistty-wait-for-output :str "#echo hello world" :start (point-min))
  (should (equal "$ #<>echo hello world" (mistty-test-content :show (point)))))

(mistty-deftest mistty-test-eol-is-queued (:type all)
  (mistty-send-text "echo hello")
  (goto-char (point-min))
  (mistty--enqueue mistty--queue (mistty--stuck-interaction " world"))
  (mistty-end-of-line)
  ;; insert . at the end of the line
  (mistty--enqueue-str mistty--queue ".")
  ;; mistty-end-of-line should be queued should not have an
  ;; effect until "world' has been written.
  (should (equal "<>$ echo hello" (mistty-test-content :show (point))))
  (should-not mistty-goto-cursor-next-time)
  (mistty--send-string mistty-proc " world")
  (mistty-wait-for-output :str "echo hello world." :start (point-min))
  (should (equal "$ echo hello world.<>" (mistty-test-content :show (point)))))

(mistty-deftest mistty-test-goto-cursor (:type all)
  (mistty-send-text "echo hello")
  (goto-char (point-min))
  (mistty-run-command
   (call-interactively 'mistty-goto-cursor))
  (should (equal (point) (mistty-cursor))))

(mistty-deftest mistty-test-catchup (:type all)
  (let ((count 200)
        (mistty--inhibit-fake-nl-cleanup nil))
    (ert-with-temp-file tempfile
      (with-temp-file tempfile
        (dotimes (n count)
          (insert (format "line %d\n" n))))
      (let ((cmd (format "cat '%s'" tempfile)))
        ;; the output is meant to force mistty to catchup quickly,
        ;; so lines go directly into scrollback.
        (mistty--send-string mistty-proc cmd)
        (mistty-send-and-wait-for-prompt
         :send (lambda ()
                 (mistty-run-command
                  (mistty-send-command))))

        ;; There shouldn't be any missing lines.
        (should
         (equal
          (concat
           "$ " cmd "\n"
           (mapconcat (lambda (i)
                        (format "line %d\n" i))
                      (number-sequence 0 (1- count)))
           "<2>$ <><1>")
          (mistty-test-content
           :show (list
                  ;; <>:
                  (point)
                  ;; <1>:
                  (mistty-cursor)
                  ;; <2>:
                  mistty-sync-marker))))

        ;; The scrolline zone must have been processed and the
        ;; scrolline text properties set.
        (goto-char (point-min))
        (let ((scrolline 0))
          (while (< (point) mistty-sync-marker)
            (should (equal scrolline (get-text-property (point) 'mistty-scrolline)))
            (should-not (text-property-not-all (point) (pos-eol) 'mistty-scrolline scrolline))
            (mistty-log
             "scrolline %s ok: >>%s<<"
             scrolline (buffer-substring-no-properties (point) (pos-eol)))
            (cl-incf scrolline)
            (forward-line 1)))))))

(mistty-deftest mistty-test-mistty-clear (:type all)
  (mistty-run-command
   (insert "echo one"))
  (mistty-send-and-wait-for-prompt)
  (mistty-run-command
   (insert "echo two"))
  (mistty-send-and-wait-for-prompt)
  (mistty-send-and-wait-for-prompt)
  (mistty-run-command
   (insert "echo three"))
  (mistty-send-and-wait-for-prompt)
  (mistty-clear 2)

  (setq mistty-test-content-start 1)
  (should (equal "$\n$ echo three\nthree\n$" (mistty-test-content)))

  (mistty-clear 1)
  (should (equal "$" (mistty-test-content))))

(mistty-deftest mistty-test-bash-backward-history-search (:selected t :type all)
  (mistty-run-command
   (insert "echo first"))
  (mistty-send-and-wait-for-prompt)
  (mistty-run-command
   (insert "echo second"))
  (mistty-send-and-wait-for-prompt)
  (mistty-run-command
   (insert "echo third"))
  (mistty-send-and-wait-for-prompt)
  (mistty-test-narrow (mistty--bol (point)))
  (mistty--send-string mistty-proc "\C-r")
  (mistty-wait-for-output :str "reverse")
  (should (equal "(reverse-i-search)`': <>" (mistty-test-content :show (mistty-cursor))))
  (execute-kbd-macro (kbd "e c"))
  (mistty-wait-for-output :str "`ec'")
  (should (equal "(reverse-i-search)`ec': <>echo third" (mistty-test-content :show (mistty-cursor))))
  (execute-kbd-macro (kbd "o"))
  (mistty-wait-for-output :str "`eco'")
  (should (equal "(reverse-i-search)`eco': echo s<>econd" (mistty-test-content :show (mistty-cursor))))
  (execute-kbd-macro (kbd "DEL"))
  (mistty-wait-for-output :str "`ec'")
  (should (equal "(reverse-i-search)`ec': echo s<>econd" (mistty-test-content :show (mistty-cursor))))
  (execute-kbd-macro (kbd "RET"))
  (mistty-wait-for-output :regexp "^second"))

(mistty-deftest mistty-test-skipped-spaces (:shell fish :type all)
  (mistty-send-text "for i in (seq 10)\necho line $i\nend")

  (should (equal (concat "$ for i in (seq 10)\n"
                         "[      ]echo line $i\n"
                         "[  ]end")
                 (mistty-test-content
                  :strip-last-prompt t
                  :show-property '(mistty-skip indent)))))

(mistty-deftest mistty-test-insert-long-prompt (:term-size '(20 . 20) :type all)
  (mistty-run-command
   (insert "echo one two three four five six seven eight nine"))
  (mistty-wait-for-output :str "nine" :cursor-at-end t)
  (should (equal "$ echo one two three\n four five six seven\n eight nine"
                 (mistty-test-content))))

(mistty-deftest mistty-test-keep-sync-marker-on-long-prompt (:term-size '(20 . 20) :type all)
  (mistty-run-command
   (insert "echo one two three four five six seven eight nine"))
  (mistty-wait-for-output :str "nine" :cursor-at-end t)

  ;; make sure that the newlines didn't confuse the sync marker
  (should (equal (marker-position mistty-sync-marker) (point-min))))

(mistty-deftest mistty-test-keep-pointer-on-long-prompt (:term-size '(20 . 20) :type all)
  (mistty-run-command
   (insert "echo one two three four five six seven eight nine"))
  (mistty-wait-for-output :str "nine" :cursor-at-end t)

  ;; make sure that the newlines don't confuse mistty--post-command
  ;; moving the cursor.
  (dolist (count '("three" "nine" "four"))
    (let ((goal-pos))
      (mistty-run-command
       (setq goal-pos (mistty-test-goto count)))
      (should (equal (mistty-cursor) goal-pos)))))

(mistty-deftest mistty-test-delete-fake-nl-after-long-prompts (:term-size '(20 . 20) :type all)
  (let ((mistty--inhibit-fake-nl-cleanup nil))
    (mistty-run-command
     (insert "echo one two three four five six seven eight nine"))
    (mistty-wait-for-output :str "nine" :cursor-at-end t)
    (mistty-send-and-wait-for-prompt)

    (should (equal (concat "$ echo one two three four five six seven eight nine\n"
                           "one two three four five six seven eight nine\n"
                           "$")
                   (mistty-test-content)))))

(mistty-deftest mistty-test-display-long-prompt
    (:turtles t :selected t :type all :term-size 'window)
  (delete-other-windows)

  (dolist (word '("echo" "one" "two" "three" "four" "five" "six" "seven"
                  "eight" "nine" "ten" "eleven" "twelve" "thirteen"
                  "fourteen" "fifteen" "sixteen" "seventeen" "eighteen"
                  "nineteen"))
    (mistty--send-string mistty-proc (concat word " ")))
  (mistty-send-text "twenty")
  (mistty-send-and-wait-for-prompt)

  (dolist (enabled '(t nil))
    (setq-local truncate-lines enabled)
    (turtles-with-grab-buffer ()
      (should
       (equal
        (concat
         "$ echo one two three four five six seven eight nine ten eleven twelve thirteen\n"
         "fourteen fifteen sixteen seventeen eighteen nineteen twenty\n"
         "one two three four five six seven eight nine ten eleven twelve thirteen fourtee\n"
         "n fifteen sixteen seventeen eighteen nineteen twenty\n"
         "$")
        (buffer-string))))))

(mistty-deftest mistty-test-enter-fullscreen (:selected t :type all)
  (let ((work-buffer (current-buffer))
        (win (selected-window)))
    (should (executable-find "vi"))
    (execute-kbd-macro (kbd "v i RET"))
    (mistty-wait-for-output
     :test
     (lambda ()
       (with-current-buffer work-buffer
         mistty-fullscreen)))
    ;; the buffer and window haven't changed
    (should (eq (current-buffer) work-buffer))
    (should (equal win (get-buffer-window work-buffer)))
    (should (eq t mistty-fullscreen))
    (execute-kbd-macro (kbd ": q ! RET"))
    (mistty-wait-for-output
     :test
     (lambda ()
       (with-current-buffer work-buffer
         (not mistty-fullscreen))))

    (should (eq nil mistty-fullscreen))
    (mistty-wait-for-output
     :start mistty-sync-marker
     :str "$ " :cursor-at-end t)
    (should (equal "$ vi\n$ <>"
                   (mistty-test-content :show (point))))))

(mistty-deftest mistty-test-enter-fullscreen-47/eterm (:selected t :type eterm)
  (mistty-test-enter-fullscreen "[47h" "[47l"))

(mistty-deftest mistty-test-enter-fullscreen-47-alternative-code/eterm (:selected t :type eterm)
  (mistty-test-enter-fullscreen "[?47h" "[?47l"))

(mistty-deftest mistty-test-enter-fullscreen-1047/eterm (:selected t :type eterm)
  (mistty-test-enter-fullscreen "[?1047h" "[?1047l"))

(mistty-deftest mistty-test-enter-fullscreen-1049 (:selected t :type eterm :slow t)
  (mistty-test-enter-fullscreen "[?1049h" "[?1049l"))

(defun mistty-test-enter-fullscreen (on-seq off-seq)
  (let ((work-buffer (current-buffer))
        (proc mistty-proc))

    (mistty--send-string proc
     (format "printf '\\e%sPress ENTER: ' && read && printf '\\e%sfullscreen off\\n'"
             on-seq off-seq))
    (mistty-send-command)
    (mistty-wait-for-output
     :proc proc
     :test
     (lambda ()
       (buffer-local-value 'mistty-fullscreen work-buffer)))
    (execute-kbd-macro (kbd "RET"))
    (mistty-wait-for-output
     :proc proc
     :test
     (lambda ()
       (not (buffer-local-value 'mistty-fullscreen work-buffer))))
    (mistty-wait-for-output :str "fullscreen off\n$ ")
    (should (equal (concat
                    (format "$ printf '\\e%sPress ENTER: ' && read && printf '\\e%sfullscreen off\\n'\n"
                            on-seq off-seq)
                    "fullscreen off\n"
                    "$ <>")
                   (with-current-buffer work-buffer
                     (mistty-test-content :show (mistty-cursor)))))))

(mistty-deftest mistty-test-call-fullscreen-hooks (:selected t :type all)
  (let ((work-buffer (current-buffer))
        (calls (list)))

    (add-hook 'mistty-after-process-end-hook
              (lambda (proc)
                (push `(end
                        ,mistty-fullscreen
                        ,(not (process-live-p proc)))
                      calls)))
    (add-hook 'mistty-entered-fullscreen-hook
              (lambda ()
                (push `(enter ,mistty-fullscreen) calls)))
    (add-hook 'mistty-left-fullscreen-hook
              (lambda ()
                (push `(leave ,mistty-fullscreen) calls)))

    (should (executable-find "vi"))
    (execute-kbd-macro (kbd "v i RET"))
    (mistty-wait-for-output
     :test
     (lambda ()
       (with-current-buffer work-buffer
         mistty-fullscreen)))

    (should (equal '((enter t)) calls))

    (execute-kbd-macro (kbd ": q ! RET"))
    (mistty-wait-for-output
     :test
     (lambda ()
       (with-current-buffer work-buffer
         (not mistty-fullscreen))))

    (should (equal '((enter t) (leave nil)) (nreverse calls)))))

(mistty-deftest mistty-test-live-buffer-p (:type all)
  (should (mistty-live-buffer-p (current-buffer)))
  (with-temp-buffer
    (should (not (mistty-live-buffer-p (current-buffer))))))

(mistty-deftest mistty-test-toggle (:type all)
  (mistty-send-text "echo two")
  (mistty-send-and-wait-for-prompt)

  ;; point should be at cursor
  (should (= (point) (mistty-cursor)))

  ;; point goes to the line just above terminal zone
  (mistty-toggle)
  (should (equal (concat
                  "$ echo two\n"
                  "<>two\n"
                  "$ <1>")
                 (mistty-test-content
                  :show (list (point) (mistty-cursor)))))
  ;; move point somewhere else
  (goto-char (point-min))
  (search-forward "echo tw")

  ;; point goes back to cursor
  (mistty-toggle)
  (should (= (point) (mistty-cursor)))

  (goto-char (pos-bol))
  ;; point goes back to cursor
  (mistty-toggle)
  (should (= (point) (mistty-cursor)))

  ;; point goes to the line just above terminal zone
  (mistty-toggle)
  (should (equal (concat
                  "$ echo two\n"
                  "<>two\n"
                  "$ <1>")
                 (mistty-test-content
                  :show (list (point) (mistty-cursor))))))

(mistty-deftest mistty-test-reset ( :type all)
  (mistty-send-text "echo one")
  (mistty-send-and-wait-for-prompt)
  (mistty-send-text "printf '\\ec'")
  (mistty-send-and-wait-for-prompt)
  (mistty-send-text "echo two")
  (mistty-send-and-wait-for-prompt)
  (should (equal "$ echo one\none\n$ printf '\\ec'\n$ echo two\ntwo\n$"
                 (mistty-test-content))))

(mistty-deftest mistty-test-reset-bracketed-paste-state/eterm (:type eterm)
  (mistty--send-string
   mistty-proc
   "p=':'; printf '\\e[?2004hbefore'$p; read; reset; printf 'after'$p; read")
  (mistty--send-string mistty-proc "\n")
  (mistty-wait-for-output :start (point-min) :str "before:")
  (should mistty-bracketed-paste)
  (mistty--send-string mistty-proc "\n")
  (mistty-wait-for-output :start (point-min) :str "after:")
  (should-not mistty-bracketed-paste)
  (mistty--send-string mistty-proc "\n")

  ;; make sure that the next prompt is recognized properly
  ;; despite bracketed paste having been reset
  (mistty--send-string mistty-proc "echo hello$p\n")
  (mistty-wait-for-output :start (point-min) :str "hello:"))

(mistty-deftest mistty-test-reset-bracketed-paste-state/alacritty (:type alacritty)
  ;; For the alacritty terminal, the value of mistty-bracketed-paste
  ;; in the term buffer doesn't matter.

  (mistty--send-string
   mistty-proc
   "p=':'; printf '\\e[?2004hbefore'$p; read; reset; printf 'after'$p; read")
  (mistty--send-string mistty-proc "\n")
  (mistty-wait-for-output :start (point-min) :str "before:")
  (should mistty-bracketed-paste)
  (mistty--send-string mistty-proc "\n")
  (mistty-wait-for-output :start (point-min) :str "after:")
  (should-not mistty-bracketed-paste)
  (mistty--send-string mistty-proc "\n")

  ;; make sure that the next prompt is recognized properly
  ;; despite bracketed paste having been reset
  (mistty--send-string mistty-proc "echo hello$p\n")
  (mistty-wait-for-output :start (point-min) :str "hello:"))

(mistty-deftest mistty-test-clear ( :type all)
  (mistty-send-text "echo one")
  (mistty-send-and-wait-for-prompt)
  (mistty-send-text "clear")
  (mistty-send-and-wait-for-prompt)
  (mistty-send-text "echo two")
  (mistty-send-and-wait-for-prompt)
  (should (equal "$ echo one\none\n$ clear\n$ echo two\ntwo\n$"
                 (mistty-test-content))))

(mistty-deftest mistty-test-reset-clears-scrollback (:type all)
  (mistty--term-update-options mistty--term :allow-clearing-scrollback t)
  (mistty-send-text "echo one")
  (mistty-send-and-wait-for-prompt)
  (mistty-send-text "printf '\\ec'")
  (mistty-send-command)

  ;; The normal mistty-send-and-wait-for-prompt doesn't work here,
  ;; since it wants a prompt to come after the current command.
  (mistty-wait-for-output :regexp "^\\$ $")
  (mistty-send-text "echo two")
  (mistty-send-and-wait-for-prompt)
  (should (equal "$ echo two\ntwo\n$"
                 (mistty-test-content))))

(mistty-deftest mistty-test-clear-clears-scrollback/eterm (:type eterm)
  (mistty--term-update-options mistty--term :allow-clearing-scrollback t)
  (mistty-send-text "echo one")
  (mistty-send-and-wait-for-prompt)
  (mistty-send-text "clear")
  (mistty-send-command)

  ;; The normal mistty-send-and-wait-for-prompt doesn't work here,
  ;; since it wants a prompt to come after the current command.
  (mistty-wait-for-output :regexp "^\\$ $")
  (mistty-send-text "echo two")
  (mistty-send-and-wait-for-prompt)
  (should (equal "$ echo two\ntwo\n$"
                 (mistty-test-content))))

(mistty-deftest mistty-test-clear-clears-scrollback/alacritty (:type alacritty)
  (mistty--term-update-options mistty--term :allow-clearing-scrollback t)
  (mistty-send-text "echo one")
  (mistty-send-and-wait-for-prompt)
  ;; This is what clear sends with TERM=alacritty, but in tests, TERM=xterm-256color
  (mistty-send-text "printf '\\e[H\\e[2J\\e[3J'")
  (mistty-send-command)

  ;; The normal mistty-send-and-wait-for-prompt doesn't work here,
  ;; since it wants a prompt to come after the current command.
  (mistty-wait-for-output :regexp "^\\$ $")
  (mistty-send-text "echo two")
  (mistty-send-and-wait-for-prompt)
  (should (equal "$ echo two\ntwo\n$"
                 (mistty-test-content))))

(mistty-deftest mistty-test-clear-x-doesnt-clear-scrollback/alacritty (:type alacritty)
  (mistty--term-update-options mistty--term :allow-clearing-scrollback t)
  (mistty-send-text "echo one")
  (mistty-send-and-wait-for-prompt)
  ;; This is what clear -x sends with TERM=alacritty, but in tests, TERM=xterm-256color
  (mistty-send-text "printf '\\e[H\\e[2J'")
  (mistty-send-command)
  
  ;; The normal mistty-send-and-wait-for-prompt doesn't work here,
  ;; since it wants a prompt to come after the current command.
  (mistty-wait-for-output :regexp "^\\$ $")
  (mistty-send-text "echo two")
  (mistty-send-and-wait-for-prompt)
  (should
   (equal "$ echo one\none\n$ printf '\\e[H\\e[2J'\n$ echo two\ntwo\n$"
          (mistty-test-content))))

(mistty-deftest mistty-test-clear-scrollback-to-ended-prompt/alacritty (:type alacritty)
  (mistty-send-text "echo one")
  (mistty-send-and-wait-for-prompt)
  (mistty-send-text "seq 1 30; read -p .. -n 1; printf \"$(seq 31 60)\\e[H\\e[2J\\e[3Jafter clear\\n\"")
  (mistty-send-command)
  (mistty-wait-for-output :str "30\n..")
  ;; make sure first seq output has been rendered before clearing, so
  ;; we test the clearing of lines that have been rendered and lines
  ;; that have been kept in vterm history.
  (mistty--send-string mistty-proc ".")
  (mistty-wait-for-output :str "after clear\n$ ")
  (should
   (equal (concat "$ echo one\n"
                  "one\n"
                  "$ seq 1 30; read -p .. -n 1; printf \"$(seq 31 60)\\e[H\\e[2J\\e[3Jafter clear\\n\"\n"
                  "after clear\n"
                  "$")
          (mistty-test-content))))

(mistty-deftest mistty-test-reset-clears-scrollback-to-ended-prompt/alacritty (:type alacritty)
  (mistty-send-text "echo one")
  (mistty-send-and-wait-for-prompt)
  (mistty-send-text "seq 1 30; read -p .. -n 1; printf \"$(seq 31 60)\\ecafter reset\\n\"")
  (mistty-send-command)
  (mistty-wait-for-output :str "30\n..")
  ;; make sure first seq output has been rendered before reseting
  (mistty--send-string mistty-proc ".")
  (mistty-wait-for-output :str "after reset\n$ ")
  (should
   (equal (concat "$ echo one\n"
                  "one\n"
                  "$ seq 1 30; read -p .. -n 1; printf \"$(seq 31 60)\\ecafter reset\\n\"\n"
                  "after reset\n"
                  "$")
          (mistty-test-content))))

(mistty-deftest mistty-test-reset-keeps-scrollback/eterm (:type eterm)
  (mistty-send-text "echo one")
  (mistty-send-and-wait-for-prompt)
  (mistty-send-text "printf 'before reset\\n\\ecafter reset\\n'")
  (mistty-send-and-wait-for-prompt)
  (should
   (equal (concat "$ echo one\n"
                  "one\n"
                  "$ printf 'before reset\\n\\ecafter reset\\n'\n"
                  "before reset\n"
                  "after reset\n"
                  "$")
          (mistty-test-content))))

(mistty-deftest mistty-test-scrolls-window-after-clear
    (:shell zsh :selected t :turtles t :type all :slow t)
  (mistty-send-text "echo one")
  (mistty-send-and-wait-for-prompt)
  (mistty-send-text "clear")
  (mistty-send-and-wait-for-prompt)
  (mistty-send-text "echo two")
  (mistty-send-and-wait-for-prompt)
  (should (equal "$ echo one\none\n$ clear\n$ echo two\ntwo\n$"
                 (mistty-test-content)))
  (turtles-with-grab-buffer (:win (selected-window) :point "<>")
    (should (equal "$ echo two\ntwo\n$ <>" (buffer-string)))))

(mistty-deftest mistty-test-scrolls-window-after-reset
    (:shell zsh :selected t :turtles t :type all :slow t)
  (mistty-send-text "echo one")
  (mistty-send-and-wait-for-prompt)
  (mistty-send-text "reset -Q")
  (mistty-send-and-wait-for-prompt)
  (mistty-send-text "echo two")
  (mistty-send-and-wait-for-prompt)
  (should (equal "$ echo one\none\n$ reset -Q\n$ echo two\ntwo\n$"
                 (mistty-test-content)))
  (turtles-with-grab-buffer (:win (selected-window) :point "<>")
    (should (equal "$ echo two\ntwo\n$ <>" (buffer-string)))))

(mistty-deftest mistty-test-clear-screen ( :type all)
  (mistty-send-text "echo one")
  (mistty-send-and-wait-for-prompt)
  (mistty-send-text "printf '\\e[2J\\e[H'")
  (mistty-send-and-wait-for-prompt)
  (mistty-send-text "echo two")
  (mistty-send-and-wait-for-prompt)
  (should (equal "$ echo one\none\n$ printf '\\e[2J\\e[H'\n$ echo two\ntwo"
                 (mistty-test-content :strip-last-prompt t))))

(mistty-deftest mistty-test-split-csi-sequence ( :type all)
  (mistty-send-text "printf 'o\\e[?' ; sleep 0.1 ; printf '25lk\\n'")
  (should (equal "ok" (mistty-send-and-capture-command-output)))
  (should (eq nil cursor-type))
  (mistty-send-text "printf 'o\\e[' ; sleep 0.1 ; printf '?25hk\\n'")
  (should (equal "ok" (mistty-send-and-capture-command-output)))
  (should (eq t cursor-type)))

(mistty-deftest mistty-test-hide-cursor-fullscreen (:type all)
  (let ((proc mistty-proc))
    (mistty--send-string
     proc
     "printf '\\e[?47h\\e[?25l\\n'; read -p 'Press ENTER(1)'; ")
    (mistty--send-string
     proc
     "printf '\\e[?25h\\n'; read -p 'Press ENTER(2)'; printf '\\e[?47lDONE\\n'")
    (mistty-send-command)
    (mistty-wait-for-output :regexp "^Press ENTER(1)")
    (should-not cursor-type)
    (process-send-string proc "\n")
    (mistty-wait-for-output :regexp "^Press ENTER(2)")
    (should cursor-type)
    (process-send-string proc "\n")
    (mistty-wait-for-output :regexp "^DONE")
    (should cursor-type)))

(ert-deftest mistty-test-restore-local-cursor/alacritty ()
  (let ((cursor-type 'box))
    (mistty-with-test-buffer (:type alacritty)
      (mistty-test-restore-local-cursor))))

(ert-deftest mistty-test-restore-local-cursor/eterm ()
  (let ((cursor-type 'box))
    (mistty-with-test-buffer (:type eterm)
      (mistty-test-restore-local-cursor))))

(defun mistty-test-restore-local-cursor ()
  (setq cursor-type '(bar . 2))
  (mistty-send-text "printf 'o\\e[?25lk\\n'")
  (should (equal "ok" (mistty-send-and-capture-command-output)))
  (should (eq nil cursor-type))
  (mistty-send-text "printf 'o\\e[?25hk\\n'")
  (should (equal "ok" (mistty-send-and-capture-command-output)))
  (should (equal '(bar . 2) cursor-type)))

(ert-deftest mistty-test-restore-global-cursor/alacritty ()
  (let ((cursor-type 'box))
    (mistty-with-test-buffer (:type alacritty)
      (mistty-test-restore-global-cursor))))

(ert-deftest mistty-test-restore-global-cursor/eterm ()
  (let ((cursor-type 'box))
    (mistty-with-test-buffer (:type eterm)
      (mistty-test-restore-global-cursor))))

(defun mistty-test-restore-global-cursor ()
  (mistty-send-text "printf 'o\\e[?25lk\\n'")
  (should (equal "ok" (mistty-send-and-capture-command-output)))
  (should (eq nil cursor-type))
  (mistty-send-text "printf 'o\\e[?25hk\\n'")
  (should (equal "ok" (mistty-send-and-capture-command-output)))
  (should (equal 'box cursor-type))
  (should-not (local-variable-p 'cursor-type)))

(mistty-deftest mistty-test-show-cursor-if-moved ( :type all)
  (mistty-send-text "printf 'o\\e[?25lk\\n'")
  (should (equal "ok" (mistty-send-and-capture-command-output)))
  (should (eq nil cursor-type))
  (mistty-send-text "echo ok")
  (mistty-run-command (goto-char (1- (point))))
  (should (eq t cursor-type)))

(mistty-deftest mistty-test-detect-possible-prompt ( :type all)
  (mistty-send-text
   "printf 'say %s>> ' something; read something; echo something: $something")
  (mistty-send-command)
  (mistty-wait-for-output :str "say something")

  (mistty-run-command (insert "foo"))
  (let ((prompt (mistty--get-prompt mistty--prompt-cell)))
    (should-not (null prompt))
    (should (equal 'regexp (mistty--prompt-source prompt)))
    (should (equal (mistty--scrolline-at (mistty-test-goto "say something>> "))
                   (mistty--prompt-start prompt)))
    (should (equal (1+ (mistty--prompt-start prompt))
                   (mistty--prompt-end prompt)))))

(mistty-deftest mistty-test-nobracketed-paste-just-type
    (:shell ((bash mistty-test-nobracketed-paste-setup)) :type all :selected t)
  (execute-kbd-macro (kbd "e c h o SPC o k"))
  (should (equal "ok" (mistty-send-and-capture-command-output)))

  ;; the input was identified and labelled
  (mistty-previous-input 1)
  (should (looking-at (regexp-quote "echo ok"))))

(mistty-deftest mistty-test-nobracketed-paste-move-and-type
    (:shell ((bash mistty-test-nobracketed-paste-setup)) :type all)
  (mistty-run-command (insert "echo ack"))
  (mistty-run-command
   (mistty-test-goto "ack"))
  (mistty-run-command
   (mistty-send-key 1 "n"))
  (should (equal "nack" (mistty-send-and-capture-command-output)))

  ;; the input was identified and labelled
  (mistty-previous-input 1)
  (should (looking-at (regexp-quote "echo nack"))))

(mistty-deftest mistty-test-eof (:type all)
  (let ((proc mistty-proc))
    (mistty-send-key 1 "\C-d")
    (mistty-wait-for-proc-to-die proc)))

(mistty-deftest mistty-test-nobracketed-paste-delchar
    (:shell ((bash mistty-test-nobracketed-paste-setup)) :type all)

  (mistty-run-command (insert "echo nok"))

  (mistty-run-command
   (mistty-test-goto "nok"))

  (mistty-run-command
   (mistty-send-key 1 "\C-d"))
  (mistty-wait-for-output :str "$ echo ok")

  (should (equal "$ echo <>ok"
                 (mistty-test-content :show (mistty-cursor))))

  ;; deleted the first 1, the command-line is now 1 + 1
  (should (equal "ok" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-nobracketed-paste-edit-prompt
    (:shell ((bash mistty-test-nobracketed-paste-setup)) :type all)
  (mistty-run-command
   (insert "echo ok"))

  (should (equal "ok" (mistty-send-and-capture-command-output)))

  (should (equal "$ echo ok\nok\n$ <>"
                 (mistty-test-content :show (point))))

  ;; the input was identified and labelled
  (mistty-previous-input 1)
  (should (equal "$ <>echo ok\nok\n$"
                 (mistty-test-content :show (point)))))

(mistty-deftest mistty-test-zsh-completion-and-previous-input (:shell zsh :type all)
  (ert-with-temp-directory tempdir
    (dotimes (i 10)
      (with-temp-file (format "%sfile%d" tempdir i)))

    (let ((mistty--inhibit-fake-nl-cleanup nil) echo-start ls-start)
      (mistty--send-string mistty-proc (format "cd '%s'" tempdir))
      (mistty-wait-for-output :str "/'" :cursor-at-end t)
      (mistty-send-and-wait-for-prompt)

      (setq echo-start (pos-bol))
      (mistty-send-text "echo foobar")
      (mistty-send-and-wait-for-prompt)

      (setq ls-start (pos-bol))
      (mistty-send-text "ls f")
      (mistty-run-command
       (mistty-tab-command))
      (mistty-wait-for-output :str "ile" :cursor-at-end t)
      (should (equal "$ ls file<>"
                     (mistty-test-content :start ls-start :show (point))))

      (mistty-run-command
       (mistty-tab-command))
      (mistty-wait-for-output :str "file9")
      (mistty-wait-for-output :str "$ ls file" :cursor-at-end t :start ls-start)
      (should
       (equal
        (concat "$ ls file<>\n"
                "file0  file1  file2  file3  file4  file5  file6  file7  file8  file9")
        (mistty-test-content :start ls-start :show (point))))

      (mistty-previous-output 1)

      (should
       (equal
        (concat "$ echo foobar\n"
                "<>foobar\n"
                "$ ls file\n"
                "file0  file1  file2  file3  file4  file5  file6  file7  file8  file9")
        (mistty-test-content :start echo-start :show (point))))

      (mistty-goto-cursor)
      (mistty-send-text "3")
      (mistty-send-and-wait-for-prompt)
      (mistty-wait-for-output :str "$ " :cursor-at-end t :start mistty-sync-marker)

      (should (equal "$ ls file3\nfile3\n$ <>"
                     (mistty-test-content :start ls-start :show (point))))

      (mistty-previous-output 1)

      (should (equal "$ ls file3\n<>file3\n$"
                     (mistty-test-content :start ls-start :show (point)))))))

(mistty-deftest mistty-test-zsh-bash-style-completion-and-previous-input (:shell zsh :type all)
  (ert-with-temp-directory tempdir
    (dotimes (i 10)
      (with-temp-file (format "%sfile%d" tempdir i)))
    (let ((mistty--inhibit-fake-nl-cleanup nil) echo-start ls-start)
      (mistty--send-string mistty-proc "setopt no_always_last_prompt no_list_ambiguous")
      (mistty-send-and-wait-for-prompt)
      (mistty--send-string mistty-proc (format "cd '%s'" tempdir))
      (mistty-send-and-wait-for-prompt)

      (setq echo-start (pos-bol))
      (mistty-send-text "echo foobar")
      (mistty-send-and-wait-for-prompt)

      (setq ls-start (pos-bol))
      (mistty--send-string mistty-proc "ls f\t")
      (mistty-wait-for-output :str "ls file")
      (should
       (equal
        (concat "$ ls file\n"
                "file0  file1  file2  file3  file4  file5  file6  file7  file8  file9\n"
                "$ ls file<>")
        (mistty-test-content :start ls-start :show (point))))

      (mistty-previous-output 1)

      (should
       (equal
        (concat "$ echo foobar\n"
                "<>foobar\n"
                "$ ls file\n"
                "file0  file1  file2  file3  file4  file5  file6  file7  file8  file9\n"
                "$ ls file")
        (mistty-test-content :start echo-start :show (point))))

      (mistty-goto-cursor)
      (mistty-end-of-line)
      (mistty-send-text "3")
      (mistty-send-and-wait-for-prompt)

      (should
       (equal
        (concat "$ ls file\n"
                "file0  file1  file2  file3  file4  file5  file6  file7  file8  file9\n"
                "$ ls file3\n"
                "file3\n"
                "$ <>")
        (mistty-test-content :start ls-start :show (point))))

      (mistty-run-command
       (mistty-previous-output 1))

      (should
       (equal (concat "$ ls file\n"
                      "file0  file1  file2  file3  file4  file5  file6  file7  file8  file9\n"
                      "$ ls file3\n"
                      "<>file3\n"
                      "$")
              (mistty-test-content :start ls-start :show (point)))))))

(mistty-deftest mistty-test-zsh-bash-style-completion-and-scroll (:shell zsh :type all)
  (ert-with-temp-directory tempdir
    (dotimes (i 10)
      (with-temp-file (format "%sfile%d" tempdir i)))
    (let (ls-start)
      (mistty--send-string mistty-proc "setopt no_always_last_prompt no_auto_menu no_list_ambiguous")
      (mistty-send-and-wait-for-prompt)
      (mistty--send-string mistty-proc (format "cd '%s'" tempdir))
      (mistty-send-and-wait-for-prompt)

      (setq ls-start (pos-bol))
      (mistty--send-string mistty-proc "ls f\t")
      (mistty-wait-for-output :str "ls file")
      (should
       (equal
        (concat "$ ls file\n"
                "file0  file1  file2  file3  file4  file5  file6  file7  file8  file9\n"
                "$ ls file<>")
        (mistty-test-content :start ls-start :show (point))))

      (mistty--send-string mistty-proc (make-string 10 ?\t))
      (mistty--send-string mistty-proc ".")
      (mistty-wait-for-output :str "ls file.")

      ;; Excessive scrolling could cause MisTTY to leave active
      ;; prompt state, which would make the prompt not editable with
      ;; Emacs commands anymore. Test that.
      (mistty-run-command
       (mistty-test-goto "ls file.")
       (delete-region (point) (1- (match-end 0)))
       (insert "echo ok"))
      (let ((start (pos-bol)))
        (mistty-send-and-wait-for-prompt)
        (should
         (equal
          (concat
           "$ echo ok.\n"
           "ok.")
          (mistty-test-content
           :start start :strip-last-prompt t)))))))

(mistty-deftest mistty-test-nobracketed-paste-edit-before-prompt
  (:shell ((bash mistty-test-nobracketed-paste-setup)) :type all)

  (mistty-run-command
   (insert "echo $((1 + 1))"))
  (should (equal "2" (mistty-send-and-capture-command-output)))

  (mistty-run-command
   (insert "echo $((3 + 3))"))
  (should (equal "6" (mistty-send-and-capture-command-output)))

  (mistty-run-command
   (insert "echo $((5 + 5))"))

  (mistty-run-command
   (save-excursion
     (goto-char (point-min))
     (while (search-forward "+" nil 'noerror)
       (replace-match "*"))))

  ;; The last prompt became 5 * 5
  (should (equal "25" (mistty-send-and-capture-command-output)))

  ;; the text of the previous prompts was modified, too.
  (mistty-test-goto "1 * 1")
  (mistty-test-goto "3 * 3"))

(ert-deftest mistty-test-last-non-ws ()
  (ert-with-test-buffer ()
    (insert "This is a test\t   \r\n   \n  \t ")
    (goto-char (point-min))
    (should (equal (save-excursion (mistty-test-goto-after "test"))
                   (mistty--last-non-ws)))))

(ert-deftest mistty-test-positional ()
  (let ((mistty-positional-keys "\t\C-k\C-w"))
    (should (mistty-positional-p (kbd "TAB")))
    (should (mistty-positional-p (kbd "C-k")))
    (should (mistty-positional-p (kbd "C-w")))
    (should (not (mistty-positional-p (kbd "C-a"))))
    (should (not (mistty-positional-p (kbd "C-e"))))
    (should (mistty-positional-p (kbd "a")))
    (should (mistty-positional-p (kbd "α")))
    (should (not (mistty-positional-p (kbd "C-x C-c"))))
    (should (not (mistty-positional-p (kbd "M-g"))))))

(mistty-deftest mistty-test-send-key ( :type all)
  (cl-loop for key across "echo "
           do (mistty-run-command
               (mistty-send-key 1 (char-to-string key))))
  (mistty-run-command
   (mistty-send-key 3 "a"))

  (should (equal "aaa" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-send-key-interactive (:selected t :type all)
  (execute-kbd-macro (kbd "e c h o SPC C-u 3 a"))
  (should (equal "aaa" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-send-key-is-queued ( :type all)
  (goto-char (point-min)) ;; should be moved by mistty-send-key
  (mistty--enqueue mistty--queue (mistty--stuck-interaction "ok."))
  (mistty-send-key 1 (kbd "a"))
  (should-not mistty-goto-cursor-next-time)
  (should-not buffer-undo-list)
  (mistty--send-string mistty-proc "ok.")
  (mistty-wait-for-output :str "ok.a" :start (point-min))
  (should buffer-undo-list)
  (should (equal "$ ok.a<>" (mistty-test-content :show (point)))))

(mistty-deftest mistty-test-self-insert ( :type all)
  (cl-loop for key across "echo"
           do (mistty-run-command-nowait
               (self-insert-command 1 key)))

  (mistty-wait-for-output :str "echo"))

(mistty-deftest mistty-test-delete-char ( :type all)
  (mistty-send-text "echo hello world")
  (mistty-run-command
   (mistty-test-goto-after "hell"))

  (mistty-delete-char)
  (mistty-wait-for-output :str "echo hell world" :start (point-min))

  (mistty-delete-char -3)
  (mistty-wait-for-output :str "echo h world" :start (point-min))

  (mistty-backward-delete-char 2)
  (mistty-wait-for-output :str "echo world" :start (point-min))

  (mistty-backward-delete-char -3)
  (mistty-wait-for-output :str "echorld" :start (point-min)))

(mistty-deftest mistty-test-commands-after-buffer-change (:type all)
  (mistty-run-command
   (insert "achoo")

   ;; now that the buffer has been modified, all the mistty- command
   ;; below should just modify the buffer, otherwise the changes would
   ;; happen out of order.
   (mistty-backward-delete-char)
   (mistty-beginning-of-line)
   (forward-char 2)
   (mistty-self-insert 1 ?e)
   (mistty-delete-char)
   (mistty-end-of-line)
   (mistty-self-insert 1 ?\ )
   (mistty-send-string "foo"))
  (mistty-send-command)

  (mistty-wait-for-output :regexp "^foo" :cursor-at-end nil)
  (mistty-wait-for-output :str "$ " :cursor-at-end t :start mistty-sync-marker)

  (should (equal "$ echo foo\nfoo\n$ <>" (mistty-test-content :show (point)))))

(mistty-deftest mistty-test-mixed-commands (:type all)
  (mistty-run-command
   (insert "fooo")
   (should (mistty--active-changeset))

   ;; this one just modifies the buffer
   (mistty-backward-delete-char)

   ;; mistty-send-key captures the change and then the other commands
   ;; sends keys directly to the terminal
   (mistty-send-key 1 (kbd "C-a"))
   (should-not (mistty--active-changeset))
   (mistty-send-string "echo")
   (mistty-send-key 1 (kbd "SPC"))
   (should-not (mistty--active-changeset)))

  (mistty-send-command)

  (mistty-wait-for-output :regexp "^foo")
  (mistty-wait-for-output :str "$ " :cursor-at-end t :start mistty-sync-marker)

  (should (equal "$ echo foo\nfoo\n$ <>"
                 (mistty-test-content :show (point)))))

(mistty-deftest mistty-test-send-string-direct (:type all)
  (mistty-send-string "echo hello" 'direct)
  (mistty-wait-for-output :str "echo hello" :cursor-at-end t)

  ;; active changeset
  (mistty-run-command
   (insert " world")
   (should (mistty--active-changeset))
   (should (equal '(mistty-error-busy)
                  (should-error (mistty-send-string "foo" 'direct)
                                :type 'mistty-error-busy)))
   ;; buffer should not have been changed
   (should (equal "$ echo hello world<>"
                  (mistty-test-content :show (point)))))
  (mistty-wait-for-output :str "echo hello world" :cursor-at-end t)

  ;; long-running command
  (mistty-report-long-running-command 'test t)
  (should (equal '(mistty-error-busy)
                 (should-error (mistty-send-string "foo" 'direct)
                               :type 'mistty-error-busy)))
  (should (equal "$ echo hello world<>"
                 (mistty-test-content :show (point)))))

(mistty-deftest mistty-test-send-last-key (:selected t :type all)
  (local-set-key (kbd "C-c C-w") 'mistty-send-last-key)
  (mistty-send-text "echo abc def")
  (execute-kbd-macro (kbd "C-c C-w"))
  (mistty-wait-for-output :regexp "abc *$")
  (should (equal "abc" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-C-q (:selected t :type all)
  (mistty-send-text "echo abc def")
  (execute-kbd-macro (kbd "C-q C-w"))
  (mistty-wait-for-output :regexp "abc *$")
  (should (equal "abc" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-capture-keyboard  (:selected t :type all)
  (mistty-send-text "echo abc def")
  (ert-simulate-keys '(?\C-w ?g ?i ?j ?\C-b ?\C-b ?h ?\C-e ?\C-g)
    (mistty-capture-keyboard))
  (mistty-wait-for-output :str "ghij" :cursor-at-end t)
  (should (equal "abc ghij" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-capture-keyboard-paste  (:selected t :type all)
  (mistty-send-text "echo abc def")
  (ert-simulate-keys '((xterm-paste "hello\necho worl") ?d ?\C-g)
    (mistty-capture-keyboard))
  (mistty-wait-for-output :str "world" :cursor-at-end t)
  (should (equal
           (concat "$ echo abc defhello\n"
                   "echo world")
           (mistty-test-content))))

(mistty-deftest mistty-test-revert-insert-after-prompt (:shell zsh :type all)
  (dotimes (i 3)
    (mistty-send-text (format "function toto%d { echo %d; }" i i))
    (mistty-send-and-wait-for-prompt))
  (let ((start (copy-marker (mistty--bol (mistty-cursor)))))
    (mistty--send-string mistty-proc "toto\t")

    ;; This test goes outside the prompt on purpose, which is why a
    ;; timeout is expected.
    (let ((mistty-expected-issues '(hard-timeout)))
      (mistty-wait-for-output
       :test (lambda ()
               (save-excursion
                 (goto-char (point-min))
                 (search-forward-regexp "^toto" nil 'noerror))))
      (mistty-run-command
       ;; insert foobar within the set of results
       (mistty-test-goto-after "toto1")
       (insert "foobar")
       (mistty-test-goto-after "$ toto"))
      (should (equal "$ toto<>\ntoto0  toto1  toto2"
                     (mistty-test-content :start start :show (point)))))))

(mistty-deftest mistty-test-revert-replace-after-prompt (:shell zsh :type all)
  (dotimes (i 10)
    (mistty-send-text (format "function toto%d { echo %d; };" i i))
    (mistty-send-and-wait-for-prompt))
  (let ((start (pos-bol))
        (mistty-expected-issues '(hard-timeout)))
    (mistty-send-text "toto")
    (mistty-run-command
     (mistty-tab-command))
    (mistty-wait-for-output :regexp "toto8 +toto9")
    (mistty-run-command
     (save-excursion
       (goto-char (mistty-cursor))
       (while (search-forward "toto" nil t)
         (replace-match "tata" nil t))))

    (should (equal
             "$ toto\ntoto0  toto1  toto2  toto3  toto4  toto5  toto6  toto7  toto8  toto9"
             (mistty-test-content :start start)))))

(mistty-deftest mistty-test-insert-at-prompt (:shell zsh :type all :slow t)
  (mistty-send-text "world")
  (let ((mistty-expected-issues '(hard-timeout)))
    (mistty-run-command
     (mistty-test-goto "$ world")
     (insert "echo hello ")))
  (should (equal "$ echo hello world"
                 (mistty-test-content))))

(mistty-deftest mistty-test-revert-replace-at-prompt (:shell zsh :type all :slow t)
  (mistty-send-text "echo ok")
  (let ((mistty-expected-issues '(hard-timeout)))
    (mistty-run-command
     (mistty-test-goto "$ echo ok")
     (delete-char 1)
     (insert "command>")
     (mistty-test-goto "ok")))
  (should (equal "$ echo ok"
                 (mistty-test-content))))

(mistty-deftest mistty-test-revert-delete-at-prompt (:shell zsh :type all :slow t)
  (mistty-send-text "echo ok")
  (let ((mistty-expected-issues '(hard-timeout)))
    (mistty-run-command
     (mistty-test-goto "$ echo ok")
     (delete-char 2)
     (mistty-test-goto "ok")))
  (should (equal "$ echo ok"
                 (mistty-test-content))))

(mistty-deftest mistty-test-replace-prompt (:shell zsh :type all :slow t)
  (mistty-send-text "echo ok")
  (let ((mistty-expected-issues '(hard-timeout)))
    (mistty-run-command
     (mistty-test-goto "$ echo ok")
     (delete-region
      (point)
      (mistty-test-pos-after "$ echo ok"))
     (insert "echo hello, world"))
    (should (equal "$ echo hello, world"
                   (mistty-test-content)))))

(mistty-deftest mistty-test-multiple-replace-at-prompt
    (:shell ((bash "PS1='cmd-cmd-cmd$ '\n")) :type all :slow t)
  (mistty-test-set-prompt-re "cmd-cmd-cmd$ ")

  (mistty-send-text "echo cmd")

  ;; Replace "cmd" with "command". There's "cmd" in the scrollback
  ;; zone, at prompt and in the prompt. Replacements at prompt get
  ;; reverted, replacement in the prompt gets replayed. There's
  ;; only one hard-timeout, for the first cmd at prompt, after
  ;; that replay remembers the limit.
  (let ((mistty-expected-issues '(hard-timeout)))
    (mistty-run-command
     (goto-char (point-min))
     (while (search-forward "cmd" nil t)
       (replace-match "command" nil t))
     (mistty-test-goto "echo command")))

  (should
   (equal "cmd-cmd-cmd$ echo command"
          (mistty-test-content))))

(mistty-deftest mistty-reset-during-replay ( :type all)
  (mistty-send-text "echo -n 'read> '; read l; printf 'will reset\\ecreset done\\n'")
  (mistty-send-and-wait-for-prompt :prompt "read> ")
  (let ((start (mistty--bol (point))))
    (mistty--enqueue
     mistty--queue
     (let (enter-f bar-f)
       (mistty--interact test (interact)
         (setq enter-f
               (lambda ()
                 (mistty--interact-send interact "\C-m")
                 (mistty--interact-wait-for-output-then
                  bar-f
                  :pred (lambda ()
                          (mistty-test-find-p "reset done" start)))))

         (setq bar-f
               (lambda ()
                 (mistty--interact-send interact "bar")
                 (mistty--interact-wait-for-output-then
                  #'mistty--interact-done)))

         ;; start test interaction
         (mistty--interact-send interact "hello")
         (mistty--interact-wait-for-output-then
          enter-f
          :pred (lambda ()
                  (mistty-test-find-p "hello" start))))))
    (mistty-wait-for-output :str "$ " :start start)

    (should (equal (if (eq 'alacritty mistty-terminal-type)
                       (concat "reset done\n"
                               "$")
                     (concat "read> hello\n"
                             "will reset\n"
                             "reset done\n"
                             "$"))
                   (mistty-test-content :start start)))
    ;; note: bar is lost as the replay was cancelled by the reset
    ;; triggered by the \n after foo. Make sure that inhibit-refresh
    ;; was reset correctly, which could happen if the generator's
    ;; unwind form wasn't executed.
    (should (null mistty--changesets))
    (should (not mistty--need-refresh))))

(mistty-deftest mistty-test-end-prompt ( :type all)
  (mistty-send-text "for i in {1..10} ; do echo line $i; done && read l")
  (mistty-send-and-wait-for-prompt :prompt "line 10")
  (should
   (equal
    "line 1\nline 2\nline 3\nline 4\nline 5\nline 6\nline 7\nline 8\nline 9\nline 10"
    (mistty-test-content :start mistty-sync-marker))))

(mistty-deftest mistty-test-end-prompt-multiline-pasted ( :type all)
  (mistty-run-command
   (insert "for i in {1..10} ; do \necho line $i\n done && read l"))
  (mistty-send-and-wait-for-prompt :prompt "line 10")
  (should
   (equal
    "line 1\nline 2\nline 3\nline 4\nline 5\nline 6\nline 7\nline 8\nline 9\nline 10"
    (mistty-test-content :start mistty-sync-marker))))

(mistty-deftest mistty-test-end-prompt-nobracketed-paste
    (:shell ((bash mistty-test-nobracketed-paste-setup)) :type all)
  (mistty-run-command
   (insert "echo 'hello, world'"))
  (mistty-send-and-wait-for-prompt)
  (should (equal
           (concat
            "$ echo 'hello, world'\n"
            "<>hello, world\n"
            "$")
           (mistty-test-content :show mistty-sync-marker))))

(mistty-deftest mistty-test-fish-multiline (:shell fish :type all)
  (should mistty-bracketed-paste)
  (mistty-send-text "echo 'hello\nworld\nand all that sort of things.'")

  (mistty-run-command
   (mistty-test-goto "sort")
   (insert ":::1"))
  (mistty-wait-for-output :str ":::1" :start (point-min))
  (should (equal "$ echo 'hello\n  world\n  and all that :::1sort of things.'"
                 (mistty-test-content)))

  (mistty-run-command
   (mistty-test-goto "llo")
   (insert ":::2"))
  (mistty-wait-for-output :str ":::2" :start (point-min))
  (should (equal "$ echo 'he:::2llo\n  world\n  and all that :::1sort of things.'"
                 (mistty-test-content)))

  (mistty-run-command
   (mistty-test-goto "rld")
   (insert ":::3"))
  (mistty-wait-for-output :str ":::3" :start (point-min))
  (should (equal "$ echo 'he:::2llo\n  wo:::3rld\n  and all that :::1sort of things.'"
                 (mistty-test-content))))

(mistty-deftest mistty-test-fish-multiline-indented (:shell fish :type all)
  (should mistty-bracketed-paste)
  (mistty-send-text "for idx in (seq 10)\necho line $idx\nend")

  (mistty-run-command
   (mistty-test-goto "line")
   (insert ":::"))
  (mistty-wait-for-output :str ":::" :start (point-min))
  (should (equal "$ for idx in (seq 10)\n      echo :::line $idx\n  end"
                 (mistty-test-content))))

(mistty-deftest mistty-test-nushell-multiline (:shell nushell :type alacritty)
  (should mistty-bracketed-paste)
  (mistty--send-string mistty-proc "echo 'hello\nworld\nand all that sort of things.'")
  (mistty-wait-for-output :str "of things.'" :cursor-at-end t)

  (mistty-run-command
   (mistty-test-goto "sort")
   (insert "111"))
  (mistty-wait-for-output :str "111" :start (point-min))
  (should (equal "$ echo 'hello\n::: world\n::: and all that 111sort of things.'"
                 (mistty-test-content)))

  (mistty-run-command
   (mistty-test-goto "llo")
   (insert "222"))
  (mistty-wait-for-output :str "222" :start (point-min))
  (should (equal "$ echo 'he222llo\n::: world\n::: and all that 111sort of things.'"
                 (mistty-test-content)))

  (mistty-run-command
   (mistty-test-goto "rld")
   (insert "333"))
  (mistty-wait-for-output :str "333" :start (point-min))
  (should (equal "$ echo 'he222llo\n::: wo333rld\n::: and all that 111sort of things.'"
                 (mistty-test-content))))

(mistty-deftest mistty-test-nushell-reconcile-multiline-insert (:shell nushell :type alacritty)
  (should mistty-bracketed-paste)
  (mistty-run-command
   (insert "for i in [a b c] {\nprint $i\n}"))
  (should (equal (concat "$ for i in [a b c] {\n"
                         "::: print $i\n"
                         "::: }<>")
                 (mistty-test-content :show (point))))
  (mistty-send-command)
  (mistty-wait-for-output :str "c\n$ " :cursor-at-end t)
  (should (equal (concat "$ for i in [a b c] {\n"
                         "print $i\n"
                         "}\n"
                         "a\n"
                         "b\n"
                         "c\n"
                         "$")
                 (mistty-test-content))))

(mistty-deftest mistty-test-nushell-reconcile-multiline-delete (:shell nushell :type alacritty)
  (should mistty-bracketed-paste)
  (mistty--send-string mistty-proc "for i in [a b c] {\nprint \"hello world\"\n}")
  (mistty-wait-for-output :str "::: }" :cursor-at-end t)

  (mistty-run-command
   (goto-char (point-min))
   (search-forward "hello ")
   (delete-region (match-beginning 0) (match-end 0)))
  (should (equal (concat "$ for i in [a b c] {\n"
                         "::: print \"<>world\"\n"
                         "::: }")
                 (mistty-test-content :show (point)))))

(mistty-deftest mistty-test-bash-multiline (:type all)
  (should mistty-bracketed-paste)

  (mistty-run-command
   (insert "echo 'hello\n  world\n  and all that sort of things.'"))
  ;; indentation might make it think it's a fish multiline prompt.

  (mistty-run-command
   (mistty-test-goto "rld"))
  (should (equal "$ echo 'hello\n  wo<>rld\n  and all that sort of things.'"
                 (mistty-test-content :show (mistty-cursor))))

  (mistty-run-command
   (mistty-test-goto "llo"))
  (should (equal "$ echo 'he<>llo\n  world\n  and all that sort of things.'"
                 (mistty-test-content :show (mistty-cursor))))

  (mistty-run-command
   (mistty-test-goto "things"))
  (should (equal "$ echo 'hello\n  world\n  and all that sort of <>things.'"
                 (mistty-test-content :show (mistty-cursor)))))

(mistty-deftest mistty-test-bash-cut-existing-line (:shell (bash zsh) :type all)
  (mistty-send-text "echo \"hello, world\"")

  (mistty-run-command
   (mistty-test-goto "world")
   (insert "\n"))
  (mistty-wait-for-output :str "\nworld")

  (should (equal
           (concat "$ echo \"hello,\n"
                   "<>world\"")
           (mistty-test-content :show (mistty-cursor)))))

(mistty-deftest mistty-test-multiline-movements-after-kill-line
    (:shell (bash zsh fish) :type all)
  (should mistty-bracketed-paste)

  (mistty-test-setup-issue-34)
  (mistty-wait-for-output :str "rest.\"" :cursor-at-end t)

  (mistty-test-multiline-movements))

(mistty-deftest mistty-test-multiline-movements-fallback
    (:type all :shell ((zsh "
beginning-of-prompt() {
  CURSOR=0
}
zle -N beginning-of-prompt

end-of-prompt() {
  CURSOR=${#BUFFER}
}
zle -N end-of-prompt

bindkey '^A' beginning-of-prompt
bindkey '^E' end-of-prompt")))
  ;; This test disables the normal behavior of C-a and C-e in zsh and
  ;; makes sure multiline movements with trailing spaces still pass.
  ;; In such a situation, mistty falls back to moving keys left and
  ;; right one by one.
  ;;
  ;; This is meant for unforseen special cases and other
  ;; command-lines.

  (mistty-test-setup-issue-34)
  (mistty-wait-for-output :str "rest.\"" :cursor-at-end t)

  (mistty-test-multiline-movements))

(defun mistty-test-setup-issue-34 ()
  "The following triggers zsh trailing whitespace issue.

  All lines but the last have trailing whitespace, making it impossible
  for MisTTY to know how many trailing spaces to skip when moving.
  https://github.com/szermatt/mistty/issues/34"
  (mistty--send-string
   mistty-proc
   (format "echo \"hello, world%sworld, and the%sthe rest%srest.\""
           (concat
            (mistty--term-translate-key mistty--term [left] 5)
            (mistty--term-translate-key mistty--term [?\C-k])
            (mistty--maybe-bracketed-str "\n"))
           (concat
            (mistty--term-translate-key mistty--term [left] 3)
            (mistty--term-translate-key mistty--term [?\C-k])
            (mistty--maybe-bracketed-str "\n"))
           (concat
            (mistty--term-translate-key mistty--term [left] 4)
            (mistty--term-translate-key mistty--term [?\C-k])
            (mistty--maybe-bracketed-str "\n")))))

(mistty-deftest mistty-test-multiline-movements-after-insert-newline
    (:shell (bash zsh fish) :type all)
  (mistty-send-text "echo \"hello, world, andthe rest")

  (mistty-run-command
   (mistty-test-goto "world")
   (insert "\n"))

  (mistty-run-command
   (mistty-test-goto "the")
   (insert " \n"))

  (mistty-run-command
   (mistty-test-goto "rest")
   (insert "\n"))

  (mistty--send-string mistty-proc "\C-e.\"")
  (mistty-wait-for-output :str "rest.\"" :cursor-at-end t)

  (mistty-test-multiline-movements))

(defun mistty-test-multiline-movements ()
  (should (equal
           (concat "$ echo \"hello,\n"
                   "world, and\n"
                   "the\n"
                   "rest.\"<>")
           (mistty-test-content :trim-left t :show (mistty-cursor))))

  (mistty-log "**move left")
  (mistty-run-command
   (mistty-test-goto-after "rest"))

  (mistty-wait-for-output :str "rest" :cursor-at-end t)
  (should (equal
           (concat "$ echo \"hello,\n"
                   "world, and\n"
                   "the\n"
                   "rest<>.\"")
           (mistty-test-content :trim-left t :show (mistty-cursor))))

  (mistty-log "**move right")
  (mistty-run-command
   (mistty-test-goto-after "rest."))

  (mistty-wait-for-output :str "rest." :cursor-at-end t)
  (should (equal
           (concat "$ echo \"hello,\n"
                   "world, and\n"
                   "the\n"
                   "rest.<>\"")
           (mistty-test-content :trim-left t :show (mistty-cursor))))


  (mistty-log "**move up 2 lines")
  (mistty-run-command
   (mistty-test-goto-after "world,"))
  (mistty-wait-for-output :str "world," :cursor-at-end t)

  (should (equal
           (concat "$ echo \"hello,\n"
                   "world,<> and\n"
                   "the\n"
                   "rest.\"")
           (mistty-test-content :trim-left t :show (mistty-cursor))))

  (mistty-log "**move down 1 line")
  (mistty-run-command
   (mistty-test-goto-after "the"))
  (mistty-wait-for-output :str "the" :cursor-at-end t)

  (should (equal
           (concat "$ echo \"hello,\n"
                   "world, and\n"
                   "the<>\n"
                   "rest.\"")
           (mistty-test-content :trim-left t :show (mistty-cursor))))

  (mistty-log "**move up 2 lines again")
  (mistty-run-command
   (mistty-test-goto-after "hello"))
  (mistty-wait-for-output :str "hello" :cursor-at-end t)

  (should (equal
           (concat "$ echo \"hello<>,\n"
                   "world, and\n"
                   "the\n"
                   "rest.\"")
           (mistty-test-content :trim-left t :show (mistty-cursor)))))

(mistty-deftest mistty-test-reconcile-multiline-delete-with-trailing-ws
    (:shell (bash zsh fish) :type all)
  (mistty--send-string
   mistty-proc
   (format "for i in 1 2 3 4 5 6 deleted%s; do%secho -n line deleted%secho $i deleted%sdone"
           (concat
            (mistty--term-translate-key mistty--term [left] 8)
            (mistty--term-translate-key mistty--term [?\C-k]))
           (mistty--maybe-bracketed-str "\n")
           (concat
            (mistty--term-translate-key mistty--term [left] 8)
            (mistty--term-translate-key mistty--term [?\C-k])
            (mistty--maybe-bracketed-str "\n"))
           (concat
            (mistty--term-translate-key mistty--term [left] 8)
            (mistty--term-translate-key mistty--term [?\C-k])
            (mistty--maybe-bracketed-str "\n"))))
  (mistty-wait-for-output :str "done" :cursor-at-end t)

  (should (equal
           (concat "$ for i in 1 2 3 4 5 6; do\n"
                   "echo -n line\n"
                   "echo $i\n"
                   "done<>")
           (mistty-test-content :trim-left t :show (mistty-cursor))))


  (mistty-run-command
   (delete-region (mistty-test-pos "5 6;") (mistty-test-pos "echo $i"))
   (mistty-test-goto "echo $i"))

  (mistty-wait-for-output :regexp "1 2 3 4 echo \\$i *\n *done")
  (mistty-wait-for-output :str "1 2 3 4 " :cursor-at-end t)

  (should (equal
           (concat "$ for i in 1 2 3 4 <>echo $i\ndone")
           (mistty-test-content :trim-left t :show (mistty-cursor)))))

(mistty-deftest mistty-test-truncation ( :type all)
  (let ((mistty-buffer-maximum-size 20))
    (mistty-send-text "for i in {0..1000}; do echo line $i; done")
    (mistty-send-and-wait-for-prompt)
    (ert-run-idle-timers)
    (should (<= (count-lines (point-min) (point-max)) 30))))

(mistty-deftest mistty-test-ignore-new-trailing-spaces-during-replay (:type all)
  (mistty--send-string mistty-proc "echo foo")
  (mistty--send-string mistty-proc "\e[200~\n\e[201~")
  (mistty--send-string mistty-proc "echo hello world")
  (mistty--send-string mistty-proc "\e[200~\n\e[201~")
  (mistty--send-string mistty-proc "echo bar")
  (mistty-wait-for-output :str "bar")

  ;; This attempts to simulation a situation where the cursor goes
  ;; through columns that don't exist during replay and creates fake
  ;; spaces. It very much depends on the shell, however.
  (mistty-run-command
   (mistty-test-goto "foo")
   (insert "FOO:")
   (mistty-test-goto "hello")
   (insert "HELLO:")
   (mistty-test-goto "world")
   (insert "WORLD:")
   (mistty-test-goto "bar")
   (insert "BAR:"))

  (should (equal (concat "$ echo FOO:foo\n"
                         "echo HELLO:hello WORLD:world\n"
                         "echo BAR:<>bar")
                 (mistty-test-content :show (point)))))

(mistty-deftest mistty-test-ignore-new-trailing-spaces-during-replay-fish
    (:shell fish :type all)
  (mistty--send-string mistty-proc "for i in (seq 10)\necho boo line $i\nend")
  (mistty-wait-for-output :str "end")

  ;; This attempts to simulation a situation where the cursor goes
  ;; through columns that don't exist during replay and creates fake
  ;; spaces. It very much depends on the shell, however.
  (mistty-run-command
   (mistty-test-goto-after "(seq 10")
   (insert "1")

   (mistty-test-goto "boo")
   (insert "BOO:")

   (mistty-test-goto "line")
   (insert "LINE:")

   (mistty-test-goto-after "end")
   (insert "#done"))

  (mistty-wait-for-output :str "seq 101" :start (point-min))

  (should (equal (concat "$ for i in (seq 101)\n"
                         "      echo BOO:boo LINE:line $i\n"
                         "      end#done<>")
                 (mistty-test-content :show (point)))))

(mistty-deftest mistty-test-cursor-skip-hook-go-right
    (:shell fish :selected t :type all)
  (mistty-send-text "for i in a b c\necho line $i\nend")

  ;; go right from "for" to "end"
  (let ((mistty-skip-empty-spaces t)
        (win (selected-window)))
    (mistty-test-goto-after "a b c")
    (set-window-point win (point))
    (mistty--cursor-skip win)
    (should (equal (concat "$ for i in a b c<>\n"
                           "      echo line $i\n"
                           "  end")
                   (mistty-test-content
                    :show (window-point))))
    (right-char)
    (set-window-point win (point))
    (mistty--cursor-skip win)
    (should (equal (concat "$ for i in a b c\n"
                           "      <>echo line $i\n"
                           "  end")
                   (mistty-test-content
                    :show (window-point))))
    (mistty-test-goto-after "$i")
    (set-window-point win (point))
    (mistty--cursor-skip win)
    (right-char)
    (set-window-point win (point))
    (mistty--cursor-skip win)

    (should (equal (concat "$ for i in a b c\n"
                           "      echo line $i\n"
                           "  <>end")
                   (mistty-test-content
                    :show (window-point))))))

(mistty-deftest mistty-test-cursor-skip-hook-go-left (:shell fish :selected t :type all)
  (mistty-send-text "for i in a b c\necho line $i\nend")

  ;; go left from "end" to "for"
  (let ((mistty-skip-empty-spaces t)
        (win (selected-window)))
    (mistty-test-goto "end")
    (set-window-point win (point))
    (mistty--cursor-skip win)
    (should (equal (concat "$ for i in a b c\n"
                           "      echo line $i\n"
                           "  <>end")
                   (mistty-test-content
                    :show (window-point))))

    (left-char)
    (set-window-point win (point))
    (mistty--cursor-skip win)
    (should (equal (concat "$ for i in a b c\n"
                           "      echo line $i<>\n"
                           "  end")
                   (mistty-test-content
                    :show (window-point))))

    (mistty-test-goto "echo")
    (set-window-point win (point))
    (mistty--cursor-skip win)
    (should (equal (concat "$ for i in a b c\n"
                           "      <>echo line $i\n"
                           "  end")
                   (mistty-test-content
                    :show (window-point))))

    (left-char)
    (set-window-point win (point))
    (mistty--cursor-skip win)
    (should (equal (concat "$ for i in a b c<>\n"
                           "      echo line $i\n"
                           "  end")
                   (mistty-test-content
                    :show (window-point))))))

(mistty-deftest mistty-test-cursor-skip-hook-go-down
    (:shell fish :selected t :type all)
  (mistty-send-text "for i in a b c\necho line $i\nend")

  ;; go down from "for" to "end"
  (let ((mistty-skip-empty-spaces t)
        (win (selected-window)))

    (mistty-test-goto "for")
    (set-window-point win (point))
    (mistty--cursor-skip win)
    (should (equal (concat "$ <>for i in a b c\n"
                           "      echo line $i\n"
                           "  end")
                   (mistty-test-content
                    :show (window-point))))

    (vertical-motion 1 win)
    (set-window-point win (point))
    (mistty--cursor-skip win)

    (should (equal (concat "$ for i in a b c\n"
                           "      <>echo line $i\n"
                           "  end")
                   (mistty-test-content
                    :show (window-point))))

    (vertical-motion 1 win)
    (set-window-point win (point))
    (mistty--cursor-skip win)

    (should (equal (concat "$ for i in a b c\n"
                           "      echo line $i\n"
                           "  <>end")
                   (mistty-test-content
                    :show (window-point))))))

(mistty-deftest mistty-test-cursor-skip-hook-go-up (:shell fish :selected t :type all)
  (mistty-send-text "for i in a b c\necho line $i\nend")

  ;; go up from "end" to "for"
  (let ((mistty-skip-empty-spaces t)
        (win (selected-window)))
    (mistty-test-goto "end")
    (set-window-point win (point))
    (mistty--cursor-skip win)
    (should (equal (concat "$ for i in a b c\n"
                           "      echo line $i\n"
                           "  <>end")
                   (mistty-test-content
                    :show (window-point))))

    (vertical-motion -1 win)
    (set-window-point win (point))
    (mistty--cursor-skip win)
    (should (equal (concat "$ for i in a b c\n"
                           "      <>echo line $i\n"
                           "  end")
                   (mistty-test-content
                    :show (window-point))))

    (vertical-motion -1 win)
    (set-window-point win (point))
    (mistty--cursor-skip win)
    (should (equal (concat "<>$ for i in a b c\n"
                           "      echo line $i\n"
                           "  end")
                   (mistty-test-content
                    :show (window-point))))))

(mistty-deftest mistty-test-cursor-skip-hook-not-on-a-prompt
    (:shell fish :selected t :type all)
  (mistty-send-text "for i in a b c\necho line $i\nend")
  (mistty-send-and-wait-for-prompt)
  (mistty-wait-for-output :str "line c" :start (point-min))

  (let ((mistty-skip-empty-spaces t)
        (win (selected-window)))
    (mistty-test-goto "echo")
    (set-window-point win (point))
    (mistty--cursor-skip win)
    (left-char)
    (mistty--cursor-skip win)

    (should (equal (concat "$ for i in a b c\n"
                           "     <> echo line $i\n"
                           "  end\n"
                           "line a\n"
                           "line b\n"
                           "line c\n"
                           "$")
                   (mistty-test-content
                    :show (window-point))))))

;; This test is an integration tests. The details of the moves are
;; tested by cursor-skip-hook tests.
(mistty-deftest mistty-test-cursor-skip
    (:shell fish :selected t :turtles t :type all)
  (delete-other-windows)
  (let ((mistty-skip-empty-spaces t))
    (mistty-send-text "for i in a b c\necho line $i\nend")

    (turtles-with-grab-buffer (:name "initial" :point "<>")
      (should (equal (concat "$ for i in a b c\n"
                             "      echo line $i\n"
                             "  end<>")
                     (buffer-string))))

    (mistty-test-goto-after "a b c")
    (turtles-with-grab-buffer (:name "initial" :point "<>")
      (should (equal (concat "$ for i in a b c<>\n"
                             "      echo line $i\n"
                             "  end")
                     (buffer-string))))

    (right-char)
    (turtles-with-grab-buffer (:name "initial" :point "<>")
      (should (equal (concat "$ for i in a b c\n"
                             "      <>echo line $i\n"
                             "  end")
                     (buffer-string))))

    (mistty-test-goto "end")
    (turtles-with-grab-buffer (:name "initial" :point "<>")
      (should (equal (concat "$ for i in a b c\n"
                             "      echo line $i\n"
                             "  <>end")
                     (buffer-string))))

    (call-interactively #'previous-line)
    (turtles-with-grab-buffer (:name "initial" :point "<>")
      (should (equal (concat "$ for i in a b c\n"
                             "      <>echo line $i\n"
                             "  end")
                     (buffer-string))))

    (call-interactively #'previous-line)
    (turtles-with-grab-buffer (:name "initial" :point "<>")
      (should (equal (concat "$ <>for i in a b c\n"
                             "      echo line $i\n"
                             "  end")
                     (buffer-string))))))

(ert-deftest mistty-test-yank-handler/eterm ()
  (mistty-with-test-buffer (:term-size '(20 . 20) :type eterm)
    (mistty-run-command
     (insert "echo one two three four five six seven eight nine"))
    (mistty-wait-for-output :str "nine" :cursor-at-end t)

    (mistty-test-goto "one")
    (copy-region-as-kill (save-excursion
                           (mistty-test-goto "one")
                           (point))
                         (save-excursion
                           (mistty-test-goto-after "nine")
                           (point))))

  (ert-with-test-buffer ()
    (yank)

    (should
     (equal "one two three four five six seven eight nine"
            (mistty-test-content)))))


(ert-deftest mistty-test-yank-handler/alacritty ()
  (mistty-with-test-buffer (:term-size '(20 . 20) :type alacritty)
    (mistty-run-command
     (insert "echo one two three four five six seven eight nine"))
    (mistty-wait-for-output :str "nine" :cursor-at-end t)

    (mistty-test-goto "one")
    (copy-region-as-kill (save-excursion
                           (mistty-test-goto "one")
                           (point))
                         (save-excursion
                           (mistty-test-goto-after "nine")
                           (point))))

  (ert-with-test-buffer ()
    (yank)

    (should
     (equal "one two three four five six seven eight nine"
            (mistty-test-content)))))

(mistty-deftest mistty-test-zsh-empty-line-at-eob (:shell zsh :selected t :type all)
  (let ((mistty-skip-empty-spaces t)
        (win (selected-window)))
    (mistty--cursor-skip win)
    (forward-line)
    (should (equal "$ <1>\n<>"
                   (mistty-test-content
                    :show (list (point) (mistty-cursor)))))

    ;; Don't let the cursor enter the empty lines at EOB and go back
    ;; to the prompt.
    (mistty--cursor-skip win)
    (should (equal "$ <><1>"
                   (mistty-test-content
                    :show (list (point) (mistty-cursor)))))))

(mistty-deftest mistty-test-zsh-dead-spaces (:shell zsh :selected t :type all)
  (let ((mistty-skip-empty-spaces t)
        (win (selected-window)))

    (mistty-send-text "echo \"hello, world\"")
    (mistty-run-command
     (mistty-test-goto "world")
     (insert "\n"))

    (should (string-match
             "\\$ echo \"hello, *\n<>world\""
             (mistty-test-content :show (point))))

    ;; Zsh tends to add spaces after the hello, to delete what was
    ;; "world" before. These spaces should be marked mistty-skip and
    ;; skipped. A single space after the comma is real and shouldn't
    ;; be skipped, though.
    (mistty--cursor-skip win)
    (mistty-run-command
     (goto-char (1- (point))))
    (mistty--cursor-skip win)
    (should (string-match
             "\\$ echo \"hello, <> *\nworld\""
             (mistty-test-content :show (point))))))

(mistty-deftest mistty-test-fish-right-prompt-simple-command
    (:shell ((fish mistty-test-fish-right-prompt)) :type all)
  ;; Make sure the right prompt doesn't interfere with normal operations
  (mistty-send-text "echo hello")
  (should (equal "hello" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-fish-right-prompt-skip-empty-spaces
    (:selected t :shell ((fish mistty-test-fish-right-prompt)) :type all)
  (let ((mistty-skip-empty-spaces t)
        (win (selected-window)))
    (mistty--cursor-skip win)
    (should (string-match "^\\$ <> +< right$"
                          (mistty-test-content :show (point))))
    (right-char)
    (mistty--cursor-skip win)
    (should (string-match "^\\$ <> +< right$"
                          (mistty-test-content :show (point))))))

(mistty-deftest mistty-test-fish-right-prompt-insert-newlines
    (:shell ((fish mistty-test-fish-right-prompt)) :type all)
  ;; This test makes sure that there's no timeout here, as right
  ;; prompts used to cause issues when detecting text with newlines
  ;; that was just replayed.
  (mistty-run-command
   (insert "for i in a b c\necho $i\nend"))
  (mistty-wait-for-output :str "end")
  (should (string-match (concat "^\\$ for i in a b c +< right\n"
                                " *echo \\$i\n"
                                " *end$")
                        (mistty-test-content))))

(mistty-deftest mistty-test-fish-right-prompt-reconcile
    (:shell ((fish mistty-test-fish-right-prompt)) :type all)
  (mistty-run-command
   (insert "echo hello\necho world"))

  ;; The shell has put the right prompt back at the right position.
  (should (string-match "^\\$ echo hello +< right\n  echo world<>"
                        (mistty-test-content :show (point)))))

(mistty-deftest mistty-test-fish-right-prompt-mark-mistty-skip
    (:shell ((fish mistty-test-fish-right-prompt)) :type all)
  (mistty--send-string mistty-proc "echo ")
  (mistty-wait-for-output :str "echo")
  (should (string-match "^\\$ echo <> +< right$"
                        (mistty-test-content :show (point))))
  (should (string-match "^\\$ echo \\[ +< right\\]$"
                        (mistty-test-content :show-property '(mistty-skip right-prompt))))
  (should (string-match "^\\$ echo  +< right\\[\n+\\]$"
                        (mistty-test-content :show-property '(mistty-skip empty-lines-at-eob)))))

(mistty-deftest mistty-test-zsh-right-prompt-simple-command
    (:shell ((zsh mistty-test-zsh-right-prompt)) :type all)
  ;; Make sure the right prompt doesn't interfere with normal operations
  (mistty-send-text "echo hello")
  (should (equal "hello" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-zsh-right-prompt-skip-empty-spaces
    (:selected t :shell ((zsh mistty-test-zsh-right-prompt)) :type all)
  (mistty-send-text "echo hello")
  (let ((mistty-skip-empty-spaces t)
        (win (selected-window)))
    (mistty--cursor-skip win)
    (should (string-match "^\\$ echo hello<> +< right$"
                          (mistty-test-content :show (point))))
    (right-char)
    (mistty--cursor-skip win)
    (should (string-match "^\\$ echo hello<> +< right$"
                          (mistty-test-content :show (point))))))

(mistty-deftest mistty-test-zsh-right-prompt-skip-empty-spaces-empty-prompt
    (:selected t :shell ((zsh mistty-test-zsh-right-prompt)) :type all)
  (let ((mistty-skip-empty-spaces t)
        (win (selected-window)))
    (mistty--cursor-skip win)
    (should (string-match "^\\$ <> +< right$"
                          (mistty-test-content :show (point))))

    (right-char)
    (mistty--cursor-skip win)
    (should (string-match "^\\$ <> +< right$"
                          (mistty-test-content :show (point))))))

(mistty-deftest mistty-test-zsh-right-prompt-insert-newlines
    (:shell ((zsh mistty-test-zsh-right-prompt)) :type all)
  ;; This test makes sure that there's no timeout here, as right
  ;; prompts used to cause issues when detecting text with newlines
  ;; that was just replayed.
  (mistty-run-command
   (insert "for i in a b c; do\necho $i\ndone"))
  (mistty-wait-for-output :str "done" :cursor-at-end t)
  (should (string-match (concat "^\\$ for i in a b c; do +< right\n"
                                " *echo \\$i\n"
                                " *done$")
                        (mistty-test-content))))

(mistty-deftest mistty-test-zsh-right-prompt-reconcile
    (:shell ((zsh mistty-test-zsh-right-prompt)) :type all)
  (mistty-run-command
   (insert "echo hello\necho world"))
  (mistty-wait-for-output :str "echo world" :cursor-at-end t)

  ;; The shell has put the right prompt back at the right position.
  (should (string-match "^\\$ echo hello +< right\n *echo world<>"
                        (mistty-test-content :show (point)))))

(mistty-deftest mistty-test-zsh-right-prompt-mark-mistty-skip
    (:shell ((zsh mistty-test-zsh-right-prompt)) :type all)
  (mistty--send-string mistty-proc "echo ")
  (mistty-wait-for-output :str "echo")
  (should (string-match "^\\$ echo <> +< right$"
                        (mistty-test-content :show (point))))
  (should (string-match "^\\$ echo \\[ +< right ?\\]$"
                        (mistty-test-content :show-property '(mistty-skip right-prompt))))
  (should (string-match "^\\$ echo  +< right ?\\[\n+\\]$"
                        (mistty-test-content :show-property '(mistty-skip empty-lines-at-eob)))))

(mistty-deftest mistty-test-zsh-right-prompt-kill-line-and-yank
    (:shell ((zsh mistty-test-zsh-right-prompt)) :type all)
  (mistty-send-text "echo hello")
  (mistty-run-command
   (mistty-beginning-of-line))
  (mistty-wait-for-output :str "$ " :cursor-at-end t)
  (mistty-run-command
   (kill-line))
  (with-temp-buffer
    (yank)
    (should (equal "echo hello" (buffer-string)))))

(mistty-deftest mistty-test-fish-multiline-dont-skip-empty-lines-forward
    (:shell fish :selected t :type all)
  (mistty-send-text "for i in (seq 10)\n\necho first\n\n\nend")
  (let ((mistty-skip-empty-spaces t)
        (win (selected-window)))

    (mistty-test-goto-after "(seq 10)")
    (mistty--cursor-skip win)
    (right-char)
    (mistty--cursor-skip win)

    ;; Ideally, we'd be able to put the cursor at the right indentation
    ;; like fish would do, but:
    ;; - we don't know what the right indentation is
    ;;   (it depends on the prompt, which can be dynamic)
    ;; - when using mistty-alacritty-vt, there's no space to go to,
    ;;   not without re-rendering
    (should (string-match
             (concat "\\$ for i in (seq 10)\n"
                     " *<>\n"
                     "      echo first\n"
                     "\n"
                     "\n"
                     "  end")
             (mistty-test-content :show (point))))

    (mistty-test-goto-after "first")
    (mistty--cursor-skip win)
    (right-char)
    (mistty--cursor-skip win)
    (should (string-match
             (concat "\\$ for i in (seq 10)\n"
                     "\n"
                     "      echo first\n"
                     " *<>\n"
                     "\n"
                     "  end")
             (mistty-test-content :show (point))))

    (right-char)
    (mistty--cursor-skip win)
    (should (string-match
             (concat "\\$ for i in (seq 10)\n"
                     "\n"
                     "      echo first\n"
                     "\n"
                     " *<>\n"
                     "  end")
             (mistty-test-content :show (point))))

    (right-char)
    (mistty--cursor-skip win)
    (should (equal
             (concat "$ for i in (seq 10)\n"
                     "\n"
                     "      echo first\n"
                     "\n"
                     "\n"
                     "  <>end")
             (mistty-test-content :show (point))))))

(mistty-deftest mistty-test-fish-multiline-dont-skip-empty-lines-backward
    (:shell fish :selected t :type all)
  (mistty-send-text "for i in (seq 10)\necho first\n\n\nend")
  (let ((mistty-skip-empty-spaces t)
        (win (selected-window)))

    (mistty-test-goto "end")
    (mistty--cursor-skip win)
    (left-char)
    (mistty--cursor-skip win)
    (should (string-match
             (concat "\\$ for i in (seq 10)\n"
                     "      echo first\n"
                     "\n"
                     " *<>\n"
                     "  end")
             (mistty-test-content :show (point))))

    (left-char)
    (mistty--cursor-skip win)
    (should (string-match
             (concat"$ for i in (seq 10)\n"
                    "      echo first\n"
                    " *<>\n"
                    "\n"
                    "  end")
             (mistty-test-content :show (point))))

    (left-char)
    (mistty--cursor-skip win)
    (should (equal
             (concat "$ for i in (seq 10)\n"
                     "      echo first<>\n"
                     "\n"
                     "\n"
                     "  end")
             (mistty-test-content :show (point))))))

(mistty-deftest mistty-test-fish-right-prompt-yank
    (:shell ((fish mistty-test-fish-right-prompt)) :type all)
  (mistty-send-text "echo hello")
  (copy-region-as-kill (mistty--bol (point)) (mistty--eol (point)))
  (with-temp-buffer
    (yank)
    (should (equal "$ echo hello" (mistty-test-content)))))

(mistty-deftest mistty-test-fish-right-prompt-kill-line-and-yank
    (:shell ((fish mistty-test-fish-right-prompt)) :type all)
  (mistty-send-text "echo hello")
  (mistty-run-command
   (mistty-beginning-of-line))
  (mistty-wait-for-output :str "$ " :cursor-at-end t)
  (mistty-run-command
   (kill-line))
  (with-temp-buffer
    (yank)
    (should (equal "echo hello" (buffer-string)))))

(mistty-deftest mistty-test-not-right-prompt-yank-in-output (:shell fish :type all)
  (mistty-send-string "printf 'foo\\t") ; \t would confuse mistty-send-text
  (mistty-send-text "bar\n'")
  (let ((start (point)))
    (mistty-send-and-wait-for-prompt)
    (copy-region-as-kill (mistty--bol start 2) (mistty--eol start 2)))
  (with-temp-buffer
    (yank)
    (should (equal "foo     bar" (mistty-test-content)))))

(mistty-deftest mistty-test-fish-right-prompt-skip-empty-spaces-at-prompt
    (:selected t :shell ((fish mistty-test-fish-right-prompt)) :type all)
  (let* ((mistty-skip-empty-spaces t)
         (win (selected-window))
         (after-refresh (lambda () (mistty--cursor-skip win))))
    (advice-add 'mistty--refresh :after after-refresh)
    (unwind-protect
        (progn
          ;; skip-empty-space sometimes skips too much; to the end of the line.
          (mistty-send-and-wait-for-prompt)
          (should (string-match "\\$ <>" (mistty-test-content :show (point))))
          (mistty-send-and-wait-for-prompt)
          (should (string-match "\\$ <>" (mistty-test-content :show (point)))))
      (advice-remove 'mistty--refresh after-refresh))))

(mistty-deftest mistty-test-fish-right-prompt-delete-whole-line
    (:shell ((fish mistty-test-fish-right-prompt)) :type all)
  (mistty-send-text "echo hello")
  (mistty-run-command
   (mistty-beginning-of-line))
  (mistty-wait-for-output :str "$ " :cursor-at-end t)
  (should (string-match "^\$ <>echo hello +< right$" (mistty-test-content :show (mistty-cursor))))
  (mistty-run-command
   (kill-line))
  (should (string-match "^\$ <> +< right$" (mistty-test-content :show (mistty-cursor)))))

;; https://github.com/szermatt/mistty/issues/34
(mistty-deftest mistty-test-zsh-kill-line (:shell zsh :type all)
  (mistty-send-text "echo hello, world")

  (mistty-run-command
   (mistty-beginning-of-line))
  (mistty-wait-for-output :str "$ " :cursor-at-end t)

  (mistty-run-command
   (kill-line))

  (mistty-send-text "foo")

  (mistty-run-command
   (mistty-beginning-of-line))
  (mistty-wait-for-output :str "$ " :cursor-at-end t)

  ;; Zsh didn't clean up the spaces after deleting "echo hello,
  ;; world", so there appear to be many trailing spaces that can't
  ;; actually be deleted. This shouldn't confuse mistty.
  (mistty-run-command
   (kill-line))

  (mistty-send-text "echo bar")
  (should (equal "bar" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-kill-line-delete-real-trailing
    (:shell (bash fish zsh) :type all)
  (mistty-send-text "echo hello, world")

  (mistty-run-command
   (mistty-beginning-of-line))
  (mistty-wait-for-output :str "$ " :cursor-at-end t)

  (mistty-run-command
   (kill-line))

  (mistty-send-text "foo")
  (mistty--send-string mistty-proc "     ")
  (mistty-wait-for-output :str "foo     " :cursor-at-end t)

  (mistty-run-command
   (mistty-beginning-of-line))
  (mistty-wait-for-output :str "$ " :cursor-at-end t)

  (mistty-run-command
   (kill-line))

  (mistty--send-string mistty-proc "echo '\C-eend'")
  (mistty-wait-for-output :str "end'")
  (should (equal "end" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-kill-line-after-ws (:shell zsh :type all)
  (mistty-send-text "hello, world")
  (mistty--send-string mistty-proc "     \C-aecho ")
  (mistty-wait-for-output :str "echo")

  (mistty-run-command
   (mistty-test-goto-after "world")
   ;; Leave 2 spaces, to make sure MisTTY doesn't delete spaces it
   ;; shouldn't.
   (goto-char (+ (point) 2))
   (kill-line))

  (mistty-send-text "foo")

  (should (equal "$ echo hello, world  foo<>"
                 (mistty-test-content :show (mistty-cursor)))))

(ert-deftest mistty-test-vertical-distance ()
  (ert-with-test-buffer ()
    (insert "echo one tw\n"
            "o three fou\n"
            "r five six \n"
            "seven eight\n"
            "nine")
    (should (equal 0 (mistty--vertical-distance (mistty-test-pos "one")
                                                (mistty-test-pos "echo"))))
    (should (equal 1 (mistty--vertical-distance (mistty-test-pos "one")
                                                (mistty-test-pos "three"))))
    (should (equal 2 (mistty--vertical-distance (mistty-test-pos "one")
                                                (mistty-test-pos "five"))))
    (should (equal 3 (mistty--vertical-distance (mistty-test-pos "one")
                                                (mistty-test-pos "seven"))))
    (should (equal 4 (mistty--vertical-distance (mistty-test-pos "one")
                                                (mistty-test-pos "nine"))))
    (should (equal -4 (mistty--vertical-distance (mistty-test-pos "nine")
                                                 (mistty-test-pos "one"))))))

(ert-deftest mistty-test-vertical-distance-fake-nl ()
  (ert-with-test-buffer ()
    (let ((fake-nl (propertize "\n" 'term-line-wrap t)))
    (insert "echo one tw" fake-nl "o three four\n"
            "five six se" fake-nl "ven eight\n"
            "nine")
    (should (equal 0 (mistty--vertical-distance (mistty-test-pos "one")
                                                (mistty-test-pos "four"))))
    (should (equal 1 (mistty--vertical-distance (mistty-test-pos "one")
                                                (mistty-test-pos "six"))))
    (should (equal 1 (mistty--vertical-distance (mistty-test-pos "one")
                                                (mistty-test-pos "eight"))))
    (should (equal 2 (mistty--vertical-distance (mistty-test-pos "one")
                                                (mistty-test-pos "nine"))))
    (should (equal -2 (mistty--vertical-distance (mistty-test-pos "nine")
                                                 (mistty-test-pos "one")))))))

(ert-deftest mistty-test-distance-with-fake-nl ()
  (ert-with-test-buffer ()
    (let ((fake-nl (propertize "\n" 'term-line-wrap t)))
      (insert "echo one tw" fake-nl
              "o three fou" fake-nl
              "r five six " fake-nl
              "seven eight" fake-nl
              "nine")

      (should (equal 4 (mistty--distance (mistty-test-pos "one")
                                         (mistty-test-pos "tw"))))
      (should (equal -4 (mistty--distance (mistty-test-pos "tw")
                                          (mistty-test-pos "one"))))

      (should (equal 4 (mistty--distance (mistty-test-pos "tw")
                                         (mistty-test-pos "three"))))
      (should (equal -4 (mistty--distance (mistty-test-pos "three")
                                          (mistty-test-pos "tw"))))

      (should (equal 19 (mistty--distance (mistty-test-pos "one")
                                          (mistty-test-pos "five"))))

      (should (equal 0 (mistty--distance (+ 3 (mistty-test-pos "fou"))
                                         (+ 4 (mistty-test-pos "fou"))))))))

(mistty-deftest mistty-test-distance-skipped-spaces
    (:shell fish :selected t :type all)
  (mistty-send-text "for i in a b c\necho line $i\nend")

  (should (equal 1 (mistty--distance (mistty-test-pos-after "a b c")
                                     (mistty-test-pos "echo"))))
  (should (equal -1 (mistty--distance (mistty-test-pos "echo")
                                      (mistty-test-pos-after "a b c"))))

  (should (equal 10 (mistty--distance (mistty-test-pos "a b c")
                                      (mistty-test-pos-after "echo"))))

  (should (equal 0 (mistty--distance
                    (- (mistty-test-pos "end") 2)
                    (mistty-test-pos "end"))))

  (should (equal 0 (mistty--distance (mistty-test-pos-after "a b c")
                                     (1- (mistty-test-pos "echo")))))

  (should (equal 0 (mistty--distance (1+ (mistty-test-pos-after "a b c"))
                                     (mistty-test-pos "echo"))))

  (should (equal 28 (mistty--distance (mistty-test-pos "for")
                                      (mistty-test-pos "end")))))

(mistty-deftest mistty-test-distance-empty-lines
    (:shell fish :selected t :type all)
  (mistty-send-text "for i in a b c\n\n\nend")

  (should (equal 3 (mistty--distance (mistty-test-pos-after "a b c")
                                     (mistty-test-pos "end"))))

  (should (equal -3 (mistty--distance (mistty-test-pos "end")
                                      (mistty-test-pos-after "a b c")))))

(mistty-deftest mistty-test-distance-empty-lines-unreachable-beg-or-end
    (:shell fish :selected t :type all)
  (mistty-send-text "for i in a b c\n\necho hello\n\nend")

  (let ((mistty-skip-empty-spaces t)
        (win (selected-window)))

    (mistty-run-command
     (mistty-test-goto-after "a b c")
     (mistty--cursor-skip win))

    (should (equal (concat "$ for i in a b c<>\n"
                           "\n"
                           "      echo hello\n"
                           "\n"
                           "  end")
                   (mistty-test-content :show (mistty-cursor))))

    (should (equal 2 (mistty--distance
                      (mistty-cursor) (mistty-test-pos "echo"))))
    (should (equal 1 (mistty--distance
                      (1+ (mistty-cursor)) (mistty-test-pos "echo"))))

    (mistty-run-command
     (right-char)
     (mistty--cursor-skip win))

    (should (equal (concat "$ for i in a b c\n"
                           "  <>\n"
                           "      echo hello\n"
                           "\n"
                           "  end")
                   (mistty-test-content :show (mistty-cursor))))

    (should (equal 1 (mistty--distance
                      (mistty-cursor) (mistty-test-pos "echo"))))
    (should (equal 1 (mistty--distance
                      (- (mistty-cursor) 1) (mistty-test-pos "echo"))))
    (should (equal 1 (mistty--distance
                      (- (mistty-cursor) 2) (mistty-test-pos "echo"))))))

(mistty-deftest mistty-test-quit ( :type all)
  (let ((killed nil))
    (mistty--enqueue
     mistty--queue
     (mistty--interact test (interact)
       (setf (mistty--interact-cleanup interact)
             (lambda () (setq killed t)))
       (cl-labels ((loop (&optional _)
                     (mistty--interact-send interact ".")
                     (throw 'mistty--interact-return #'loop)))
         (loop))))

    (should (not (mistty--queue-empty-p mistty--queue)))

    ;; C-g
    (let ((this-command 'keyboard-quit))
      (run-hooks 'pre-command-hook 'post-command-hook))

    (should (mistty--queue-empty-p mistty--queue))
    (should killed)))

(mistty-deftest mistty-test-special-prompt (:shell bash :type all)
  (let ((mistty-special-prompt-regexps '("^(reverse-i-search)")))
    (mistty-send-key 1 (kbd "C-r"))
    (mistty-wait-for-output :str "i-search" :start (point-min))
    (should mistty--special-prompt)
    (should (equal " ←↑↓→" mode-line-process))

    ;; following the cursor is disabled
    (let ((cursor (mistty-cursor)))
      (mistty-run-command
       (goto-char (pos-bol)))
      (should (equal cursor (mistty-cursor)))
      (should (not (equal (point) (mistty-cursor)))))

    ;; leave the mode
    (mistty-send-command)

    (mistty-wait-for-output
     :test (lambda ()
             (save-excursion
               (goto-char (point-min))
               (not (search-forward "i-search" nil t)))))

    (should (not mistty--special-prompt))
    (should (equal " >_" mode-line-process))))

(mistty-deftest mistty-test-exit-special-prompt (:shell fish :type all)
  (let ((mistty-special-prompt-regexps '("^search: ")))
    (mistty-send-key 1 (kbd "C-r"))
    (mistty-wait-for-output :str "search:" :start (point-min))
    (should mistty--special-prompt)

    ;; C-g
    (let ((this-command 'keyboard-quit))
      (run-hooks 'pre-command-hook 'post-command-hook))

    (mistty-wait-for-output
     :test (lambda ()
             (save-excursion
               (goto-char (point-min))
               (not (search-forward "search:" nil t)))))

    (should (not mistty--special-prompt))))

(mistty-deftest mistty-test-special-prompt-map (:shell fish :selected t :type all)
  (let ((mistty-special-prompt-regexps '("^search: ")))
    (mistty-send-text "echo first")
    (mistty-send-and-wait-for-prompt)
    (mistty-send-text "echo second")
    (mistty-send-and-wait-for-prompt)
    (mistty-send-text "echo third")
    (mistty-send-and-wait-for-prompt)
    (mistty-send-key 1 (kbd "C-r"))
    (mistty-wait-for-output :str "► echo first" :start (point-min))
    (mistty-wait-for-output :str "search: " :cursor-at-end t :start (point-min))

    (should mistty--special-prompt)
    (execute-kbd-macro (kbd "e c h"))
    (mistty-wait-for-output :str "search: ech" :cursor-at-end t :start (point-min))

    (should (equal (concat
                    "search: ech<>\n"
                    "► echo third  ► echo second  ► echo first")
                   (mistty-test-content
                    :start (mistty-test-pos "search:") :show (point))))

    ;; "echo third", the first option is selected by default.
    ;; select the second option (echo second) and accept it.
    (execute-kbd-macro (kbd "<right>"))
    (mistty-wait-for-output
     :regexp "\\$ echo second *\nsearch: ech" :cursor-at-end t :start (point-min))

    ;; A bad handling of mistty--end-prompt could break cursor moves
    ;; after this.
    (execute-kbd-macro (kbd "RET"))
    (mistty-wait-for-output
     :test (lambda ()
             (save-excursion
               (goto-char (point-min))
               (not (search-forward "search:" nil t)))))
    (mistty-wait-for-output :str "$ echo second" :cursor-at-end t :start mistty-sync-marker)

    (should (equal "$ echo second<>"
                   (mistty-test-content
                    :start mistty-sync-marker :show (point))))))

(mistty-deftest mistty-test-move-cursor-after-special-prompt (:shell fish :selected t :type all)
  (let ((mistty-special-prompt-regexps '("^search: ")))
    (mistty-send-text "echo first")
    (mistty-send-and-wait-for-prompt)
    (mistty-send-text "echo second")
    (mistty-send-and-wait-for-prompt)
    (mistty-send-text "echo third")
    (mistty-send-and-wait-for-prompt)
    (mistty-send-key 1 (kbd "C-r"))
    (mistty-wait-for-output :str "search:" :start (point-min))

    (should mistty--special-prompt)
    (execute-kbd-macro (kbd "e c h"))
    (mistty-wait-for-output
     :test (lambda ()
             (save-excursion)
             (goto-char (point-min))
             (search-forward "search: ech" nil 'noerror)))

    (should (equal (concat
                    "search: ech<>\n"
                    "► echo third  ► echo second  ► echo first")
                   (mistty-test-content
                    :start (mistty-test-pos "search:") :show (point))))

    (execute-kbd-macro (kbd "RET"))
    (mistty-wait-for-output
     :test (lambda ()
             (save-excursion
               (goto-char (point-min))
               (not (search-forward "search:" nil t)))))

    (should (equal "$ echo third<>"
                   (mistty-test-content
                    :start mistty-sync-marker :show (point))))

    (mistty-run-command
     (goto-char (- (point) 2)))

    (should (equal "$ echo thi<>rd"
                   (mistty-test-content
                    :start mistty-sync-marker :show (point))))))

(mistty-deftest mistty-test-special-prompt-insert (:shell fish :type all)
  (let ((mistty-special-prompt-regexps '("^search: ")))
    (mistty-send-text "echo first")
    (mistty-send-and-wait-for-prompt)
    (mistty-send-text "echo second")
    (mistty-send-and-wait-for-prompt)
    (mistty-send-key 1 (kbd "C-r"))
    (mistty-wait-for-output :str "search:" :start (point-min))
    (should mistty--special-prompt)

    (mistty-send-text "echo")

    ;; replay insertion at cursor
    (mistty-run-command
     (goto-char (mistty-cursor))
     (insert " se"))
    (mistty-wait-for-output
     :test (lambda ()
             (save-excursion
               (goto-char (point-min))
               (not (search-forward "► echo first" nil 'noerror)))))

    (should (equal (concat "$ echo first\n"
                           "first\n"
                           "$ echo second\n"
                           "second\n"
                           "$ echo second\n"
                           "search: echo se<>\n"
                           "► echo second")
                   (mistty-test-content :show (point))))))

(mistty-deftest mistty-test-special-prompt-ignore-insert-after-cursor (:shell fish :type all)
  (let ((mistty-special-prompt-regexps '("^search: ")))
    (mistty-send-text "echo first")
    (mistty-send-and-wait-for-prompt)
    (mistty-send-text "echo second")
    (mistty-send-and-wait-for-prompt)
    (mistty-send-key 1 (kbd "C-r"))
    (mistty-wait-for-output :str "search:" :start (point-min))
    (should mistty--special-prompt)

    (mistty-send-text "echo")

    ;; ignore insertion after cursor
    (mistty-run-command
     (goto-char (1+ (mistty-cursor)))
     (insert "se"))

    (mistty-send-text " fi")
    (mistty-wait-for-output
     :test (lambda ()
             (save-excursion
               (goto-char (point-min))
               (not (search-forward "► echo second" nil 'noerror)))))

    (should (equal (concat "$ echo first\n"
                           "first\n"
                           "$ echo second\n"
                           "second\n"
                           "$ echo first\n"
                           "search: echo fi\n"
                           "► echo first")
                   (mistty-test-content)))))

(mistty-deftest mistty-test-special-prompt-ignore-insert-before-cursor (:shell fish :type all)
  (let ((mistty-special-prompt-regexps '("^search: ")))
    (mistty-send-text "echo first")
    (mistty-send-and-wait-for-prompt)
    (mistty-send-text "echo second")
    (mistty-send-and-wait-for-prompt)
    (mistty-send-key 1 (kbd "C-r"))

    (mistty-wait-for-output :str "► echo first" :start (point-min))
    (mistty-wait-for-output :str "search: " :cursor-at-end t :start (point-min))
    (should mistty--special-prompt)

    (mistty-send-text "echo")
    (mistty-wait-for-output :str "search: echo" :cursor-at-end t :start (point-min))

    ;; insertion before cursor are just appended
    (mistty-run-command
     (goto-char (pos-bol))
     (insert "more"))
    (mistty-send-text "less")
    (mistty-wait-for-output :str "(no matches)")
    (mistty-wait-for-output :str "search: echoless" :cursor-at-end t :start (point-min))

    (should (equal (concat "$ echo first\n"
                           "first\n"
                           "$ echo second\n"
                           "second\n"
                           "$\n"
                           "search: echoless\n"
                           "(no matches)")
                   (mistty-test-content)))))

(mistty-deftest mistty-test-special-prompt-delete (:shell fish :type all)
  (let ((mistty-special-prompt-regexps '("^search: ")))
    (mistty-send-text "echo first")
    (mistty-send-and-wait-for-prompt)
    (mistty-send-text "echo second")
    (mistty-send-and-wait-for-prompt)
    (mistty-send-key 1 (kbd "C-r"))
    (mistty-wait-for-output :str "search:" :start (point-min))
    (should mistty--special-prompt)

    (mistty-send-text "echo sec")

    ;; replay deletion
    (mistty-run-command
     (backward-kill-word 1))

    ;; "echo first" should (eventually) reappear as a match
    (mistty-wait-for-output :str "► echo first")

    (should (equal (concat "$ echo first\n"
                           "first\n"
                           "$ echo second\n"
                           "second\n"
                           "$ echo second\n"
                           "search: echo <>\n"
                           "► echo second  ► echo first")
                   (mistty-test-content :show (point))))))

(mistty-deftest mistty-test-special-prompt-ignore-delete-after-cursor (:shell fish :type all)
  (let ((mistty-special-prompt-regexps '("^search: ")))
    (mistty-send-text "echo first")
    (mistty-send-and-wait-for-prompt)
    (mistty-send-text "echo second")
    (mistty-send-and-wait-for-prompt)
    (mistty-send-key 1 (kbd "C-r"))
    (mistty-wait-for-output :str "search:" :start (point-min))
    (should mistty--special-prompt)

    (mistty-send-text "echo")

    ;; ignore deletion after cursor
    (mistty-run-command
     (delete-region (mistty-test-pos-after "►") (point-max)))

    (mistty-send-text " se")
    (mistty-wait-for-output
     :test (lambda ()
             (save-excursion
               (goto-char (point-min))
               (not (search-forward "► echo first" nil 'noerror)))))

    (should (equal (concat "$ echo first\n"
                           "first\n"
                           "$ echo second\n"
                           "second\n"
                           "$ echo second\n"
                           "search: echo se\n"
                           "► echo second")
                   (mistty-test-content)))))

(mistty-deftest mistty-test-special-prompt-ignore-delete-before-cursor (:shell fish :type all)
  (let ((mistty-special-prompt-regexps '("^search: ")))
    (mistty-send-text "echo first")
    (mistty-send-and-wait-for-prompt)
    (mistty-send-text "echo second")
    (mistty-send-and-wait-for-prompt)
    (mistty-send-key 1 (kbd "C-r"))
    (mistty-wait-for-output :str "search:" :start (point-min))
    (should mistty--special-prompt)

    (mistty-send-text "echo")

    (mistty-run-command
     (delete-region (pos-bol) (+ 4 (pos-bol))))

    (mistty-send-text " se")
    (mistty-wait-for-output
     :test (lambda ()
             (save-excursion
               (goto-char (point-min))
               (not (search-forward "► echo first" nil 'noerror)))))

    (should (equal (concat "$ echo first\n"
                           "first\n"
                           "$ echo second\n"
                           "second\n"
                           "$ echo second\n"
                           "search: echo se\n"
                           "► echo second")
                   (mistty-test-content)))))

(mistty-deftest mistty-test-special-prompt-search-in-completion (:shell fish :type all)
  (let ((mistty-special-prompt-regexps '("^search: ")))
    (dotimes (i 4)
      (mistty-send-text (format "function foobar_%s; echo foobar %s; end" i i))
      (mistty-send-and-wait-for-prompt))
    (mistty-send-text "fooba")
    (let ((start (point)))
      (mistty-run-command
       (mistty-tab-command))
      (mistty-wait-for-output :str "foobar_" :start start)
      (mistty-send-key 1 (kbd "C-s"))
      (mistty-wait-for-output :str "search:" :start (point-min))
      (should mistty--special-prompt)

      (mistty-send-text "2")

      ;; 1st RET leaves the mode, 2nd executes the command.
      (mistty-send-key 2 (kbd "RET"))

      (mistty-wait-for-output :str "foobar 2" :start start)
      (should-not mistty--special-prompt))))

(mistty-deftest mistty-test-special-prompt-nushell (:shell nushell :type all)
  (mistty-run-command
   (insert "echo first"))
  (mistty-send-and-wait-for-prompt)
  (mistty-run-command
   (insert "echo second"))
  (mistty-send-and-wait-for-prompt)
  (mistty-run-command
   (insert "echo third"))
  (mistty-send-and-wait-for-prompt)
  (mistty-test-narrow (mistty--bol (point)))
  (mistty--send-string mistty-proc "\C-r")
  (mistty-wait-for-output :regexp "^Page ")
  (should mistty--special-prompt)
  (mistty-send-text "thi")
  (mistty-wait-for-output :str "0: echo third")
  (mistty--send-string mistty-proc "\n time\n")
  (mistty-wait-for-output :regexp "1 │ time")
  (should-not mistty--special-prompt))

(mistty-deftest mistty-test-forbid-wrong-position (:shell fish :type all)
  ;; This test tries to confuse MisTTY by having fish
  ;; echo search:.
  (let ((mistty-special-prompt-regexps '("^search: ")))
    (mistty-send-text "echo foobar")
    (mistty-send-and-wait-for-prompt)
    (mistty-send-text "echo search:")
    (mistty-send-and-wait-for-prompt)
    (mistty-send-text "echo")
    (mistty-run-command
     (mistty-tab-command))
    (mistty-wait-for-output :str "search:")
    (should-not mistty--special-prompt)))

(mistty-deftest mistty-test-special-prompt-i-search-zsh (:shell zsh :type all)
  (mistty-run-command
   (insert "echo first"))
  (mistty-send-and-wait-for-prompt)
  (mistty-run-command
   (insert "echo second"))
  (mistty-send-and-wait-for-prompt)
  (mistty-run-command
   (insert "echo third"))
  (mistty-send-and-wait-for-prompt)
  (mistty-test-narrow (mistty--bol (point)))
  (mistty--send-string mistty-proc "\C-r")
  (mistty-wait-for-output :str "bck-i-search:")
  (should mistty--special-prompt)
  (mistty--send-string mistty-proc "thi\C-e time's the charm\n")
  (mistty-wait-for-output :str "third time's the charm")
  (should-not mistty--special-prompt))

(mistty-deftest mistty-test-special-prompt-failing-i-search-zsh (:shell zsh :type all)
  (mistty-run-command
   (insert "echo first"))
  (mistty-send-and-wait-for-prompt)
  (mistty-run-command
   (insert "echo second"))
  (mistty-send-and-wait-for-prompt)
  (mistty-run-command
   (insert "echo third"))
  (mistty-send-and-wait-for-prompt)
  (mistty-test-narrow (mistty--bol (point)))
  (mistty--send-string mistty-proc "\C-r")
  (mistty-wait-for-output :str "bck-i-search:")
  (should mistty--special-prompt)
  (mistty--send-string mistty-proc "notfound")
  (mistty-wait-for-output :str "failing bck-i-search:")
  (should mistty--special-prompt))

(mistty-deftest mistty-test-eof-on-possible-but-outdated-prompt ( :type all)
  (mistty-send-text "p=prompt")
  (mistty-send-and-wait-for-prompt)
  (mistty-send-text "printf \"output;\\n\\$ non-$p\\ncontinue\"; read; echo .")
  (let ((start (1+ (mistty-cursor))))
    (mistty-send-and-wait-for-prompt)

    (mistty-test-goto "non-prompt")
    (mistty-beginning-of-line)
    (mistty-end-of-line-or-goto-cursor)
    (mistty-send-and-wait-for-prompt)

    (should (equal
             (concat
              "output;\n"
              "$ non-prompt\n"
              "continue\n"
              ".\n"
              "$ <>")
             (mistty-test-content
              :start start
              :show (seq-filter (lambda (pos) (>= pos start))
                                (mistty-test-all-inputs)))))))

(mistty-deftest mistty-test-undo-insert ( :type all)
  (setq buffer-undo-list nil)
  (cl-loop for key across "echo"
           do (mistty-run-command
               (mistty-send-key 1 (char-to-string key))))
  (mistty-wait-for-output :str "echo" :start (point-min))
  (mistty-run-command (undo))
  (mistty-wait-for-output
   :test
   (lambda ()
     (equal "$" (mistty-test-content)))))

(mistty-deftest mistty-test-undo-backward-delete ( :type all)
  (setq buffer-undo-list nil)
  (mistty-send-text "echo test")
  (mistty-run-command
   (mistty-backward-delete-char 4))
  (mistty-wait-for-output
   :test
   (lambda ()
     (equal "$ echo" (mistty-test-content))))
  (mistty-run-command (undo))
  (mistty-wait-for-output :str "echo test" :start (point-min)))

(mistty-deftest mistty-test-undo-delete ( :type all)
  (setq buffer-undo-list nil)
  (mistty-send-text "echo hello world")
  (mistty-run-command
   (mistty-test-goto "world"))
  (mistty-run-command
   (mistty-delete-char 2))
  (mistty-wait-for-output :str "hello rld" :start (point-min))
  (mistty-run-command (undo))
  (mistty-wait-for-output :str "hello world" :start (point-min)))

(mistty-deftest mistty-test-undo-delete-eof ( :type all)
  (setq buffer-undo-list nil)
  (mistty-send-text "echo hello world")
  (mistty-run-command
   (mistty-test-goto "world"))
  (mistty-run-command
   (mistty-delete-char 100)) ;; deletes past EOF
  (mistty-wait-for-output :regexp "hello $" :start (point-min))
  (mistty-run-command (undo))
  (mistty-wait-for-output :str "hello world" :start (point-min)))

(mistty-deftest mistty-test-undo-multiple-types ( :type all)
  (let ((mistty-expected-issues '(hard-timeout)))
    (mistty-send-text "echo hello world.")
    ;; replayed command
    (mistty-run-command
     (mistty-test-goto-after "world")
     (backward-kill-word 1))

    ;; insert
    (mistty-run-command
     (mistty-self-insert 1 ?f))
    (mistty-run-command
     (mistty-self-insert 3 ?o))

    ;; delete
    (mistty-run-command
     (mistty-backward-delete-char))
    (mistty-wait-for-output :str "echo hello foo." :start (point-min))

    ;; undo delete
    (mistty-run-command
     (let ((this-command 'undo))
       (undo)))
    (mistty-wait-for-output :str "echo hello fooo." :start (point-min))

    ;; undo insert
    (mistty-run-command
     (let ((this-command 'undo)
           (last-command 'undo))
       (undo)))
    (mistty-wait-for-output :str "echo hello ." :start (point-min))

    ;; undo replayed insert
    (mistty-run-command
     (let ((this-command 'undo)
           (last-command 'undo))
       (undo)))
    (mistty-wait-for-output :str "echo hello world." :start (point-min))

    ;; flakiness in the position might indicate that the building of
    ;; the position on the last undo sequence isn't correct, as we
    ;; can't necessarily rely on (mistty-cursor) being up-to-date when
    ;; inserting keys quickly.
    ))

(mistty-deftest mistty-test-sudo (:type all :selected t)
  (mistty-send-text "echo ok")
  (mistty-run-command
   (call-interactively 'mistty-sudo))
  (mistty-wait-for-output :str "$ sudo echo ok" :cursor-at-end t)
  (should (equal "$ sudo echo ok<>" (mistty-test-content :show (point)))))

(mistty-deftest mistty-test-sudo-in-scrollback (:type all :selected t)
  (mistty-send-text "echo one")
  (mistty-send-and-wait-for-prompt)
  (mistty-send-text "echo ok")
  (mistty-run-command
   (goto-char (point-min))
   (search-forward "one"))
  (mistty-run-command
   (call-interactively 'mistty-sudo))
  (mistty-wait-for-output :str "$ sudo echo ok" :cursor-at-end t :start mistty-sync-marker)
  (should (equal "$ sudo echo ok<>"
                 (mistty-test-content :start mistty-sync-marker :show (point)))))

(ert-deftest mistty-test-create/alacritty ()
  (let ((mistty-terminal-type 'alacritty))
    (mistty-test-create)))

(ert-deftest mistty-test-create/eterm ()
  (let ((mistty-terminal-type 'eterm))
    (mistty-test-create)))

(defun mistty-test-create ()
  (let ((buf (mistty-create mistty-test-bash-exe)))
    (unwind-protect
        (with-current-buffer buf
          (should (equal 'mistty-mode major-mode))
          (should (process-live-p mistty-proc)))
      (let ((kill-buffer-query-functions nil))
        (kill-buffer buf)))))

(defun mistty-test-assert-install-fallback-buttons (prefix)
  "Assert clickable install buttons exist and work before `mistty-sync-marker'."
  (let (called)
    (cl-letf (((symbol-function 'mistty-install-dwim)
               (lambda () (interactive) (push 'dwim called)))
              ((symbol-function 'mistty-install)
               (lambda () (interactive) (push 'install called))))
      (save-excursion
        (goto-char (point-min))
        (should (search-forward "M-x mistty-install-dwim" mistty-sync-marker t))
        (let ((btn (button-at (match-beginning 0))))
          (should btn)
          (push-button (match-beginning 0)))
        (goto-char (point-min))
        (should (search-forward "M-x mistty-install" mistty-sync-marker t))
        ;; Skip past mistty-install-dwim to find the M-x mistty-install button
        (when (looking-at "-dwim")
          (should (search-forward "M-x mistty-install" mistty-sync-marker t)))
        (let ((btn (button-at (match-beginning 0))))
          (should btn)
          (push-button (match-beginning 0)))))
    (should (equal '(install dwim) called))
    (should (string-match-p "M-x mistty-install-dwim" prefix))
    (should (string-match-p "M-x mistty-install\\b" prefix))))

(ert-deftest mistty-test-create-fallback-module-missing ()
  (dolist (term-type '(nil alacritty))
    (let ((mistty-terminal-type term-type)
          (fill-column 1000) ; avoid fill-paragraph confusing tests
          (mistty-log mistty-test-log))
      (cl-letf (((symbol-function 'mistty-alacritty-load)
                 (lambda (&optional _noerror) nil)))
        (let ((buf (mistty-create (list mistty-test-bash-exe "--noprofile" "--norc" "-i"))))
          (unwind-protect
              (with-current-buffer buf
                (mistty-log "BUF<<EOF\n%sEOF" (buffer-string))
                (should (equal 'mistty-mode major-mode))
                (should (process-live-p mistty-proc))
                (should (eq 'eterm mistty-terminal-type))
                (should (mistty--term-eterm-p mistty--term))
                (should (> mistty-sync-marker (point-min)))
                (let ((prefix (buffer-substring-no-properties (point-min) mistty-sync-marker)))
                  (should (string-match-p "to an eterm terminal" prefix))
                  (should (string-match-p "not found" prefix))
                  (should (string-match-p (regexp-quote (mistty-alacritty-modulename)) prefix))
                  (mistty-test-assert-install-fallback-buttons prefix))
                ;; Verify the terminal is usable and the message stays intact.
                (let ((term-start (marker-position mistty-sync-marker)))
                  (mistty--send-string mistty-proc "echo fallback-ok\n")
                  (mistty-wait-for-output :str "fallback-ok" :start term-start))
                (let ((prefix (buffer-substring-no-properties (point-min) mistty-sync-marker)))
                  (should (string-match-p "to an eterm terminal" prefix))))
            (let ((kill-buffer-query-functions nil))
              (kill-buffer buf))))))))

(ert-deftest mistty-test-create-fallback-wrong-version ()
  (skip-unless (mistty-alacritty-load 'noerror))
  (dolist (term-type '(nil alacritty))
    (let ((mistty-terminal-type term-type)
          (mistty-log mistty-test-log)
          (fill-column 1000) ; avoid fill-paragraph confusing tests
          (mistty-alacritty-version "9.9.9-test"))
      (let ((buf (mistty-create (list mistty-test-bash-exe "--noprofile" "--norc" "-i"))))
        (unwind-protect
            (with-current-buffer buf
              (mistty-log "BUF<<EOF\n%sEOF" (buffer-string))
              (should (equal 'mistty-mode major-mode))
              (should (process-live-p mistty-proc))
              (should (eq 'eterm mistty-terminal-type))
              (should (mistty--term-eterm-p mistty--term))
              (should (> mistty-sync-marker (point-min)))
              (let ((prefix (buffer-substring-no-properties (point-min) mistty-sync-marker)))
                (should (string-match-p "to an eterm terminal" prefix))
                (should (string-match-p "version mismatch" prefix))
                (should (string-match-p "9\\.9\\.9-test" prefix))
                (should (string-match-p "restarting Emacs" prefix))
                (mistty-test-assert-install-fallback-buttons prefix))
              ;; Verify the terminal is usable.
              (let ((term-start (marker-position mistty-sync-marker)))
                (mistty--send-string mistty-proc "echo version-fallback-ok\n")
                (mistty-wait-for-output :str "version-fallback-ok" :start term-start)))
          (let ((kill-buffer-query-functions nil))
            (kill-buffer buf)))))))

(ert-deftest mistty-test-create-fallback-load-error ()
  (dolist (term-type '(nil alacritty))
    (let ((mistty-terminal-type term-type)
          (fill-column 1000) ; avoid fill-paragraph confusing tests
          (mistty-log mistty-test-log))
      (cl-letf (((symbol-function 'mistty-alacritty-load)
                 (lambda (&optional _noerror)
                   (error "simulated module load failure"))))
        (let ((buf (mistty-create (list mistty-test-bash-exe "--noprofile" "--norc" "-i"))))
          (unwind-protect
              (with-current-buffer buf
                (mistty-log "BUF<<EOF\n%sEOF" (buffer-string))
                (should (equal 'mistty-mode major-mode))
                (should (process-live-p mistty-proc))
                (should (eq 'eterm mistty-terminal-type))
                (should (mistty--term-eterm-p mistty--term))
                (should (> mistty-sync-marker (point-min)))
                (let ((prefix (buffer-substring-no-properties (point-min) mistty-sync-marker)))
                  (should (string-match-p "to an eterm terminal" prefix))
                  (should (string-match-p "simulated module load failure" prefix))
                  (mistty-test-assert-install-fallback-buttons prefix))
                (let ((term-start (marker-position mistty-sync-marker)))
                  (mistty--send-string mistty-proc "echo load-error-ok\n")
                  (mistty-wait-for-output :str "load-error-ok" :start term-start)))
            (let ((kill-buffer-query-functions nil))
              (kill-buffer buf))))))))

(ert-deftest mistty-test-create-fallback-no-module-support ()
  (dolist (term-type '(nil alacritty))
    (let ((mistty-terminal-type term-type)
          (mistty-log mistty-test-log)
          (fill-column 1000) ; avoid fill-paragraph confusing tests
          (module-file-suffix nil))
      (let ((buf (mistty-create (list mistty-test-bash-exe "--noprofile" "--norc" "-i"))))
        (unwind-protect
            (with-current-buffer buf
              (mistty-log "BUF<<EOF\n%sEOF" (buffer-string))
              (should (equal 'mistty-mode major-mode))
              (should (process-live-p mistty-proc))
              (should (eq 'eterm mistty-terminal-type))
              (should (mistty--term-eterm-p mistty--term))
              (should (> mistty-sync-marker (point-min)))
              (let ((prefix (buffer-substring-no-properties (point-min) mistty-sync-marker)))
                (should (string-match-p "to an eterm terminal" prefix))
                (should (string-match-p "dynamic module support" prefix))
                (should-not (string-match-p "mistty-install" prefix))))
          (let ((kill-buffer-query-functions nil))
            (kill-buffer buf)))))))

(ert-deftest mistty-test-create-eterm-no-fallback-warning ()
  (let ((mistty-terminal-type 'eterm)
        (mistty-log mistty-test-log)
        (fill-column 1000) ; avoid fill-paragraph confusing tests
        (mistty-alacritty-version "9.9.9-test"))
    (let ((buf (mistty-create (list mistty-test-bash-exe "--noprofile" "--norc" "-i"))))
      (unwind-protect
          (with-current-buffer buf
            (mistty-log "BUF<<EOF\n%sEOF" (buffer-string))
            (should (equal 'mistty-mode major-mode))
            (should (process-live-p mistty-proc))
            (should (eq 'eterm mistty-terminal-type))
            (should (mistty--term-eterm-p mistty--term))
            (should-not (string-match-p
                         "eterm"
                         (buffer-substring-no-properties (point-min) (point-max)))))
        (let ((kill-buffer-query-functions nil))
          (kill-buffer buf))))))

(ert-deftest mistty-test-create-with-prefix-arg/alacritty ()
  (let ((mistty-terminal-type 'alacritty))
    (mistty-test-create-with-prefix-arg)))

(ert-deftest mistty-test-create-with-prefix-arg/eterm ()
  (let ((mistty-terminal-type 'eterm))
    (mistty-test-create-with-prefix-arg)))

(defun mistty-test-create-with-prefix-arg ()
  (let ((buf (let* ((default-directory (getenv "HOME"))
                    (mistty-shell-command mistty-test-bash-exe)
                    (current-prefix-arg 1)
                    (this-command 'mistty-create)
                    (read-file-name-function #'read-file-name-default))
             (ert-simulate-keys '(?/ ?/ ?\C-j) (mistty-create)))))
    (unwind-protect
        (with-current-buffer buf
          (should (equal 'mistty-mode major-mode))
          (should (equal "/" default-directory)))
      (let ((kill-buffer-query-functions nil))
        (kill-buffer buf)))))

(ert-deftest mistty-test-create-other-window-with-prefix-arg/alacritty ()
  (let ((mistty-terminal-type 'alacritty))
    (mistty-test-create-other-window-with-prefix-arg)))

(ert-deftest mistty-test-create-other-window-with-prefix-arg/eterm ()
  (let ((mistty-terminal-type 'eterm))
    (mistty-test-create-other-window-with-prefix-arg)))

(defun mistty-test-create-other-window-with-prefix-arg ()
  (let ((buf (let* ((default-directory (getenv "HOME"))
                    (mistty-shell-command mistty-test-bash-exe)
                    (current-prefix-arg 1)
                    (this-command 'mistty-create-other-window)
                    (read-file-name-function #'read-file-name-default))
             (ert-simulate-keys '(?/ ?/ ?\C-j) (mistty-create-other-window)))))
    (unwind-protect
        (with-current-buffer buf
          (should (equal 'mistty-mode major-mode))
          (should (equal "/" default-directory)))
      (let ((kill-buffer-query-functions nil))
        (kill-buffer buf)))))

(ert-deftest mistty-test-create-command-with-args/alacritty ()
  (let ((mistty-terminal-type 'alacritty))
    (mistty-test-create-command-with-args)))

(ert-deftest mistty-test-create-command-with-args/eterm ()
  (let ((mistty-terminal-type 'eterm))
    (mistty-test-create-command-with-args)))

(defun mistty-test-create-command-with-args ()
  (let ((buf (mistty-create
              (list mistty-test-bash-exe "--norc" "--noprofile" "--restricted"))))
    (unwind-protect
        (with-current-buffer buf
          ;; The normal setup hasn't been done, so we can't rely on
          ;; the usual helpers.
          (mistty--send-string mistty-proc "cd /\n")
          (mistty-wait-for-output
           :test (lambda ()
                   (string-match ".*bash: cd: restricted.*" (mistty-test-content)))))
      (let ((kill-buffer-query-functions nil))
        (kill-buffer buf)))))

(ert-deftest mistty-test-create-mistty-shell-command/alacritty ()
  (let ((mistty-terminal-type 'alacritty))
    (mistty-test-create-mistty-shell-command)))

(ert-deftest mistty-test-create-mistty-shell-command/eterm ()
  (let ((mistty-terminal-type 'eterm))
    (mistty-test-create-mistty-shell-command)))

(defun mistty-test-create-mistty-shell-command ()
  (let* ((mistty-shell-command
          (list mistty-test-bash-exe "--norc" "--noprofile" "--restricted"))
         (buf (mistty-create)))
    (unwind-protect
        (with-current-buffer buf
          ;; The normal setup hasn't been done, so we can't rely on
          ;; the usual helpers.
          (mistty--send-string mistty-proc "cd /\n")
          (mistty-wait-for-output
           :test (lambda ()
                   (string-match ".*bash: cd: restricted.*" (mistty-test-content)))))
      (let ((kill-buffer-query-functions nil))
        (kill-buffer buf)))))

(ert-deftest mistty-test-cycle-and-create/alacritty ()
  (let ((mistty-terminal-type 'alacritty))
    (mistty-test-cycle-and-create)))

(ert-deftest mistty-test-cycle-and-create/eterm ()
  (let ((mistty-terminal-type 'eterm))
    (mistty-test-cycle-and-create)))

(defun mistty-test-cycle-and-create ()
  (let ((mistty-shell-command mistty-test-bash-exe)
        (start-buf (current-buffer))
        (first-buf nil)
        (second-buf nil)
        (third-buf nil)
        (last-command nil)
        (this-command nil)
        (current-prefix-arg nil)
        (bufs nil))
    (unwind-protect
        (let ((call-mistty (lambda ()
                             (setq this-command 'mistty)
                             (let ((buf (mistty nil (lambda (buf) (memq buf bufs)))))
                               (cl-pushnew buf bufs)
                               (setq last-command this-command)
                               buf))))

          ;; first call creates a new buffer
          (setq first-buf (funcall call-mistty))
          (should (buffer-live-p first-buf))
          (with-current-buffer first-buf
            (should (equal 'mistty-mode major-mode)))

          ;; second call goes back to that buffer
          (pop-to-buffer start-buf)
          (should (progn
                    "create first-buf"
                    (equal first-buf (funcall call-mistty))))

          ;; another call creates a second mistty buffer
          (setq second-buf (funcall call-mistty))
          (should (progn
                    "create second-buf"
                    (buffer-live-p second-buf)))
          (should-not (equal first-buf second-buf))
          (with-current-buffer second-buf
            (should (equal 'mistty-mode major-mode)))

          ;; some time later
          (pop-to-buffer start-buf)
          (setq last-command nil)
          (should (progn
                    "first call goes back to 1st buffer"
                    (equal first-buf (funcall call-mistty))))
          (should (progn
                    "second call goes back to 2nd buffer"
                    (equal second-buf (funcall call-mistty))))
          (should (progn
                    "...and back to the 1st"
                    (equal first-buf (funcall call-mistty))))

          ;; calling mistty with an argument creates a 3rd buffer
          (let ((current-prefix-arg 1))
            (setq third-buf (funcall call-mistty)))
          (should (progn
                    "C-u M-x mistty should have create a 3rd buffer"
                    (and (not (eq third-buf first-buf))
                         (not (eq third-buf second-buf)))))
          (with-current-buffer third-buf
            (should (equal 'mistty-mode major-mode)))

          ;; and later on, we cycle through the three buffers again.
          (setq last-command nil)
          (pop-to-buffer start-buf)
          (should (progn
                    "cycle through 3 buffers, first call"
                    (equal first-buf (funcall call-mistty))))
          (should (progn
                    "cycle through 3 buffers, second call"
                    (equal second-buf (funcall call-mistty))))
          (should (progn
                    "cycle through 3 buffers, third call"
                    (equal third-buf (funcall call-mistty))))
          (should (progn
                    "cycle through 3 buffers, 4th call"
                    (equal first-buf (funcall call-mistty)))))

      ;; unwind
      (let ((kill-buffer-query-functions nil))
        (dolist (buf bufs)
          (kill-buffer buf))))))

(ert-deftest mistty-test-cycle-and-create-default-directory/alacritty ()
  (let ((mistty-terminal-type 'alacritty))
    (mistty-test-cycle-and-create-default-directory)))
(ert-deftest mistty-test-cycle-and-create-default-directory/eterm ()
  (let ((mistty-terminal-type 'eterm))
    (mistty-test-cycle-and-create-default-directory)))

(defun mistty-test-cycle-and-create-default-directory ()
  (let ((mistty-shell-command mistty-test-bash-exe)
        (home (expand-file-name (getenv "HOME")))
        (first-buf nil)
        (second-buf nil)
        (last-command nil)
        (this-command nil)
        (bufs nil))
    (unwind-protect
        (let ((start-buf (let ((buf (generate-new-buffer "start-buf")))
                           (push buf bufs)
                           buf))
              (call-mistty (lambda ()
                             (setq this-command 'mistty)
                             (let ((buf (mistty nil (lambda (buf) (memq buf bufs)))))
                               (cl-pushnew buf bufs)
                               (setq last-command this-command)
                               buf))))

          ;; start with a buffer in home
          (pop-to-buffer start-buf)
          (should (eq start-buf (current-buffer)))
          (setq default-directory home)

          (setq first-buf (funcall call-mistty))
          (with-current-buffer first-buf
            (should (equal home default-directory)))

          ;; some time later, start-buf is in a different directory
          (pop-to-buffer start-buf)
          (should (eq start-buf (current-buffer)))
          (setq default-directory "/")
          (setq last-command nil)
          (should (progn
                    "first call goes back to 1st buffer"
                    (equal first-buf (funcall call-mistty))))
          (setq second-buf (funcall call-mistty))
          (should-not (progn "second call creates a new buffer"
                             (equal first-buf second-buf)))

          ;; second-buf is in "/", the default-directory of start-buf,
          ;; even though when mistty was called, the current buffer
          ;; was first-buf, whose default-directory is home.
          (with-current-buffer second-buf
            (should (equal "/" default-directory))))

      ;; unwind
      (let ((kill-buffer-query-functions nil))
        (dolist (buf bufs)
          (kill-buffer buf))))))

(ert-deftest mistty-test-mistty-other-window/alacritty ()
  (let ((mistty-terminal-type 'alacritty))
    (mistty-test-mistty-other-window)))

(ert-deftest mistty-test-mistty-other-window/eterm ()
  (let ((mistty-terminal-type 'eterm))
    (mistty-test-mistty-other-window)))

(defun mistty-test-mistty-other-window ()
  (let* ((mistty-shell-command mistty-test-bash-exe)
         (buf (mistty-other-window)))
    (unwind-protect
        (with-current-buffer buf
          (should (equal 'mistty-mode major-mode))
          (should (equal buf (window-buffer (selected-window))))
          (should (equal 2 (length (window-list)))))
      (let ((kill-buffer-query-functions nil))
        (kill-buffer buf)))))

(mistty-deftest mistty-test-window-size
    (:selected t :term-size 'window :type all :turtles t)
  ;; initial window, half height
  (should (equal (cons 79 10)
                 (cons (mistty--term-columns mistty--term)
                       (mistty--term-lines mistty--term))))
  (mistty-send-text "echo $(tput cols)x$(tput lines)")
  (should (equal "79x10" (mistty-send-and-capture-command-output)))

  (delete-other-windows)
  (should (redisplay t)) ;; recompute size

  ;; full height
  (should (equal (cons 79 22)
                 (cons (mistty--term-columns mistty--term)
                       (mistty--term-lines mistty--term))))

  ;; make sure the process was told about the change
  (mistty-send-text "echo $(tput cols)x$(tput lines)")
  (should (equal "79x22" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-window-size-resize-other-window
    (:selected t :term-size 'window :type all :turtles t)
  (let ((work-buffer (current-buffer))
        (work-window (selected-window)))
    ;; initial window, half height
    (mistty-send-text "echo $(tput cols)x$(tput lines)")
    (should (equal "79x10" (mistty-send-and-capture-command-output)))

    (should (equal 11 (window-size work-window)))
    (other-window 1)
    (shrink-window 2)
    (should (equal 13 (window-size work-window)))

    (should (redisplay t)) ;; recompute terminal size

    (with-current-buffer work-buffer
      (mistty-send-text "echo $(tput cols)x$(tput lines)")
      (should (equal "79x12" (mistty-send-and-capture-command-output))))))

(mistty-deftest mistty-test-window-width
    (:selected t :term-size 'window :type all :turtles t)
  (delete-other-windows)
  (should (redisplay t)) ;; recompute size

  (mistty-send-text "tput cols")
  (should (equal "79" (mistty-send-and-capture-command-output)))

  (mistty-send-text "tput lines")
  (should (equal "22" (mistty-send-and-capture-command-output)))

  ;; Since window width is 79, there should be just enough space to
  ;; display B on one line. A is shorter and C is too long to fit.
  ;; This makes sure that the computed window width is correct.
  (mistty-send-text "printf 'A%.0s'  {1..78}; echo; printf 'B%.0s'  {1..79}; echo; printf 'C%.0s'  {1..80}; echo")
  (mistty-send-and-wait-for-prompt)

  (turtles-with-grab-buffer (:trim nil)
    (let (start end)
      (goto-char (point-min))
      (search-forward "AAAA")
      (setq start (match-beginning 0))

      (goto-char (point-max))
      (search-backward "C")
      (setq end (match-end 0))

      (should
       (string-match
        (concat
         "AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA\n"
         "BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB\n"
         "CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC\n"
         "C")
        (mistty-test-content :trim t :start start :end end))))))

(mistty-deftest mistty-test-set-terminal-size
    (:selected t :term-size 'window :type all :turtles t)
  (mistty-set-terminal-size 40 10)
  (mistty-send-text "echo $(tput cols)x$(tput lines)")
  (should (equal "40x10" (mistty-send-and-capture-command-output)))

  (delete-other-windows)
  (should (redisplay t))

  ;; The above should not have changed the terminal size
  (mistty-send-text "echo $(tput cols)x$(tput lines)")
  (should (equal "40x10" (mistty-send-and-capture-command-output)))

  (mistty-set-terminal-size 160 25)
  (mistty-send-text "echo $(tput cols)x$(tput lines)")
  (should (equal "160x25" (mistty-send-and-capture-command-output)))

  ;; This should re-enable window size tracking
  (mistty-terminal-size-tracks-window)
  (mistty-send-text "echo $(tput cols)x$(tput lines)")
  (should (equal "79x22" (mistty-send-and-capture-command-output)))

  (split-window)
  (should (redisplay t))

  (mistty-send-text "echo $(tput cols)x$(tput lines)")
  (should (equal "79x10" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-grow-shrink-terminal
    (:selected t :term-size 'window :type all)

    (let ((lines (mistty--term-lines mistty--term))
          (cols  (mistty--term-columns mistty--term)))
      (mistty-grow-vertically)

      (should (equal (cons cols (1+ lines)) mistty--terminal-size))
      (should (equal (1+ lines) (mistty--term-lines mistty--term)))

      (mistty-grow-vertically +3)
      (should (equal (cons cols (+ 4 lines)) mistty--terminal-size))
      (should (equal (+ 4 lines) (mistty--term-lines mistty--term)))

      (mistty-send-text "echo $(tput cols)x$(tput lines)")
      (should (equal (format "%ix%i" cols (+ 4 lines))
                     (mistty-send-and-capture-command-output)))

      (mistty-grow-vertically -2)
      (should (equal (cons cols (+ 2 lines)) mistty--terminal-size))
      (should (equal (+ 2 lines) (mistty--term-lines mistty--term)))

      (mistty-shrink-vertically)
      (should (equal (cons cols (1+ lines)) mistty--terminal-size))
      (should (equal (1+ lines) (mistty--term-lines mistty--term)))

      (mistty-terminal-size-tracks-window)
      (should (null mistty--terminal-size))
      (should (equal lines (mistty--term-lines mistty--term)))
      (should (equal cols (mistty--term-columns mistty--term)))

      (mistty-send-text "echo $(tput cols)x$(tput lines)")
      (should (equal (format "%ix%i" cols lines)
                     (mistty-send-and-capture-command-output)))))

(mistty-deftest mistty-test-toggle-size-tracks-window
    (:selected t :term-size 'window :type all :turtles t)

  (should (mistty-terminal-size-tracks-window-p))
  (should (equal 79 (mistty--term-columns mistty--term)))
  (should (equal 10 (mistty--term-lines mistty--term)))

  (mistty-toggle-size-tracks-window)
  (should-not (mistty-terminal-size-tracks-window-p))
  (should (equal '(79 . 10) mistty--terminal-size))

  (delete-other-windows) ; should not affect terminal size
  (should (redisplay t))
  (should (equal 79 (mistty--term-columns mistty--term)))
  (should (equal 10 (mistty--term-lines mistty--term)))

  (mistty-set-terminal-size 40 5)
  (should (equal 40 (mistty--term-columns mistty--term)))
  (should (equal 5 (mistty--term-lines mistty--term)))

  (mistty-toggle-size-tracks-window)
  (should (mistty-terminal-size-tracks-window-p))
  (should (equal 79 (mistty--term-columns mistty--term)))
  (should (equal 22 (mistty--term-lines mistty--term)))

  (split-window) ; should affect terminal size
  (should (redisplay t))
  (should (equal 79 (mistty--term-columns mistty--term)))
  (should (equal 10 (mistty--term-lines mistty--term))))


(mistty-deftest mistty-test-fit-to-window
    (:selected t :term-size '(40 . 10) :type all :turtles t)

    (delete-other-windows)

    (mistty-fit-to-window)
    (should (equal '(79 . 22) mistty--terminal-size))
    (should (equal 79 (mistty--term-columns mistty--term)))
    (should (equal 22 (mistty--term-lines mistty--term)))

    (split-window) ; does not affect terminal size
    (should (redisplay t))
    (should (equal '(79 . 22) mistty--terminal-size))
    (should (equal 79 (mistty--term-columns mistty--term)))
    (should (equal 22 (mistty--term-lines mistty--term)))

    (mistty-toggle-size-tracks-window)
    (should (mistty-terminal-size-tracks-window-p))
    (should (equal 79 (mistty--term-columns mistty--term)))
    (should (equal 10 (mistty--term-lines mistty--term)))

    (delete-other-windows)
    (should (redisplay t))
    (should (equal 79 (mistty--term-columns mistty--term)))
    (should (equal 22 (mistty--term-lines mistty--term)))

    ;; Forcibly set the wrong window size so that fit-to-window can
    ;; fix it.
    (mistty--set-process-window-size 40 10)

    (mistty-fit-to-window)
    (should (mistty-terminal-size-tracks-window-p))
    (should (equal 79 (mistty--term-columns mistty--term)))
    (should (equal 22 (mistty--term-lines mistty--term))))

(mistty-deftest mistty-enforce-min-terminal-size ( :type all)
  (should-error (mistty-set-terminal-size 2 20))
  (should-error (mistty-set-terminal-size 80 2))
  (should-error (mistty-exec "/usr/bin/false" :width 2 :height 20))
  (should-error (mistty-exec "/usr/bin/false" :width 80 :height 2)))

(mistty-deftest mistty-terminal-accepts-min-terminal-size
    (:selected t :term-size 'window :type all :turtles t)
  (let ((mistty--inhibit-fake-nl-cleanup nil))
    (should (equal 8 mistty-min-terminal-width))
    (should (equal 4 mistty-min-terminal-height))

    (mistty-set-terminal-size 8 4)
    (mistty--send-string mistty-proc "echo $(tput cols)x$(tput lines)\n")
    (mistty-wait-for-output :str "8x4")))

(mistty-deftest mistty-test-min-terminal-size (:selected t :term-size '(8 . 4) :type all :turtles t)
  (let ((mistty--inhibit-fake-nl-cleanup nil))
    (mistty-set-terminal-size 8 4)

    (mistty--send-string mistty-proc "echo hello, world")
    (mistty-wait-for-output :regexp "o\n?r\n?l\n?d")

    ;; Fake newlines exist on the terminal...
    (should (equal "$ echo h\nello, wo\nrld"
                   (mistty-test-content)))

    (mistty--send-string mistty-proc "\n")
    (mistty-wait-for-output :regexp "^hel")
    (mistty--send-string mistty-proc "echo foo\n")
    (mistty-wait-for-output :regexp "^foo")
    (mistty-wait-for-output :str "$ " :cursor-at-end t)

    ;; After leaving the terminal zone, only the correct newlines are left.
    (should (equal (concat
                    "$ echo hello, world\n"
                    "hello, world\n"
                    "$ echo foo\n"
                    "foo\n"
                    "$")
                   (mistty-test-content)))))

(mistty-deftest mistty-test-detect-foreign-overlays-labelled ( :type all)
  (let ((mistty-detect-foreign-overlays t) test-overlay)
    (mistty-send-text "echo hello, world")
    (mistty-run-command
     (mistty-test-goto "hello")
     (setq test-overlay (make-overlay (point) (+ 5 (point))))
     (overlay-put test-overlay 'mistty-long-running-command t))

    (mistty-wait-for-output :test (lambda ()
                                    (equal '(mistty-overlays) mistty--inhibit)))
    (should (mistty-long-running-command-p))))

(mistty-deftest mistty-test-foreign-overlay-detection-disabled ( :type all)
  (let ((mistty-detect-foreign-overlays nil) test-overlay)
    (mistty-send-text "echo hello, world")
    (mistty-run-command
     (mistty-test-goto "hello")
     (setq test-overlay (make-overlay (point) (+ 5 (point))))
     (overlay-put test-overlay 'mistty-long-running-command t))

    (should-not (mistty-long-running-command-p))))

(mistty-deftest mistty-test-ignore-unlabelled-foreign-overlays ( :type all)
  (let ((mistty-detect-foreign-overlays t))
    (mistty-send-text "echo hello, world")
    (mistty-run-command
     (mistty-test-goto "hello")
     (make-overlay (point) (+ 5 (point))))

    (should-not mistty--inhibit)))

(mistty-deftest mistty-test-ignore-detected-foreign-overlays-after-C-g ( :type all)
  (let ((mistty-detect-foreign-overlays t))
    (let (test-overlay)
      (mistty-send-text "echo hello, world")
      (mistty-run-command
       (mistty-test-goto "hello")
       (setq test-overlay (make-overlay (point) (+ 5 (point))))
       (overlay-put test-overlay 'mistty-long-running-command t))

      ;; A long command was detected.
      (mistty-wait-for-output :test (lambda ()
                                      (equal '(mistty-overlays) mistty--inhibit)))
      (should (mistty-long-running-command-p))

      ;; Simulate C-g
      (let ((this-command 'keyboard-quit))
        (run-hooks 'pre-command-hook 'post-command-hook))

      ;; We're back to normal.
      (mistty-wait-for-output :test (lambda ()
                                      (not mistty--inhibit)))
      (should-not (mistty-long-running-command-p))

      (should (equal "hello, world"
                     (mistty-send-and-capture-command-output))))))

(ert-deftest mistty-test-autoignore-early-foreign-overlays ()
  (let ((mistty-detect-foreign-overlays t)
        (mistty-mode-hook
         (list (lambda ()
                 (let ((ov (make-overlay (point-min) (point-max))))
                   (overlay-put ov 'mistty-long-running-command t)
                   (mistty-log "MODE HOOK overlay: %s" ov))))))
    (mistty-with-test-buffer ()
      (should-not mistty-detect-foreign-overlays))))

(mistty-deftest mistty-test-detect-completion-in-region ( :type all)
  (mistty-send-text "echo hello")
  (setq completion-in-region-mode t)
  (run-hooks 'completion-in-region-mode-hook)
  (should (equal '(mistty-completion-in-region) mistty--inhibit))
  (mistty-run-command
   (insert ","))
  (mistty-run-command
   (insert " world"))
  (should (equal "$ echo hello, world" (mistty-test-content)))
  (setq completion-in-region-mode nil)
  (run-hooks 'completion-in-region-mode-hook)
  (should (equal nil mistty--inhibit))
  (mistty-wait-for-output :str "hello, world"))

(mistty-deftest mistty-test-report-long-running-command ( :type all)
  (should-not (mistty-long-running-command-p))
  (should (equal " >_" mode-line-process))

  (mistty-report-long-running-command 'test t)
  (should (mistty-long-running-command-p))
  (should (equal " …" mode-line-process))

  (insert "echo hello, world")
  (mistty-report-long-running-command 'test nil)
  (should-not (mistty-long-running-command-p))
  (should (equal " >_" mode-line-process))

  ;; the change made during the long-running command have been
  ;; replayed.
  (mistty-wait-for-output :str "hello, world"))

(mistty-deftest mistty-test-ignore-long-running-command ( :type all)
  (mistty-report-long-running-command 'test-1 t)
  (should (mistty-long-running-command-p))
  (mistty-report-long-running-command 'test-2 t)

  (insert "echo hello, world")

  (mistty-ignore-long-running-command)
  (should-not (mistty-long-running-command-p))

  ;; the change made during the long-running command have been
  ;; replayed.
  (mistty-wait-for-output :str "hello, world"))

(mistty-deftest mistty-test-replays-are-queued ( :type all)
  (let ((unfreeze (mistty-test-freeze-queue)))
    ;; the queue is frozen for now

    ;; put two replays in the queue
    (mistty-run-command-nowait
     (insert "echo hello"))

    (mistty-run-command-nowait
     (insert " world."))

    ;; the work buffer is still frozen, showing a preview.
    (should (equal "$ echo hello world.<>" (mistty-test-content :show (point))))

    ;; restart the queue and wait until it's empty
    (funcall unfreeze)
    (mistty-wait-for-output
     :test (lambda ()
             (mistty--queue-empty-p mistty--queue)))

    (mistty-wait-for-output :str "echo hello world.")
    (should (equal "$ echo hello world.<>" (mistty-test-content :show (point))))))

(mistty-deftest mistty-test-interactive-inserts ( :type all)
  (let ((mistty-interactive-insert-hook nil))
    (let ((start (point))
          (calls))
      (add-hook 'mistty-interactive-insert-hook
                (lambda ()
                  (push (mistty--safe-bufstring start (point))
                        calls)))

      (cl-loop for key across "echo ok"
               do (progn
                    (setq this-command 'mistty-self-insert)
                    (mistty-run-command
                     (mistty-self-insert 1 key))
                    (setq last-command 'mistty-self-insert)))
      (mistty-wait-for-output :str "echo ok")
      (should (length> calls 0))
      (should (equal "echo ok" (car calls)))
      (should (equal "ok" (mistty-send-and-capture-command-output))))))

(mistty-deftest mistty-test-simulate-self-insert-commands ( :type all)
  (let ((mistty-interactive-insert-hook '(mistty-simulate-self-insert-command))
        (mistty-simulate-self-insert-command t)
        pre-calls
        post-calls)
    (add-hook 'pre-command-hook
              (lambda ()
                (push this-command pre-calls)))
    (add-hook 'post-command-hook
              (lambda ()
                (push this-command post-calls)))
    (cl-loop for key across "echo ok"
             do (progn
                  (setq this-command 'mistty-self-insert)
                  (mistty-run-command
                   (mistty-self-insert 1 key))
                  (setq last-command 'mistty-self-insert)))
    (mistty-wait-for-output :str "echo ok")
    (should (length> pre-calls 0))
    (should (length> post-calls 0))
    (should (equal 'self-insert-command (car pre-calls)))
    (should (equal 'self-insert-command (car post-calls)))
    (should (= (length post-calls) (length pre-calls)))
    (should (equal "ok" (mistty-send-and-capture-command-output)))))

(mistty-deftest mistty-test-toggle-fringe ( :type all)
  (mistty-fringe-mode nil)
  (should mistty-fringe-mode)
  (should (overlay-get mistty--sync-ov 'line-prefix))

  (mistty-fringe-mode -1)
  (should-not mistty-fringe-mode)
  (should-not (overlay-get mistty--sync-ov 'line-prefix)))

(mistty-deftest mistty-test-fringe-enabled ( :type all)
  (let ((orig-value mistty-fringe-enabled))
    (customize-set-variable 'mistty-fringe-enabled t)
    (should mistty-fringe-mode)

    (customize-set-variable 'mistty-fringe-enabled nil)
    (should-not mistty-fringe-mode)

    (customize-set-variable 'mistty-fringe-enabled orig-value)))

(mistty-deftest mistty-kill-proc-after-exit (:type all :shell (bash zsh fish))
  (let ((mistty-at-end 'kill-buffer-and-window))
    (add-hook 'mistty-after-process-end-hook #'mistty--at-end)
    (let ((term-proc mistty-proc))
      (mistty-send-text "exit")
      (mistty-send-command)
      (mistty-wait-for-proc-to-die term-proc))))

(mistty-deftest mistty-buffer-after-exit (:type all)
  (let ((mistty-at-end nil))
    (add-hook 'mistty-after-process-end-hook #'mistty--at-end)
    (let ((proc mistty-proc))
      (mistty-send-text "exit")
      (mistty-send-command)
      (mistty-wait-for-output
       :test (lambda ()
               (not (process-live-p proc)))
       :on-error (lambda ()
                   (error "Process didn't die. Status: %s"
                          (process-status proc))))
      (mistty-wait-for-output :str "Process")
      ;; eterm prints the process name, alacritty doesn't
      (should (string-match "Process .*?finished"
                     (mistty-test-content
                      :start (mistty--bol (point-max) 0)))))))

(ert-deftest mistty-keep-buffer-after-immediate-exit/alacritty ()
  (let ((mistty-terminal-type 'alacritty))
    (mistty-keep-buffer-after-immediate-exit)))

(ert-deftest mistty-keep-buffer-after-immediate-exit/eterm ()
  (let ((mistty-terminal-type 'eterm))
    (mistty-keep-buffer-after-immediate-exit)))

(defun mistty-keep-buffer-after-immediate-exit ()
  (let ((mistty-after-process-start-hook nil)
        (mistty-after-process-end-hook '(mistty--at-end))
        (mistty-at-end 'kill-buffer-and-window))
    (ert-with-test-buffer ()
      (mistty-mode)
      (mistty-exec (list mistty-test-bash-exe "--noprofile" "--norc" "-i"))

      ;; Wait for the default prompt
      (mistty-wait-for-output :str "$")

      ;; This doesn't register as interaction, because it doesn't use
      ;; the command.
      (process-send-string mistty-proc "\C-d")
      (mistty-wait-for-output :str "finished\n"))))

(mistty-deftest mistty-kill-buffer-keeps-buffer-if-fails ( :type all)
  (let ((mistty-at-end 'kill-buffer-and-window)
        (mistty-after-process-end-hook '(mistty--at-end))
        (called nil))
    (add-hook 'mistty-after-process-end-hook (lambda (_proc)
                                               (setq called t)))
    (mistty-send-text "exit 10")
    (mistty-send-command)
    (mistty-wait-for-output :test (lambda () called))))

(mistty-deftest mistty-kill-buffer-and-window-stop-when-buffer-killed ( :type all)
  (let ((mistty-at-end 'kill-buffer-and-window)
        (called-first nil)
        (called-last nil)
        term-proc work-buffer)
    (setq mistty-after-process-end-hook
          (list (lambda (_) (setq called-first (current-buffer)))
                #'mistty--at-end
                (lambda (_) (setq called-last (current-buffer)))))
    (setq term-proc mistty-proc)
    (setq work-buffer (current-buffer))
    (mistty-send-text "exit")
    (mistty-send-command)
    (mistty-wait-for-proc-to-die term-proc)
    (should (equal work-buffer called-first))
    (should-not called-last)))

(mistty-deftest mistty-kill-buffer-after-exit-multiple-times ( :type all)
  (let ((mistty-at-end 'kill-buffer-and-window))
    (add-hook 'mistty-after-process-end-hook #'mistty--at-end)
    (add-hook 'mistty-after-process-end-hook #'mistty-kill-buffer)
    (let ((term-proc mistty-proc))
      (mistty-send-text "exit")
      (mistty-send-command)
      (mistty-wait-for-proc-to-die term-proc))))

(ert-deftest mistty-test-buffer-name ()
  (let ((mistty-buffer-name '("mistty")))
    (should (equal "*mistty*" (mistty-new-buffer-name)))))

(ert-deftest mistty-test-buffer-name-shell ()
  (let ((mistty-buffer-name '(mistty-buffer-name-shell))
        (mistty-shell-command "/usr/local/bin/zsh"))
    (should (equal "*zsh*" (mistty-new-buffer-name))))

  (let ((mistty-buffer-name '(mistty-buffer-name-shell))
        (mistty-shell-command '("/usr/bin/fish" "-i")))
    (should (equal "*fish*" (mistty-new-buffer-name)))))

(ert-deftest mistty-test-set-EMACS/alacritty ()
  (let ((mistty-terminal-type 'alacritty))
    (mistty-test-set-EMACS)))

(ert-deftest mistty-test-set-EMACS/eterm ()
  (let ((mistty-terminal-type 'eterm))
    (mistty-test-set-EMACS)))

(defun mistty-test-set-EMACS ()
  (setenv "EMACS" nil) ;; Sometimes set to run Eldev

  (let ((mistty-set-EMACS nil))
    (mistty-with-test-buffer ()
      (mistty-send-text "echo EMACS=${EMACS}")
      (should (equal "EMACS=" (mistty-send-and-capture-command-output)))))
  (let ((mistty-set-EMACS t))
    (mistty-with-test-buffer ()
      (mistty-send-text "echo EMACS=${EMACS}")
      (should (equal (format "EMACS=%s" emacs-version )
                     (mistty-send-and-capture-command-output))))))

(mistty-deftest mistty-test-change-term-colors/alacritty (:turtles t :shell none)
  (unwind-protect
      (progn
        (load-theme 'modus-vivendi 'no-confirm) ;; dark theme
        (mistty-with-test-buffer (:type alacritty :selected t)
          (test-change-term-colors)))
    (ignore-errors
      (dolist (theme custom-enabled-themes)
        (disable-theme theme)))))

(mistty-deftest mistty-test-change-term-colors/eterm (:turtles t :shell none)
  (unwind-protect
      (progn
        (load-theme 'modus-vivendi 'no-confirm) ;; dark theme
        (mistty-with-test-buffer (:type eterm :selected t)
          (test-change-term-colors)))
    (ignore-errors
      (dolist (theme custom-enabled-themes)
        (disable-theme theme)))))

(defun test-change-term-colors ()
  ;; A prompt that sets a color and switches back to the default.
  (mistty--send-string mistty-proc "PS1='\\e[48;5;94m\\e[38;5;15m$ \\e[0m'")
  (mistty-send-and-wait-for-prompt)

  ;; Text should still reference the default face and not
  ;; specific colors.
  (mistty-send-text "echo hello")
  (mistty-send-and-wait-for-prompt)

  (mistty-send-text "echo world")

  (disable-theme 'modus-vivendi)
  (load-theme 'modus-operandi 'no-confirm) ;; light theme

  ;; Allow some time for terminal refresh.
  (accept-process-output mistty-proc 0.1)
  (while (accept-process-output mistty-proc 0))

  ;; We switched from a dark to a light  theme. Make sure the
  ;; background of normal text is light .
  (turtles-with-grab-buffer ()
    (goto-char (point-min))

    ;; scrollback region
    (search-forward "echo hello")
    (goto-char (match-beginning 0))
    (should (equal (color-values (background-color-at-point))
                   (color-values (face-background 'default))))

    ;; terminal region
    (search-forward "echo hello")
    (goto-char (match-beginning 0))
    (should (equal (color-values (background-color-at-point))
                   (color-values (face-background 'default))))))

(mistty-deftest mistty-test-scroll-window-up
    (:shell fish :selected t :type all :turtles t)
  (let ((win (selected-window))
        (testbuf (current-buffer))
        (lastline (lambda (&optional buf)
                    (with-current-buffer (or buf (current-buffer))
                      (save-excursion
                        (goto-char (mistty--blank-end-start))
                        (buffer-substring-no-properties
                         (pos-bol) (pos-eol)))))))
    (delete-other-windows)

    ;; Make sure "fi" is at the bottom of the window
    (mistty-send-text "for i in (seq 0 30); echo line $i; end")
    (mistty-send-and-wait-for-prompt)

    (mistty-send-text "fi")

    (recenter nil 'redisplay)
    (turtles-with-grab-buffer (:win win)
      (should (string-match "^\\$ fi" (funcall lastline))))

    ;; Command completion should display a few lines below the
    ;; prompt. Since we're at the bottom of the window, these
    ;; lines would normally not be visible.
    (mistty-run-command
     (mistty-tab-command))
    (mistty-wait-for-output :regexp "^fi")
    (turtles-with-grab-buffer (:win win)
      (goto-char (point-max))
      (should (equal
               (string-trim (funcall lastline testbuf))
               (string-trim (funcall lastline)))))))

(mistty-deftest mistty-test-keep-active-mark-on-prompt ( :type all)
  (transient-mark-mode 1)

  (mistty-send-text "echo hello, world")
  (mistty-test-goto "hello")

  ;; The terminal moving the cursor should not deactivate the mark.
  (mistty-run-command
   (set-mark (point)))
  (mistty-run-command
   (call-interactively #'mistty-end-of-line-or-goto-cursor))
  (should mark-active)
  (should (equal "hello, world"
                 (buffer-substring-no-properties (mark) (point)))))

(mistty-deftest mistty-test-deactivate-mark-on-send (:selected t :type all)
  (transient-mark-mode 1)

  (mistty-send-text "echo hello, world")
  (mistty-run-command
   (mistty-test-goto "hello")
   (set-mark (point))
   (mistty-test-goto "world"))
  (should (region-active-p))
  ;; Having an active region means that the prompt map is deactivated
  ;; and RET goes through to mistty-mode-map, is handled as
  ;; mistty-newline-or-send-command which deactivates the region and
  ;; calls mistty-send-command.
  (mistty-send-and-wait-for-prompt
   :send (lambda ()
           (execute-kbd-macro (kbd "RET"))))
  (should-not (region-active-p))

  (should (equal (concat "$ echo hello, world\n"
                         "hello, world\n"
                         "$ <>")
                 (mistty-test-content :show (mistty-cursor)))))

(mistty-deftest mistty-test-replay-and-deactivate-mark-on-send (:selected t :type all)
  (transient-mark-mode 1)

  (mistty-send-text "echo hello !")
  (mistty-run-command
   (mistty-test-goto-after "hello")
   (let ((pos (point)))
     (insert ", world")
     (set-mark pos)))
  (should (region-active-p))
  ;; While the region is active, replay is inhibited, so when RET is
  ;; pressed, the change must be replayed and just after the command
  ;; must be sent.
  (mistty-send-and-wait-for-prompt
   :send (lambda ()
           (execute-kbd-macro (kbd "RET"))))
  (should-not (region-active-p))

  (should (equal (concat "$ echo hello, world !\n"
                         "hello, world !\n"
                         "$ <>")
                 (mistty-test-content :show (mistty-cursor)))))

(mistty-deftest mistty-test-recovery (:term-size '(80 . 20) :type all)
  ;; Make sure that there's more text in the term buffer than the
  ;; window height allows.
  (dotimes (i 20)
    (mistty-send-text (format "echo line %d" i))
    (mistty-send-and-wait-for-prompt))

  (mistty-send-text "echo one")
  (mistty-send-and-wait-for-prompt)
  (mistty-send-text "echo two")
  (mistty-send-and-wait-for-prompt)
  (mistty-send-text "for i in {0..5}; do")
  (mistty-send-text "\n  echo -n \"$ \"")
  (mistty-send-text "\n  read")
  (mistty-send-text "\n  echo \"line $i\"")
  (mistty-send-text "\ndone ; printf \"\\r\\e[6;AMODIFIED\\r\\e[6;BDONE\\n\"")
  (dotimes (_ 7)
    (mistty-send-and-wait-for-prompt)
    (mistty-send-key 1 (kbd "C-a")))
  (mistty-send-text "echo three")
  (mistty-send-and-wait-for-prompt)
  (should
   (equal
    (concat
     ;; Skipped beginning "line 0 - 39" at the beginning of the
     ;; buffer.
     "$ echo one\n"
     "one\n"
     "$ echo two\n"
     "two\n"
     "$ for i in {0..5}; do\n"
     ">   echo -n \"$ \"\n"
     ">   read\n"
     ">   echo \"line $i\"\n"
     "> done ; printf \"\\r\\e[6;AMODIFIED\\r\\e[6;BDONE\\n\"\n"

     ;; These are the fake prompts generated by the script above
     ;; to fool MisTTY.

     "$ ^A\n"
     "line 0\n"
     "$ ^A\n"
     "line 1\n"
     "$ ^A\n"
     "line 2\n"

     ;; If recovery doesn't work, we'll see repeated content here.
     "MODIFIED\n"
     "line 3\n"
     "$ ^A\n"
     "line 4\n"
     "$ ^A\n"
     "line 5\n"
     ;; Next prompt after recovery
     "DONE\n"
     "$ echo three\n"
     "three\n"
     "$")
    (mistty-test-content
     :start (save-excursion (goto-char (point-min))
                            (mistty-test-pos "$ echo one"))))))

;; TODO: review this test. Is fakenl cleanup really enabled?
(mistty-deftest mistty-test-recovery-despite-fakenl-cleanup
    (:term-size '(20 . 20) :type all)
      ;; Insert text that'll be too long for the window, so term
      ;; inserts fake newlines, which later get cleaned up when the
      ;; zone transitions to scrollback. These changes should not
      ;; throw off recovery.
      (dotimes (i 20)
        ;; Using mistty-send-string directly as the lines will get fake
        ;; newlines, which confuses mistty-send-text.
        (mistty--send-string
         mistty-proc (format "echo one two three four five six seven eight nine %02.2d\n" i)))
      (mistty-wait-for-output :str "19\n$ ")

      (mistty-run-command (insert "echo one"))
      (mistty-send-and-wait-for-prompt)
      (mistty-run-command (insert "echo two"))
      (mistty-send-and-wait-for-prompt)

      (mistty--send-string
       mistty-proc
       (concat "for i in {0..5}; do"
               "\n  printf '\\033]133;A\\007$ \\033]133;B\\007\'"
               "\n  read"
               "\n  printf \"\\033]133;C\\007line $i\\033]133;D\\007\\n\""
               "\ndone ; printf \"\\r\\e[6;AMODIFIED\\r\\e[6;BDONE\\n\""))
      (dotimes (_ 7)
        (mistty-send-and-wait-for-prompt)
        (mistty-send-key 1 (kbd "C-a")))
      (mistty-send-text "echo three")
      (mistty-send-and-wait-for-prompt)
      (should
       (equal
        (concat
         "$ ^A\n"
         "line 0\n"
         "$ ^A\n"
         "line 1\n"
         "$ ^A\n"
         "line 2\n"
         "MODIFIED\n"
         "line 3\n"
         "$ ^A\n"
         "line 4\n"
         "$ ^A\n"
         "line 5\n"
         "DONE\n"
         "$ echo three\n"
         "three\n"
         "$")
        (mistty-test-content
         :start (save-excursion (goto-char (point-min))
                                (mistty-test-pos "$ ^A\nline 0\n"))))))

(mistty-deftest mistty-mark-scrollines-for-recovery-gradual-scrollback (:term-size '(80 . 20) :type all)
  (let ((mistty--inhibit-fake-nl-cleanup nil))
    ;; a very long line that will have to be broken up, to be
    ;; sure we count scrollines and not terminal lines
    (mistty-send-text "for i in $(seq 0 60); do echo -n '= '; done; echo")
    (mistty-send-and-wait-for-prompt)

    ;; gradual scroll, handled by mistty--cleanup-scrollback
    (dotimes (i 12)
      (mistty-send-text (format "echo line %d" i))
      (mistty-send-and-wait-for-prompt))

    ;; make sure all lines in the scrollback have been marked with
    ;; mistty-scrolline
    (goto-char (point-min))
    (let ((scrolline 0))
      (while (< (point) mistty-sync-marker)
        (should (equal scrolline (get-text-property (point) 'mistty-scrolline)))
        (should-not (text-property-not-all (point) (pos-eol) 'mistty-scrolline scrolline))
        (mistty-log
         "scrolline %s ok: >>%s<<"
         scrolline (buffer-substring-no-properties (point) (pos-eol)))
        (cl-incf scrolline)
        (forward-line 1)))))

(mistty-deftest mistty-mark-scrollines-for-recovery-quick-scrollback (:term-size '(80 . 20) :type all)
  (let ((mistty--inhibit-fake-nl-cleanup nil))
    ;; a very long line that will have to be broken up, to be
    ;; sure we count scrollines and not terminal lines
    (mistty-send-text "for i in $(seq 0 60); do echo -n '= '; done; echo")
    (mistty-send-and-wait-for-prompt)

    ;; quick scroll, handled by catchup
    (mistty-send-text "for i in $(seq 0 25); do echo $i; done")
    (mistty-send-and-wait-for-prompt)

    ;; make sure all lines in the scrollback have been marked with
    ;; mistty-scrolline
    (goto-char (point-min))
    (let ((scrolline 0))
      (while (< (point) mistty-sync-marker)
        (should (equal scrolline (get-text-property (point) 'mistty-scrolline)))
        (should-not (text-property-not-all (point) (pos-eol) 'mistty-scrolline scrolline))
        (mistty-log
         "scrolline %s ok: >>%s<<"
         scrolline (buffer-substring-no-properties (point) (pos-eol)))
        (cl-incf scrolline)
        (forward-line 1)))))

(defconst mistty-test-clear-before-prompt "
function prompt {
    i='-'
    clear=\"\"
    while [[ \"$c\" != $'\\n' ]]; do
        if [[ \"$c\" = $'\\x7f' || \"$c\" = $'\\x08' ]]; then
          input=\"${input:0:-1}\"
        else
          input=\"$input$c\"
        fi
        printf \"${clear}====\\n==== $i\\n\\033]133;A\\007Prompt: \\033]133;B\\007$input\"
        read -s -N 1 c
        clear=\"\\033]133;D\\007\\r\\e[2A\\e[J\"
        i=$i'-'
    done
    printf \"${clear}Got: $input\\n\"
}")

(mistty-deftest mistty-test-recovery-clear-before-prompt/alacritty
                (:shell ((bash mistty-test-clear-before-prompt)) :type alacritty)
  (mistty-send-text "prompt")
  (mistty-send-command)
  (mistty-wait-for-output :str "Prompt: ")

  ;; The sync marker is at the beginning of the prompt (but this is
  ;; wrong, because text changes above the prompt).
  (should (equal "$ prompt\n====\n==== -\n<>Prompt:"
                 (mistty-test-content :show mistty-sync-marker)))

  (mistty-send-text "bar")

  ;; The sync marker was moved temporarily before the line that
  ;; changes, below the line that doesn't, then the prompt was
  ;; re-opened.
  (should (equal "$ prompt\n====\n==== ----\n<>Prompt: bar"
                 (mistty-test-content :show mistty-sync-marker)))
  (mistty-send-command)

  ;; Even that sync marker was wrong, as ==== was replaced by Got:
  ;; bar, but that's ok.
  (mistty-wait-for-output :str "Got: bar\n$ ")
  (let ((content (mistty-test-content :show mistty-sync-marker)))
    ;; TODO: fix test unstability. Either of these possibilities are
    ;; reasonable, but the code should always pick the same one.
    (should (or (equal "$ prompt\n<>Got: bar\n$" content)
                (equal "$ prompt\nGot: bar\n<>$" content)))))


(mistty-deftest mistty-test-recovery-clear-before-prompt/eterm
                (:shell ((bash mistty-test-clear-before-prompt)) :type eterm)
  (mistty-send-text "prompt")
  (mistty-send-command)
  (mistty-wait-for-output :str "Prompt: ")

  ;; The sync marker is at the beginning of the prompt (but this is
  ;; wrong, because text changes above the prompt).
  (should (equal "$ prompt\n====\n==== -\n<>Prompt:"
                 (mistty-test-content :show mistty-sync-marker)))

  (mistty-send-text "bar")

  ;; The sync marker was moved before the line that
  ;; changes, below the line that doesn't.
  (should (equal "$ prompt\n====\n<>==== ----\nPrompt: bar"
                 (mistty-test-content :show mistty-sync-marker)))
  (mistty-send-command)

  ;; Even that sync marker was wrong, as ==== was replaced by Got:
  ;; bar, but that's ok.
  (mistty-wait-for-output :str "Got: bar\n$ ")
  (let ((content (mistty-test-content :show mistty-sync-marker)))
    ;; TODO: fix test unstability. Either of these possibilities are
    ;; reasonable, but the code should always pick the same one.
    (should (or (equal "$ prompt\n<>Got: bar\n$" content)
                (equal "$ prompt\nGot: bar\n<>$" content)))))

(mistty-deftest mistty-test-recovery-clear-before-prompt-removed-buffer-start/eterm
    (:shell ((bash mistty-test-clear-before-prompt)) :type eterm)
  (mistty-send-text "echo one")
  (mistty-send-and-wait-for-prompt)

  (mistty-send-text "echo two")
  (mistty-send-and-wait-for-prompt)

  (delete-region (mistty-test-pos "$ echo one")
                 (mistty-test-pos-after "\none\n"))

  (mistty-send-text "prompt")
  (mistty-send-command)
  (mistty-wait-for-output :str "Prompt: ")
  (mistty--realize-possible-prompt
   (mistty--detect-possible-prompt))
  (mistty-send-text "bar")

  ;; The deleted prompt reappeared; this is an artifact of how
  ;; recovery works on eterm.
  (should (equal "$ echo one\none\n$ echo two\ntwo\n$ prompt\n====\n==== ----\nPrompt: bar"
                 (mistty-test-content))))

(mistty-deftest mistty-test-recovery-clear-before-prompt-removed-buffer-start/alacritty
    (:shell ((bash mistty-test-clear-before-prompt)) :type alacritty)
  (mistty-send-text "echo one")
  (mistty-send-and-wait-for-prompt)

  (mistty-send-text "echo two")
  (mistty-send-and-wait-for-prompt)

  (delete-region (mistty-test-pos "$ echo one")
                 (mistty-test-pos-after "\none\n"))

  (mistty-send-text "prompt")
  (mistty-send-command)
  (mistty-wait-for-output :str "Prompt: ")
  (mistty--realize-possible-prompt
   (mistty--detect-possible-prompt))
  (mistty-send-text "bar")

  (should (equal "$ echo two\ntwo\n$ prompt\n====\n==== ----\nPrompt: bar"
                 (mistty-test-content))))

(mistty-deftest mistty-test-recovery-clear-before-prompt-removed-before-prompt/eterm
    (:shell ((bash mistty-test-clear-before-prompt)) :type eterm)
  (dotimes (i 20)
    (mistty-send-text (format "echo %d" i))
    (mistty-send-and-wait-for-prompt))

  (mistty-send-text "echo deleteme")
  (mistty-send-and-wait-for-prompt)

  (delete-region (mistty-test-pos "$ echo deleteme")
                 (mistty-test-pos-after "\ndeleteme"))

  (mistty-send-text "prompt")
  (mistty-send-command)
  (mistty-wait-for-output :str "Prompt: ")
  (mistty--realize-possible-prompt
   (mistty--detect-possible-prompt))
  (mistty-send-text "bar")

  ;; The deleted prompt reappeared.
  (should (equal "$ echo 19\n19\n$ echo deleteme\ndeleteme\n$ prompt\n====\n==== ----\nPrompt: bar"
                 (mistty-test-content
                  :start (mistty-test-pos "$ echo 19")))))

(mistty-deftest mistty-test-recovery-clear-before-prompt-removed-before-prompt/alacritty
    (:shell ((bash mistty-test-clear-before-prompt)) :type alacritty)
  (dotimes (i 20)
    (mistty-send-text (format "echo %d" i))
    (mistty-send-and-wait-for-prompt))

  (mistty-send-text "echo deleteme")
  (mistty-send-and-wait-for-prompt)

  (delete-region (mistty-test-pos "$ echo deleteme")
                 (mistty-test-pos-after "\ndeleteme"))

  (mistty-send-text "prompt")
  (mistty-send-command)
  (mistty-wait-for-output :str "Prompt: ")
  (mistty--realize-possible-prompt
   (mistty--detect-possible-prompt))
  (mistty-send-text "bar")

  ;; The deleted prompt stays deleted.
  (should (equal "$ echo 19\n19\n\n$ prompt\n====\n==== ----\nPrompt: bar"
                 (mistty-test-content
                  :start (mistty-test-pos "$ echo 19")))))

(mistty-deftest
    mistty-test-recovery-clear-before-prompt-removed-almost-everything-before-prompt/eterm
    (:shell ((bash mistty-test-clear-before-prompt)) :type eterm)
  (mistty-send-text "echo keep me")
  (mistty-send-and-wait-for-prompt)

  (dotimes (i 20)
    (mistty-send-text (format "echo %d" i))
    (mistty-send-and-wait-for-prompt))

  (delete-region (mistty-test-pos "$ echo 1")
                 (mistty-test-pos-after "\n19"))

  (mistty-send-text "prompt")
  (mistty-send-command)
  (mistty-wait-for-output :str "Prompt: ")
  (mistty--realize-possible-prompt
   (mistty--detect-possible-prompt))
  (mistty-send-text "bar")

  ;; Some of the deleted prompts reappeared, because a change before
  ;; Prompt: was detected; the recovery goes a little too far.
  (should (equal "$ echo 19\n19\n$ prompt\n====\n==== ----\nPrompt: bar"
                 (mistty-test-content
                  :start (mistty-test-pos "$ echo 19")))))

(mistty-deftest
    mistty-test-recovery-clear-before-prompt-removed-almost-everything-before-prompt/alacritty
    (:shell ((bash mistty-test-clear-before-prompt)) :type alacritty)
  (mistty-send-text "echo keep me")
  (mistty-send-and-wait-for-prompt)

  (dotimes (i 20)
    (mistty-send-text (format "echo %d" i))
    (mistty-send-and-wait-for-prompt))

  (delete-region (mistty-test-pos "$ echo 1")
                 (mistty-test-pos-after "\n19"))

  (mistty-send-text "prompt")
  (mistty-send-command)
  (mistty-wait-for-output :str "Prompt: ")
  (mistty--realize-possible-prompt
   (mistty--detect-possible-prompt))
  (mistty-send-text "bar")

  ;; The deleted prompts stay deleted.
  (should (equal "$ echo keep me\nkeep me\n$ echo 0\n0\n\n$ prompt\n====\n==== ----\nPrompt: bar"
                 (mistty-test-content))))

(mistty-deftest mistty-issue47 (:type all :shell ((bash "
function prompt {
    printf \"====\nPrompt: \"
    while [[ \"$c\" != $'\n' ]]; do
        if [[ \"$c\" = $'\x7f' || \"$c\" = $'\x08' ]]; then
          input=\"${input:0:-1}\"
        else
          input=\"$input$c\"
        fi
        printf \"\\e[0K\\e[1K\\r\\e[1A\\e[0K\\e[1K\\r====\\n\\033]133;A\\007Prompt: \\033]133;B\\007$input\"
        read -s -N 1 c
        printf '\\033]133;C\\007'
    done
    printf \"\\r\\e[0KGot: $input\n\"
}")))
  (mistty-send-text "prompt")
  (mistty-send-command)
  (mistty-wait-for-output :str "Prompt:")
  ;; The detected prompt has a line before it, ====, that's constantly
  ;; erased and re-created. That shouldn't cause resets.
  (should (equal "$ prompt\n====\n<>Prompt:"
                 (mistty-test-content :show mistty-sync-marker)))
  (mistty--send-string mistty-proc "f")
  (mistty-wait-for-output :str "Prompt: f")
  (should (equal "$ prompt\n====\n<>Prompt: f"
                 (mistty-test-content :show mistty-sync-marker)))
  (mistty--send-string mistty-proc "o")
  (mistty-wait-for-output :str "Prompt: fo")
  (should (equal "$ prompt\n====\n<>Prompt: fo"
                 (mistty-test-content :show mistty-sync-marker)))
  (mistty--send-string mistty-proc "o")
  (mistty-wait-for-output :str "Prompt: foo")
  (should (equal "$ prompt\n====\n<>Prompt: foo"
                 (mistty-test-content :show mistty-sync-marker)))
  (mistty--send-string mistty-proc "bar")
  (mistty-wait-for-output :str "bar")
  (should (equal "$ prompt\n====\n<>Prompt: foobar"
                 (mistty-test-content :show mistty-sync-marker)))
  (mistty--send-string mistty-proc (mistty--repeat-string 3 "\C-?"))
  (mistty-wait-for-output :str "foo" :cursor-at-end t)
  (should (equal "$ prompt\n====\n<>Prompt: foo"
                 (mistty-test-content :show mistty-sync-marker)))
  (mistty-send-command)
  (mistty-wait-for-output :regexp "foo *\n\\$ ")
  (should (equal "$ prompt\n====\nGot: foo\n$"
                 (mistty-test-content))))

;; https://github.com/szermatt/mistty/issues/27
(mistty-deftest mistty-test-bash-reverse-i-search-and-nl
    (:shell bash :selected t :turtles t :type all)
  ;; This is a turtles test, because the problem only appears when you
  ;; take invisibility into account.
  (mistty-send-text "(sleep 0.0 && echo hi)")
  (mistty-send-and-wait-for-prompt)

  (mistty--send-string mistty-proc "\C-rec\n")
  (mistty-send-and-wait-for-prompt)

  (turtles-with-grab-buffer (:win (selected-window))
    (should (equal (concat "$ (sleep 0.0 && echo hi)\n"
                           "hi\n"
                           "$ (sleep 0.0 && echo hi)\n"
                           "hi\n"
                           "$")
                   (buffer-string)))))

(mistty-deftest mistty-test-ipython (:shell ipython :type all :slow t)
  (mistty-send-text "print('hello')")
  (should (equal "hello" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-ipython-detect-continue-prompt (:shell ipython :type all :slow t)
  (mistty--send-string mistty-proc "for i in (1, 2, 3):\nif i > 2:\nprint(i)")
  (mistty-wait-for-output :test (lambda () (save-excursion
                                             (goto-char (point-min))
                                             (and (search-forward "...:" nil 'noerror)
                                                  (search-forward "...:" nil 'noerror)))))

  (should (equal (concat "In [1]: for i in (1, 2, 3):\n"
                         "[   ...: ]    if i > 2:\n"
                         "[   ...: ]        print(i)")
                 (mistty-test-content
                  :start (save-excursion
                           (goto-char (point-min))
                           (search-forward "In [")
                           (match-beginning 0))
                  :show-property '(mistty-skip continue-prompt)))))

(mistty-deftest mistty-test-ipython-skip-continue-prompt (:shell ipython :selected t :type all :slow t)
  (let ((win (selected-window))
        (mistty-skip-empty-spaces t))
    (mistty--send-string mistty-proc "for i in (1, 2, 3):\nif i > 2:\nprint(i)")
    (mistty-wait-for-output :test (lambda () (save-excursion
                                               (goto-char (point-min))
                                               (and (search-forward "...:" nil 'noerror)
                                                    (search-forward "...:" nil 'noerror)))))

    (mistty-test-goto "    if i > 2")
    (mistty--cursor-skip win)
    (goto-char (1- (point)))
    (mistty--cursor-skip win)

    (should (equal
             "In [1]: for i in (1, 2, 3):<>"
             (mistty-test-content
              :show (point)
              :start (pos-bol) :end (pos-eol))))))

(mistty-deftest mistty-test-ipython-reconcile-in-another-line (:shell ipython :type all)
  (mistty--send-string mistty-proc "for i in (1, 2, 3):\nif i > 2:\nprint(i)")
  (mistty-wait-for-output :test (lambda () (save-excursion
                                             (goto-char (point-min))
                                             (and (search-forward "...:" nil 'noerror)
                                                  (search-forward "...:" nil 'noerror)))))
  (narrow-to-region (save-excursion
                      (goto-char (point-min))
                      (search-forward "In [")
                      (match-beginning 0))
                    (point-max))


  (should (equal (concat "In [1]: for i in (1, 2, 3):\n"
                         "   ...:     if i > 2:\n"
                         "   ...:         print(i)")
                 (mistty-test-content)))

  (mistty-run-command
   (goto-char (point-min))
   (search-forward "(1, 2, 3)")
   (replace-match "(10, 11)" nil t))

  (should (equal (concat "In [1]: for i in (10, 11):\n"
                         "   ...:     if i > 2:\n"
                         "   ...:         print(i)")
                 (mistty-test-content))))

(mistty-deftest mistty-test-ipython-reconcile-multiline-delete (:shell ipython :type all)
  (mistty--send-string mistty-proc "for i in (1, 2, 3):\nif i > 2:\nprint(i)")
  (mistty-wait-for-output :test (lambda () (save-excursion
                                             (goto-char (point-min))
                                             (and (search-forward "...:" nil 'noerror)
                                                  (search-forward "...:" nil 'noerror)))))
  (narrow-to-region (save-excursion
                      (goto-char (point-min))
                      (search-forward "In [")
                      (match-beginning 0))
                    (point-max))

  (should (equal (concat "In [1]: for i in (1, 2, 3):\n"
                         "   ...:     if i > 2:\n"
                         "   ...:         print(i)")
                 (mistty-test-content)))

  (mistty-run-command
   (goto-char (point-min))
   (search-forward-regexp "if i > 2\\(.\\|\n\\)*print(i)")
   (replace-match "total += i" nil t))
  (mistty-wait-for-output :str "total += i")

  (should (equal (concat "In [1]: for i in (1, 2, 3):\n"
                         "   ...:     total += i")
                 (mistty-test-content))))

(mistty-deftest mistty-test-ipython-move-cursor (:shell ipython :type all :slow t)
  (mistty--send-string mistty-proc "for i in (1, 2, 3):\nif i > 2:\nprint(i)")
  (mistty-wait-for-output :test (lambda () (save-excursion
                                             (goto-char (point-min))
                                             (and (search-forward "...:" nil 'noerror)
                                                  (search-forward "...:" nil 'noerror)))))
  (narrow-to-region (save-excursion
                      (goto-char (point-min))
                      (search-forward "In [")
                      (match-beginning 0))
                    (point-max))

  (should (equal (concat "In [1]: for i in (1, 2, 3):\n"
                         "   ...:     if i > 2:\n"
                         "   ...:         print(i)<>")
                 (mistty-test-content :show (mistty-cursor))))

  (mistty-run-command
   (goto-char (point-min))
   (mistty-test-goto "(1, 2, 3)"))

  (should (equal (concat "In [1]: for i in <>(1, 2, 3):\n"
                         "   ...:     if i > 2:\n"
                         "   ...:         print(i)")
                 (mistty-test-content :show (mistty-cursor))))

  (mistty-run-command
   (goto-char (point-min))
   (mistty-test-goto "if"))

  (should (equal (concat "In [1]: for i in (1, 2, 3):\n"
                         "   ...:     <>if i > 2:\n"
                         "   ...:         print(i)")
                 (mistty-test-content :show (mistty-cursor)))))

(ert-deftest mistty-test-list-live-buffers/alacritty ()
  (let ((mistty-terminal-type 'alacritty))
    (mistty-test-list-live-buffers)))

(ert-deftest mistty-test-list-live-buffers/eterm ()
  (let ((mistty-terminal-type 'eterm))
    (mistty-test-list-live-buffers)))

(defun mistty-test-list-live-buffers ()
  (mistty-test-with-isolated-buffers
   (let ((mistty-buffer-name '("mistty")))
     (should (equal nil (mistty-list-live-buffers)))

     (mistty-test-run-in-selected-window #'mistty-create)
     (should (equal '("*mistty*")
                    (mapcar #'buffer-name (mistty-list-live-buffers))))

     (mistty-test-run-in-selected-window #'mistty-create)
     (should (equal '("*mistty*" "*mistty*<2>")
                    (mapcar #'buffer-name (mistty-list-live-buffers))))

     (mistty-test-run-in-selected-window #'mistty-create)
     (should (equal '("*mistty*" "*mistty*<2>" "*mistty*<3>")
                    (mapcar #'buffer-name (mistty-list-live-buffers))))

     (with-current-buffer (get-buffer "*mistty*<2>")
       (process-send-string mistty-proc "exit 1\n")
       (mistty-wait-for-output :str "exited abnormally with code 1"))
     (should (equal '("*mistty*" "*mistty*<3>")
                    (mapcar #'buffer-name (mistty-list-live-buffers)))))))

(ert-deftest mistty-test-mistty-command-cycle/alacritty ()
  (let ((mistty-terminal-type 'alacritty))
    (mistty-test-mistty-command-cycle)))

(ert-deftest mistty-test-mistty-command-cycle/eterm ()
  (let ((mistty-terminal-type 'eterm))
    (mistty-test-mistty-command-cycle)))

(defun mistty-test-mistty-command-cycle ()
  (mistty-test-with-isolated-buffers
   (let ((mistty-buffer-name '("mistty")))
     (get-buffer-create "not a mistty buffer")
     (dotimes (_ 4)
       (call-interactively #'mistty-create))

     (should (equal "*mistty*<4>" (buffer-name (window-buffer (selected-window)))))
     (mistty-test-run-in-selected-window #'mistty)
     (should (equal "*mistty*" (buffer-name (window-buffer (selected-window)))))
     (mistty-test-run-in-selected-window #'mistty)
     (should (equal "*mistty*<2>" (buffer-name (window-buffer (selected-window)))))
     (mistty-test-run-in-selected-window #'mistty)
     (should (equal "*mistty*<3>" (buffer-name (window-buffer (selected-window)))))
     (mistty-test-run-in-selected-window #'mistty)
     (should (equal "*mistty*<4>" (buffer-name (window-buffer (selected-window))))))))

(ert-deftest mistty-command-create-then-cycle/alacritty ()
  (let ((mistty-terminal-type 'alacritty))
    (mistty-command-create-then-cycle)))

(ert-deftest mistty-command-create-then-cycle/eterm ()
  (let ((mistty-terminal-type 'eterm))
    (mistty-command-create-then-cycle)))

(defun mistty-command-create-then-cycle ()
  (mistty-test-with-isolated-buffers
   (let ((mistty-buffer-name '("mistty"))
         (buflist (lambda ()
                    (seq-filter
                     (lambda (name)
                       ;; ignore the likes of *Async-native-log*
                       ;; *Native-compile-log*
                       (not (string-suffix-p "-log*" name 'ignore-case)))
                     (mapcar #'buffer-name (buffer-list))))))

     (should (equal nil (mistty-list-live-buffers)))

     ;; First call create a new buffer.
     (mistty-test-run-in-selected-window #'mistty)
     (should (equal "*mistty*" (buffer-name (window-buffer (selected-window)))))
     (should (mistty-live-buffer-p (window-buffer (selected-window))))
     (should (equal '("*mistty*") (funcall buflist)))

     ;; Second call create another buffer.
     (mistty-test-run-in-selected-window #'mistty)
     (should (equal "*mistty*<2>" (buffer-name (window-buffer (selected-window)))))
     (should (mistty-live-buffer-p (window-buffer (selected-window))))
     (should (equal '("*mistty*<2>" "*mistty*") (funcall buflist)))

     ;; Third and 4th call cycle through the two buffers.
     (mistty-test-run-in-selected-window #'mistty)
     (should (equal "*mistty*" (buffer-name (window-buffer (selected-window)))))
     (should (equal '("*mistty*" "*mistty*<2>") (funcall buflist)))

     (mistty-test-run-in-selected-window #'mistty)
     (should (equal "*mistty*<2>" (buffer-name (window-buffer (selected-window)))))
     (should (equal '("*mistty*<2>" "*mistty*") (funcall buflist))))))

(ert-deftest mistty-test-mistty-command-reuse-buffer-names/alacritty ()
  (let ((mistty-terminal-type 'alacritty))
    (mistty-test-mistty-command-reuse-buffer-names)))

(ert-deftest mistty-test-mistty-command-reuse-buffer-names/eterm ()
  (let ((mistty-terminal-type 'eterm))
    (mistty-test-mistty-command-reuse-buffer-names)))

(defun mistty-test-mistty-command-reuse-buffer-names ()
  (mistty-test-with-isolated-buffers
   (let ((mistty-buffer-name '("mistty"))
         (mistty-force-reuse-buffer-name t))

     (mistty-test-run-in-selected-window #'mistty)
     (should (equal "*mistty*" (buffer-name (window-buffer (selected-window)))))

     (mistty-test-run-in-selected-window #'mistty)
     (should (equal "*mistty*<2>" (buffer-name (window-buffer (selected-window)))))

     ;; Kill process *mistty*
     (with-current-buffer (get-buffer "*mistty*")
       (process-send-string mistty-proc "exit 1\n")
       (mistty-wait-for-output :str "exited abnormally with code 1"))
     (should-not (mistty-live-buffer-p (get-buffer "*mistty*")))

     ;; This should reuse the name *mistty*
     (mistty-test-run-in-selected-window #'mistty)
     (should (equal "*mistty*" (buffer-name (window-buffer (selected-window)))))
     (should (mistty-live-buffer-p (get-buffer "*mistty*")))

     ;; There shouldn't ever be a "*mistty*<3>"
     (should-not (get-buffer "*mistty*<3>")))))

(ert-deftest mistty-test-mistty-command-dont-reuse-buffer-names/alacritty ()
  (let ((mistty-terminal-type 'alacritty))
    (mistty-test-mistty-command-dont-reuse-buffer-names)))

(ert-deftest mistty-test-mistty-command-dont-reuse-buffer-names/eterm ()
  (let ((mistty-terminal-type 'eterm))
    (mistty-test-mistty-command-dont-reuse-buffer-names)))

(defun mistty-test-mistty-command-dont-reuse-buffer-names ()
  (mistty-test-with-isolated-buffers
   (let ((mistty-buffer-name '("mistty"))
         (mistty-force-reuse-buffer-name nil))
     (should (equal nil (mistty-list-live-buffers)))

     (mistty-test-run-in-selected-window #'mistty)
     (should (equal "*mistty*" (buffer-name (window-buffer (selected-window)))))

     (mistty-test-run-in-selected-window #'mistty)
     (should (equal "*mistty*<2>" (buffer-name (window-buffer (selected-window)))))

     ;; Kill buffer *mistty*
     (with-current-buffer (get-buffer "*mistty*")
       (process-send-string mistty-proc "exit 1\n")
       (mistty-wait-for-output :str "exited abnormally with code 1"))
     (should-not (mistty-live-buffer-p (get-buffer "*mistty*")))

     ;; This should NOT reuse the name *mistty*
     (mistty-test-run-in-selected-window #'mistty)
     (should (equal "*mistty*<3>" (buffer-name (window-buffer (selected-window)))))
     (should-not (mistty-live-buffer-p (get-buffer "*mistty*")))
     (should (mistty-live-buffer-p (get-buffer "*mistty*<3>"))))))


(mistty-deftest mistty-test-zsh-no-nl-before-prompt
    (:shell zsh :selected t :type all)
  (mistty-send-text "echo ok")
  (should (equal "ok" (mistty-send-and-capture-command-output)))
  (mistty-send-text "echo -n ok")
  (should (equal "ok%" (mistty-send-and-capture-command-output)))

  (should (equal
           "$ echo ok\nok\n$ echo -n ok\nok%\n$"
           (mistty-test-content))))

(mistty-deftest mistty-test-fish-no-nl-before-prompt-1
    (:shell fish :selected t :type all)
  (mistty-send-text "echo ok")
  (should (equal "ok" (mistty-send-and-capture-command-output)))
  (mistty-send-text "echo -n ok")
  (should (equal "ok⏎" (mistty-send-and-capture-command-output)))

  (should (equal "$ echo ok\nok\n$ echo -n ok\nok⏎\n$" (mistty-test-content))))

(mistty-deftest mistty-test-bash-no-nl-before-prompt
    (:shell bash :selected t :type all)
  (mistty-send-text "echo ok")
  (should (equal "ok" (mistty-send-and-capture-command-output)))
  (mistty-send-text "echo -n ok")
  (mistty-send-command)
  (mistty-wait-for-output :str "ok$")

  (should (equal
           "$ echo ok\nok\n$ echo -n ok\nok$"
           (mistty-test-content)))

  ;; The prompt doesn't start at a NL. It should have been detected
  ;; nevertheless, so replay works.
  (mistty-run-command
   (insert "echo foobar"))
  (should (equal "foobar" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-detect-zsh-multiline-prompt-start (:shell ((zsh mistty-test-zsh-fancy-prompt)) :type all)
  (mistty-send-text "echo hello")
  (mistty-send-and-wait-for-prompt)

  (should
   (equal
    (concat "left...............................right\n"
            "$")
    (mistty-test-content :start mistty-sync-marker)))

  ;; The prompt is functional
  (mistty-run-command
   (insert "echo world"))

  (should
   (equal
    (concat "left...............................right\n"
            "$ echo world")
    (mistty-test-content :start mistty-sync-marker)))
  )

(mistty-deftest mistty-test-zsh-multiline-prompt-sp
    (:shell ((zsh mistty-test-zsh-fancy-prompt)) :type all)
  (mistty-send-text "echo -n hello")
  (mistty-send-and-wait-for-prompt)

  (should
   (equal
    (concat "left...............................right\n"
            "$ echo -n hello\n"
            "hello%\n"
            "<>left...............................right\n"
            "$")
    (mistty-test-content :show mistty-sync-marker))))

(mistty-deftest mistty-test-zsh-multiline-prompt-empty (:shell ((zsh mistty-test-zsh-fancy-prompt)) :type all)
  (mistty-send-and-wait-for-prompt)

  (should
   (equal
    (concat "left...............................right\n"
            "$\n"
            "<>left...............................right\n"
            "$")
    (mistty-test-content :show mistty-sync-marker))))

(mistty-deftest mistty-test-zsh-multiline-prompt-sp-no-eol-mark
    (:shell ((zsh mistty-test-zsh-fancy-prompt)) :type all)
  (mistty-send-text "PROMPT_EOL_MARK=''")
  (mistty-send-and-wait-for-prompt)

  (let ((start (copy-marker (pos-bol 0))))
    (mistty-send-text "echo -n hello")
    (mistty-send-and-wait-for-prompt)

    (should
     (equal
      (concat "left...............................right\n"
              "$ echo -n hello\n"
              "hello\n"
              "<>left...............................right\n"
              "$")
      (mistty-test-content :start start :show mistty-sync-marker)))))

(mistty-deftest mistty-test-zsh-multiline-initial-prompt (:shell ((zsh mistty-test-zsh-fancy-prompt)) :type all)
  (mistty-run-command
   (insert "echo hello"))
  (should
   (equal
    (concat "left...............................right\n"
            "$ echo hello")
    ;; The sync marker must be at the very beginning, even though
    ;; there was no prompt_sp.
    (mistty-test-content :start mistty-sync-marker))))

(mistty-deftest mistty-test-zsh-reset-prompt
    (:type all :shell ((zsh "precmd() { \n"
                             " print \"left...............................right\"\n"
                             " }\n"
                             "setopt PROMPT_SUBST\n"
                             "c=1\n"
                             "PROMPT='$c-\\$ '\n"
                             "TRAPALRM() { c=$(($c+1)); zle reset-prompt; }\n"
                             "TMOUT=1")) :slow t)
  ;; Anything above 1 is good. Usually, it's 2, but we don't want to
  ;; be too strict in case an update is missed.
  (mistty-wait-for-output :regexp "[2-9]-")

  (let* ((content (buffer-substring mistty-sync-marker (point-max)))
         (input-id (get-text-property 0 'mistty-input-id content)))
    ;; The sync marker must be at the beginning of the prompt, even
    ;; though the prompt (but not the line before) was refreshed.
    (should
     (string-match
      (concat "left...............................right *\n"
              "[2-9]-\\$ \n")
      content))

    (should (equal (point-min) (marker-position mistty-sync-marker)))

    ;; Everything should have the same input id.
    (should-not (text-property-not-all 0 (length content) 'mistty-input-id input-id content))))

(mistty-deftest mistty-test-newline ( :type all)
  (mistty-send-text "echo '")
  (mistty-newline)
  (mistty-send-text "foo")
  (mistty-newline 2)
  (mistty-send-text "bar'")
  (should
   (equal "\nfoo\n\nbar"
          (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-newline-at-point ( :type all)
  (mistty-run-command
   (mistty-send-text "echo 'foo bar'"))
  (mistty-run-command
   (mistty-test-goto "bar"))
  (mistty-run-command
   (mistty-newline))
  (mistty-wait-for-output :str "\nbar'")
  (should
   (equal "foo\nbar"
          (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-right-prompt-kill-multiple-lines
    (:type all :shell ((fish mistty-test-fish-right-prompt)
                             (zsh mistty-test-zsh-right-prompt)))

    (mistty--send-string mistty-proc
                         (mistty--maybe-bracketed-str "echo foo\necho bar"))

    ;; It might take some time for the shell to fully refresh
    ;; everything and put the right prompt where it belongs, so wait
    ;; for that not just for foo or bar.
    (mistty-wait-for-output :regexp " echo foo.*right *\n *echo bar" :cursor-at-end t)

    (mistty-run-command
     (mistty-test-goto "echo foo"))
    (mistty-wait-for-output :str "$ " :cursor-at-end t)

    (mistty-run-command
     (kill-line))
    (mistty-wait-for-output
     :test (lambda ()
             (string-match "^\\$ <> *< right\n *echo bar"
                           (mistty-test-content :show (point)))))

    (should (string-match "^\\$ <> *< right\n *echo bar"
                          (mistty-test-content :show (point)))))

(mistty-deftest mistty-test-hide-right-prompt-while-editing
    (:type all
           :shell ((fish mistty-test-fish-right-prompt)
                   (zsh mistty-test-zsh-right-prompt)))
  (should-not (invisible-p (mistty-test-pos "< right")))

  (mistty-run-command
   (insert "echo hello")
   ;; The right prompt should be invisible while editing
   (should (invisible-p (mistty-test-pos "< right")))
   (should-not (invisible-p (mistty-test-pos "echo hello"))))

  ;; The right prompt should be shown again, after a refresh
  (mistty-wait-for-output :str "echo hello" :cursor-at-end t)
  (should-not (invisible-p (mistty-test-pos "< right"))))

(mistty-deftest mistty-test-hide-right-prompt-while-editing-multiline
    (:type all :shell ((fish mistty-test-fish-right-prompt)
                       (zsh mistty-test-zsh-right-prompt)))
  (mistty--send-string mistty-proc
                       (mistty--maybe-bracketed-str "echo foo\necho bar"))
  (mistty-wait-for-output :regexp " echo foo.*right *\n *echo bar" :cursor-at-end t)

  (mistty-run-command
   (insert " baz")
   (should (invisible-p (mistty-test-pos "< right"))))
  (mistty-wait-for-output :regexp " echo foo.*right *\n *echo bar baz" :cursor-at-end t)
  (should-not (invisible-p (mistty-test-pos "< right")))

  (mistty-run-command
   (delete-char -4)
   (should (invisible-p (mistty-test-pos "< right"))))
  (mistty-wait-for-output :regexp " echo foo.*right *\n *echo bar" :cursor-at-end t)
  (should-not (invisible-p (mistty-test-pos "< right"))))

(mistty-deftest mistty-test-accept-process-output ( :type all)
  (mistty-send-text "yes")
  (mistty-send-command)

  ;; Yes sends output continuously. As the process filter calls
  ;; accept-process-output, yes could easily freeze Emacs if the
  ;; time limit doesn't work, so this test would never return.

  ;; Wait for some output, but without calling
  ;; mistty-wait-for-output, as it waits for output to stop, and
  ;; with yes, it never will.
  (while (save-excursion
           (goto-char (point-min))
           (not (search-forward-regexp "^y" nil 'noerror)))
    (accept-process-output nil 0.1 nil))

  ;; Stop yes
  (mistty-send-key 1 "\C-c")

  ;; Wait for the next prompt
  (mistty-wait-for-output :start (point-min) :regexp "^\\$ *$"))

(mistty-deftest mistty-test-self-insert-command ( :type all)
  (cl-loop for key across "echo \"hello, world\""
           do (mistty-run-command
               (self-insert-command 1 key)))
  (should (equal "hello, world"
                 (mistty-send-and-capture-command-output))))

(ert-deftest mistty-disable-jit-lock-mode-in-term-buf/eterm ()
  (let ((was-enabled global-goto-address-mode))
    (unwind-protect
        (progn
          ;; Turning on global-goto-address-mode force jit-lock-mode
          ;; on all buffers, even the hidden ones.
          (global-goto-address-mode)
          (mistty-with-test-buffer (:type eterm)
            (let ((proc mistty-proc)
                  (workbuf (current-buffer))
                  (termbuf (process-buffer mistty-proc)))
              (with-current-buffer termbuf
                (should-not jit-lock-mode))
              (mistty-send-text "echo OK | less")
              (mistty-send-command)
              (mistty-wait-for-output
               :proc proc
               :test
               (lambda ()
                 (buffer-local-value 'mistty-fullscreen workbuf)))
              (with-current-buffer termbuf
                (should-not jit-lock-mode))
              (mistty-send-and-wait-for-prompt
               :start mistty-sync-marker
               :send (lambda () (process-send-string proc "q"))
               :proc proc)
              (with-current-buffer termbuf
                (should-not jit-lock-mode)))))
      (unless was-enabled
        (global-goto-address-mode -1)))))

(defun mistty--cursor-scrolline ()
  "Return the scrolline position of the cursor."
  (mistty--scrolline-at (mistty-cursor)))

(mistty-deftest mistty-test-scrolline-after-scrolling/eterm
    (:term-size '(79 . 22) :type eterm :turtles t)
  (mistty-test-scrolline-after-scrolling (process-buffer mistty-proc)))

(mistty-deftest mistty-test-scrolline-after-scrolling/alacritty
    (:term-size '(79 . 22) :type alacritty :turtles t)
  (mistty-test-scrolline-after-scrolling nil))

(defun mistty-test-scrolline-after-scrolling (term-buffer)
  (save-restriction
    (let (one two)
      (mistty--send-string
       mistty-proc
       (concat "n=1; r=n; while [[ $r != q ]]; do"
               " for i in $(seq $n $((n+9))); do"
               "  echo line $i;"
               " done;"
               "n=$((n+10));"
               "read r;"
               "done"))
      (mistty-wait-for-output :str "read r;done")
      (mistty--send-string mistty-proc "\n")

      (mistty-wait-for-output :str "line 10")
      (mistty-send-text "one")
      (setq one (mistty--cursor-scrolline))

      ;; scrolline one is valid on both buffers
      (should (equal "one" (mistty-test-line-at-scrolline one)))
      (when term-buffer
        (should (equal "one" (with-current-buffer term-buffer
                               (mistty-test-line-at-scrolline one)))))

      (mistty--send-string mistty-proc "\n")
      (mistty-wait-for-output :str "line 20")

      (should (equal "one" (mistty-test-line-at-scrolline one)))
      (when term-buffer
        (should (equal "one" (with-current-buffer term-buffer
                               (mistty-test-line-at-scrolline one)))))

      (mistty-send-text "two")
      (setq two (mistty--cursor-scrolline))

      (should (equal "two" (mistty-test-line-at-scrolline two)))
      (when term-buffer
        (with-current-buffer term-buffer
          (should (equal "two" (mistty-test-line-at-scrolline two)))))
      (mistty--send-string mistty-proc "\n")
      (mistty-wait-for-output :str "line 30")

      ;; both are still valid, even though one is outside the screen,
      ;; at this point; it's still below the sync mark
      (let ((screen-start (mistty--term-scrolline-at-screen-top
                           mistty--term)))
        (should (< one screen-start))
        (should (> two screen-start)))

      (should (equal "two" (mistty-test-line-at-scrolline two)))
      (when term-buffer
        (with-current-buffer term-buffer
          (should (equal "two" (mistty-test-line-at-scrolline two)))))

      (mistty-send-and-wait-for-prompt
       :send (lambda ()
               (mistty--send-string mistty-proc "q\n")))

      ;; Both are now invalid, as they're below the sync mark
      (should (> mistty-sync-marker (mistty--find-scrolline one)))
      (should (> mistty-sync-marker (mistty--find-scrolline two))))))

(mistty-deftest mistty-test-scrolline-after-scrolling-long-lines
    (:term-size '(79 . 23) :type eterm :turtles t)
  (save-restriction
    (let (one)
      ;; Each line counts double, as it is split by term.
      (mistty--send-string
       mistty-proc
       (concat "n=1; r=n; while [[ $r != q ]]; do"
               " for i in $(seq $n $((n+4))); do"
               "  echo -n line $i:;"
               "  for j in $(seq 1 30); do echo -n ' foo'; done;"
               "  echo $i.;"
               " done;"
               "n=$((n+5));"
               "read r;"
               "done"))
      (mistty-wait-for-output :str ";done")
      (mistty--send-string mistty-proc "\n")
      (mistty-wait-for-output :str "foo5.")
      (mistty-send-text "one")
      (setq one (mistty--cursor-scrolline))

      ;; scrolline one is valid on both buffers
      (should (equal "one" (mistty-test-line-at-scrolline one)))
      (with-current-buffer (process-buffer mistty-proc)
        (should (equal "one" (mistty-test-line-at-scrolline one))))

      (mistty--send-string mistty-proc "\n")
      (mistty-wait-for-output :str "foo10.")

      ;; after scrolling, scrollines are still valid on both buffers
      (should (equal "one" (mistty-test-line-at-scrolline one)))
      (with-current-buffer (process-buffer mistty-proc)
        (should (equal "one" (mistty-test-line-at-scrolline one))))

      (mistty--send-string mistty-proc "\n")
      (mistty-wait-for-output :str "foo15.")

      (should (equal "one" (mistty-test-line-at-scrolline one)))
      (with-current-buffer (process-buffer mistty-proc)
        (should (equal "one" (mistty-test-line-at-scrolline one))))
      (mistty-send-and-wait-for-prompt
       :send (lambda ()
               (mistty--send-string mistty-proc "q\n"))))))

(mistty-deftest mistty-osc133-zsh-prompt
    (:type all :shell ((zsh mistty-test-zsh-osc133)))
  (mistty-send-text "echo foo")
  (mistty-send-and-wait-for-prompt)

  (mistty-run-command
   (insert "echo bar"))
  (mistty-send-and-wait-for-prompt)

  ;; The prompt (and the sync marker) include the prompt header
  (should (equal "$ <>" (mistty-test-content
                                :start mistty-sync-marker
                                :show (mistty-cursor))))

  (mistty-send-text "baa")

  ;; Prompts were detected correctly, including the prompt header
  (should (equal
           (concat
            "$ <>echo foo\n"
            "foo\n"
            "$ <1>echo bar\n"
            "bar\n"
            "$ <2>baa")
           (mistty-test-content
            :show (mistty-test-all-inputs)))))

(mistty-deftest mistty-osc133-zsh-multiline-prompt
    (:type all :shell ((zsh mistty-test-zsh-osc133
                            mistty-test-zsh-osc133-multiline-prompt)))
  ;; Normally, multiline prompt detection under zsh rely on prompt-sp
  ;; and prompt-cr. This isn't necessary with OSC133.

  (mistty-send-text "echo foo")
  (mistty-send-and-wait-for-prompt)

  (mistty-run-command
   (insert "echo bar"))
  (mistty-send-and-wait-for-prompt)

  ;; The prompt (and the sync marker) include the prompt header
  (should (equal "<--->\n$ <>" (mistty-test-content
                                :start mistty-sync-marker
                                :show (mistty-cursor))))

  (mistty-send-text "baa")

  ;; Prompts were detected correctly, including the prompt header
  (should (equal
           (concat
            "<--->\n"
            "$ <>echo foo\n"
            "foo\n"
            "<--->\n"
            "$ <1>echo bar\n"
            "bar\n"
            "<--->\n"
            "$ <2>baa")
           (mistty-test-content
            :show (mistty-test-all-inputs)))))

(mistty-deftest mistty-osc133-zsh-multiline-prompt-no-bracketed-paste
    (:type all :shell ((zsh mistty-test-zsh-osc133
                             mistty-test-zsh-osc133-multiline-prompt
                             "unset zle_bracketed_paste\n")))
  ;; Even bracketed-paste isn't necessary with osc133.

    (mistty-run-command
     (insert "echo foo"))
    (mistty-send-and-wait-for-prompt)

    ;; The prompt (and the sync marker) include the prompt header
    (should (equal "<--->\n$ <>" (mistty-test-content
                                  :start mistty-sync-marker
                                  :show (mistty-cursor))))

    (mistty-run-command
     (insert "echo bar"))

    ;; Prompts were detected correctly, including the prompt header
    (should (equal
             (concat
              "<--->\n"
              "$ <>echo foo\n"
              "foo\n"
              "<--->\n"
              "$ <1>echo bar")
             (mistty-test-content
              :show (mistty-test-all-inputs)))))

(mistty-deftest mistty-osc133-zsh-right-prompt-no-bracketed-paste
    (:type all :shell ((zsh mistty-test-zsh-osc133
                             mistty-test-zsh-right-prompt
                             "\nunset zle_bracketed_paste\n")))
  (mistty-run-command
   (insert "echo foo"))

  (mistty-send-and-wait-for-prompt)

  (mistty-run-command
   (insert "echo bar"))

  (should (equal
           (concat
            "$ <>echo foo                                                             < right\n"
            "foo\n"
            "$ <1>echo bar                                                             < right")
           (mistty-test-content
            :show (mistty-test-all-inputs)))))

(mistty-deftest mistty-osc133-zsh-right-prompt-mark
    (:type alacritty
     :shell ((zsh mistty-test-zsh-osc133
                  "ZLE_RPROMPT_INDENT=5\n"
                  "RPS1=$'%{\e]133;P;k=r\a%}< right'\n")))
  ;; ZLE_RPROMPT_INDENT=5 places the right prompt far enough from the
  ;; right edge that heuristic detection does not trigger, ensuring
  ;; OSC 133 P is what marks it.
  (mistty-send-text "echo foo")
  (should (string-match "^\\$ echo foo\\[ +< right\\]$"
                        (mistty-test-content
                         :show-property '(mistty-skip right-prompt)))))

(mistty-deftest mistty-osc133-zsh-continue-prompt
    (:type all
     :shell ((zsh mistty-test-zsh-osc133
                  "PS1=$'$ %{\e]133;B\a%}'\n"
                  "PS2=$'%{\e]133;A;k=s\a%}> %{\e]133;B\a%}'\n")))
  (mistty-send-text "for i in a b; do")
  (mistty-send-command)
  (mistty-wait-for-output :str "> " :cursor-at-end t)

  (mistty-send-text "echo $i")
  (mistty-send-command)
  (mistty-wait-for-output :str "echo $i\n> " :cursor-at-end t)

  (should (equal
           (concat "$ for i in a b; do\n"
                   "[> ]echo $i\n"
                   "[> ]")
           (mistty-test-content
            :show-property '(mistty-skip continue-prompt)))))

(mistty-deftest mistty-osc133-nushell-prompt (:type all :shell nushell)
  (should (eq 'osc133 (mistty--prompt-source (mistty--active-prompt))))
  (mistty-send-text "echo foo")
  (beginning-of-line)
  (should (equal "[$ ]<>echo foo"
                 (mistty-test-content
                  :show (point)
                  :show-property '(field prompt))))
  (mistty-send-and-wait-for-prompt)

  (mistty-run-command
   (insert "echo bar"))
  (mistty-send-and-wait-for-prompt)

  (should (equal "$ <>" (mistty-test-content
                        :start mistty-sync-marker
                        :show (mistty-cursor))))

  (mistty-send-text "baa")
  (should (equal
           (concat
            "$ <>echo foo\n"
            "foo\n"
            "$ <1>echo bar\n"
            "bar\n"
            "$ <2>baa")
           (mistty-test-content
            :show (mistty-test-all-inputs)))))

(mistty-deftest mistty-osc133-nushell-continue-prompt (:type alacritty :shell nushell)
  (should (eq 'osc133 (mistty--prompt-source (mistty--active-prompt))))
  (mistty--send-string mistty-proc "for i in [a b] {\nprint $i\n}")
  (mistty-wait-for-output :str "::: }" :cursor-at-end t)

  (should (equal
           (concat "$ for i in [a b] {\n"
                   "[::: ]print $i\n"
                   "[::: ]}")
           (mistty-test-content
            :show-property '(mistty-skip continue-prompt)))))

(mistty-deftest mistty-osc133-nushell-right-prompt
    (:type all :shell ((nushell mistty-test-nushell-right-prompt)))
  (should (eq 'osc133 (mistty--prompt-source (mistty--active-prompt))))
  (mistty-send-text "echo foo")
  (should (string-match "^\\$ echo foo\\[ +< right\\]$"
                        (mistty-test-content
                         :show-property '(mistty-skip right-prompt))))
  (should (equal "echo foo "
                 (buffer-substring-no-properties
                  (line-beginning-position)
                  (line-end-position)))))

(mistty-deftest mistty-osc133-prompt-set-properties (:shell ((bash "PS1='$ \\033]133;B\\007'")) :type all)
  (mistty-send-text "echo foobar")
  ;; With OSC133 B, MisTTY sets text properties on the prompt that
  ;; allow (beginning-of-line) to stop before the beginning of the
  ;; user input. This only works for the main (left) prompt.
  (beginning-of-line)
  (should (equal "[$ ]<>echo foobar"
                 (mistty-test-content
                  :show (point)
                  :show-property '(field prompt))))
  (should (equal "echo foobar"
                 (buffer-substring-no-properties
                  (line-beginning-position)
                  (line-end-position)))))

(mistty-deftest mistty-osc133-fish-multiline-prompt-set-properties
    (:type all :shell ((fish "
function fish_prompt
  printf '----\n$ '
end")))

  (mistty-send-text "echo foobar")
  (beginning-of-line)
  (should (equal "----\n[$ ]<>echo foobar"
                 (mistty-test-content
                  :show (point)
                  :show-property '(field prompt))))
  (should (equal "echo foobar"
                 (buffer-substring-no-properties
                  (line-beginning-position)
                  (line-end-position)))))

(mistty-deftest mistty-osc133-right-left-prompt-field
    (:type all :shell ((fish "function fish_prompt; printf '$ \e]133;B\007'; end\n"
                                    mistty-test-fish-right-prompt)))
  ;; Fields are set on both prompts so line-beginning/end cover only
  ;; the command.
  (mistty-send-text "echo foobar")
  (should (equal "echo foobar "
                 (buffer-substring-no-properties
                  (line-beginning-position)
                  (line-end-position))))
  (mistty-send-and-wait-for-prompt)

  ;; The same thing happen when text is in the scrollback zone
  (goto-char (point-min))
  (search-forward "echo foobar")
  (should (equal "echo foobar "
                 (buffer-substring-no-properties
                  (line-beginning-position)
                  (line-end-position)))))

(defconst mistty-test-zsh-osc133-d "
setopt no_prompt_sp
setopt no_prompt_cr

osc133_no_status=''
function osc133_precmd() {
      local status_code=$?
      if [ -n \"$osc133_no_status\" ]; then
            printf '\\033]133;D\\007'
      else
            printf '\\033]133;D;%d\\007' \"$status_code\"
      fi
      printf '\\033]133;A\\007'
}
precmd_functions+=(osc133_precmd)

function osc133_preexec() {
      printf '\\033]133;C\\007'
}
preexec_functions+=(osc133_preexec)
")

(mistty-deftest mistty-osc133-command-finished-hook
    (:type all :shell ((zsh mistty-test-zsh-osc133-d)))
  (let ((called nil)
        (second-hook-called nil)
        (mistty-buf (current-buffer)))
    (add-hook 'mistty-command-finished-hook
              (lambda (status)
                (should (eq (current-buffer) mistty-buf))
                (push (list status (mistty--scrolline-at-point)) called)
                t)
              nil t)
    (add-hook 'mistty-command-finished-hook
              (lambda (status)
                (push status second-hook-called))
              nil t)

    (mistty-send-text "echo hello")
    (mistty-send-and-wait-for-prompt)
    (should (equal '((0 2)) (nreverse called)))
    (should (equal '(0) (nreverse second-hook-called)))
    (should (equal (point) (mistty-cursor)))

    (setq called nil
          second-hook-called nil)
    (mistty-send-text "(exit 42)")
    (mistty-send-and-wait-for-prompt)
    (should (equal '((42 3)) (nreverse called)))
    (should (equal '(42) (nreverse second-hook-called)))
    (should (equal (point) (mistty-cursor)))

    (setq called nil
          second-hook-called nil)
    (mistty-send-text "osc133_no_status=1")
    (mistty-send-and-wait-for-prompt)
    (should (equal '((nil 4)) (nreverse called)))
    (should (equal '(nil) (nreverse second-hook-called)))
    (should (equal (point) (mistty-cursor)))))

(when (eval-when-compile (>= emacs-major-version 30))
  (mistty-deftest mistty-osc133-notify-command-finished-disabled
      (:type all :shell ((zsh mistty-test-zsh-osc133-d)) :turtles t)
    (should (memq #'mistty-notify-command-finished mistty-command-finished-hook))
    (let ((notifications nil))
      (cl-letf (((symbol-function 'notifications-notify)
                 (lambda (&rest args)
                   (push args notifications))))
        (let ((mistty-notify-on-command-finished nil))
          (mistty-send-text "echo ignored")
          (mistty-send-and-wait-for-prompt)
          (should (equal nil notifications))))))

  (mistty-deftest mistty-osc133-notify-command-finished-details
      (:type all :shell ((zsh mistty-test-zsh-osc133-d)))
    (should (memq #'mistty-notify-command-finished mistty-command-finished-hook))
    (let ((notifications nil))
      (cl-letf (((symbol-function 'notifications-notify)
                 (lambda (&rest args)
                   (push args notifications))))
        (let ((mistty-notify-on-command-finished t))
          (mistty-send-text "echo hello")
          (mistty-send-and-wait-for-prompt)
          (should (equal 1 (length notifications)))
          (let ((notif (pop notifications)))
            (should (equal "Command finished" (plist-get notif :title)))
            (should (equal "Command 'echo hello' finished successfully"
                           (plist-get notif :body))))

          ;; tests nonzero status, truncation
          (mistty-send-text "echo 12345678901234567890; false")
          (mistty-send-and-wait-for-prompt)
          (should (equal 1 (length notifications)))
          (let ((notif (pop notifications)))
            (should (equal "Command 'echo 12345678901234…' finished with status 1"
                           (plist-get notif :body))))

          ;; tests missing status
          (mistty-send-text "osc133_no_status=1")
          (mistty-send-and-wait-for-prompt)
          (should (equal 1 (length notifications)))
          (let ((notif (pop notifications)))
            (should (equal "Command 'osc133_no_status=1' finished"
                           (plist-get notif :body))))))))

  (mistty-deftest mistty-osc133-notify-command-finished-action
      (:type all :shell ((zsh mistty-test-zsh-osc133-d)) :turtles t :selected t)
    (should (memq #'mistty-notify-command-finished mistty-command-finished-hook))
    (let ((notifications nil)
          (mistty-buf (current-buffer))
          (win (selected-window)))
      (cl-letf (((symbol-function 'notifications-notify)
                 (lambda (&rest args)
                   (push args notifications))))
        (let ((mistty-notify-on-command-finished t))
          (mistty-send-text "echo hello")
          (mistty-send-and-wait-for-prompt)
          (should (equal 1 (length notifications)))
          (let ((notif (pop notifications)))
            (should (equal '("default" "Go to buffer") (plist-get notif :actions)))
            (let ((on-action (plist-get notif :on-action)))
              (other-window 1)
              (should-not (eq mistty-buf (window-buffer (selected-window))))
              (funcall on-action 1 "other")
              (should-not (eq mistty-buf (window-buffer (selected-window))))
              (funcall on-action 1 "default")
              (should (eq mistty-buf (window-buffer (selected-window))))
              (select-window win)))))))
  
  (mistty-deftest mistty-osc133-notify-command-finished-always
      (:type all :shell ((zsh mistty-test-zsh-osc133-d)) :turtles t :selected t)
    (should (memq #'mistty-notify-command-finished mistty-command-finished-hook))
    (let ((notifications nil)
          (mistty-buf (current-buffer))
          (win (selected-window)))
      (cl-letf (((symbol-function 'notifications-notify)
                 (lambda (&rest args)
                   (push args notifications))))
        (let ((mistty-notify-on-command-finished t))
          (mistty-send-text "echo hello")
          (mistty-send-and-wait-for-prompt)
          (should (equal 1 (length notifications)))
          (setq notifications nil)

          (other-window 1)
          (redisplay t)
          (with-current-buffer mistty-buf
            (should-not (mistty-focused-p))
            (mistty-send-text "echo unfocused")
            (mistty-send-and-wait-for-prompt))
          (should (equal 1 (length notifications)))
          (setq notifications nil)
          (select-window win)
          (redisplay t)))))

  (mistty-deftest mistty-osc133-notify-command-finished-unfocused
      (:type all :shell ((zsh mistty-test-zsh-osc133-d)) :turtles t :selected t)
    (should (memq #'mistty-notify-command-finished mistty-command-finished-hook))
    (let ((notifications nil)
          (mistty-buf (current-buffer))
          (win (selected-window)))
      (cl-letf (((symbol-function 'notifications-notify)
                 (lambda (&rest args)
                   (push args notifications))))
        (let ((mistty-notify-on-command-finished 'unfocused))
          (with-current-buffer mistty-buf
            (should (mistty-focused-p))
            (mistty-send-text "echo focused")
            (mistty-send-and-wait-for-prompt))
          (should (equal nil notifications))
          (setq notifications nil)

          (other-window 1)
          (redisplay t)
          (with-current-buffer mistty-buf
            (should-not (mistty-focused-p))
            (mistty-send-text "echo unfocused")
            (mistty-send-and-wait-for-prompt))
          (should (equal 1 (length notifications)))
          (select-window win)
          (redisplay t))))))

(mistty-deftest mistty-osc133-fish-right-prompt-field
    (:type all :shell ((fish "function fish_prompt; printf '$ \e]133;B\007'; end\n"
                             mistty-test-fish-right-prompt)))
  (skip-unless (string-match "version 4"
                             (shell-command-to-string (format "%s --version" mistty-test-fish-exe))))
  (mistty-send-text "echo foo bar")
  (backward-word)
  (should (equal "echo foo <>bar"
                 (mistty-test-content :show (point)
                                      :start (line-beginning-position)
                                      :end (line-end-position)))))

(ert-deftest mistty-test-default-terminal-size/alacritty ()
  (let ((mistty-default-terminal-size '(160 . 50))
        (mistty-terminal-type 'alacritty))
    (ert-with-test-buffer ()
      (mistty-mode)
      (mistty-exec mistty-test-bash-exe)
      (should (equal 160 (mistty--term-columns mistty--term)))
      (should (equal 50 (mistty--term-lines mistty--term))))))

(ert-deftest mistty-test-default-terminal-size/eterm ()
  (let ((mistty-default-terminal-size '(160 . 50))
        (mistty-terminal-type 'eterm))
    (ert-with-test-buffer ()
      (mistty-mode)
      (mistty-exec mistty-test-bash-exe)
      (should (equal 160 (buffer-local-value
                          'term-width (process-buffer mistty-proc))))
      (should (equal 50 (buffer-local-value
                         'term-height (process-buffer mistty-proc)))))))

(mistty-deftest mistty-test-exec-called-multiple-times ( :type all)
  (let ((first-proc mistty-proc))
    (mistty-send-text "i=1")
    (mistty-send-and-wait-for-prompt)
    (mistty-send-text "echo i:$i")
    (should (equal "i:1" (mistty-send-and-capture-command-output)))

    ;; Calls mistty-exec a second time. This should stop the first
    ;; process.
    (ert-with-temp-directory tmpdir
      (mistty-test-setup-bash tmpdir nil nil)
      (mistty-send-text "echo i:$i")
      (should (equal "i:" (mistty-send-and-capture-command-output)))

      (should-not (equal first-proc mistty-proc))
      (should-not (process-live-p first-proc)))))

(mistty-deftest mistty-set-stty-erase ( :type all)
  (mistty-send-text "stty -a")
  (let ((stty (mistty-send-and-capture-command-output)))
    (should (string-match "erase = ^?" stty))))

(mistty-deftest mistty-test-zsh-from-fish (:shell fish :type all)
  (ert-with-temp-directory zdotdir
    (with-temp-file (concat zdotdir ".zshrc")
      (insert "setopt no_prompt_cr no_prompt_sp\n")
      (insert "PROMPT='%~\n$ '\n"))
    (mistty-send-text "echo foo")
    (mistty-send-and-wait-for-prompt)
    (mistty-send-text "echo bar")
    (mistty-send-and-wait-for-prompt)
    ;; By default, fish a prompt_sp separator. In this test, zsh
    ;; doesn't send any prompt_sp separator. Fish's prompt_sp should
    ;; not confuse prompt detection into thinking zsh prompt is a
    ;; multiline prompt.
    (mistty--send-string
     mistty-proc (format "ZDOTDIR=%s %s -i" zdotdir mistty-test-zsh-exe))
    (mistty-send-and-wait-for-prompt)
    (should (mistty-on-prompt-p (point)))))

(mistty-deftest mistty-test-special-prompt-fire-and-forget (:shell zsh :type all)
  (let ((mistty-special-prompt-regexps '(".*\nbck-i-search:")))
    (mistty--send-string mistty-proc "\C-r")
    (mistty-wait-for-output
     :test (lambda () mistty--special-prompt))
    (should mistty--special-prompt)

    ;; Sending <ESC> has no effect in this situation. There should
    ;; not be a timeout, however; Since we're in special-prompt mode
    ;; send-key sends everything fire-and-forget.
    (mistty-send-key 1 (kbd "\e"))
    (mistty-wait-for-output
     :test (lambda ()
             (mistty--queue-empty-p mistty--queue)))
    (should (equal "$ <>\nbck-i-search: _"
                   (mistty-test-content :show (point))))))

(mistty-deftest mistty-test-osc-10-11
    (:selected t :type all :turtles t)
  (let ((fg (face-foreground 'default))
        (bg (face-background 'default)))
    (unwind-protect
        (progn
          (set-face-foreground 'default "#00ff00")
          (set-face-background 'default "#ffff00")

          (mistty--send-string mistty-proc "read -rs -d \\\\ -p $'\\e]10;?\\e\\\\'  fg; ")
          (mistty--send-string mistty-proc "read -rs -d \\\\ -p $'\\e]11;?\\e\\\\'  bg; ")
          (mistty-send-and-wait-for-prompt)

          (mistty-send-text "echo $fg | strings")
          (should (equal "]10;rgb:0000/ffff/0000"
                         (mistty-send-and-capture-command-output)))

          (mistty-send-text "echo $bg | strings")
          (should (equal "]11;rgb:ffff/ffff/0000"
                         (mistty-send-and-capture-command-output))))
      (set-face-foreground 'default fg)
      (set-face-background 'default bg))))

(mistty-deftest mistty-test-osc-10-11-named
    (:selected t :type all :turtles t)
  (let ((fg (face-foreground 'default))
        (bg (face-background 'default)))
    (unwind-protect
        (progn
          (set-face-foreground 'default "yellow")
          (set-face-background 'default "blue")

          (mistty--send-string mistty-proc "read -rs -d \\\\ -p $'\\e]10;?\\e\\\\'  fg; ")
          (mistty--send-string mistty-proc "read -rs -d \\\\ -p $'\\e]11;?\\e\\\\'  bg; ")
          (mistty-send-and-wait-for-prompt)

          (mistty-send-text "echo $fg | strings")
          (should (equal "]10;rgb:ffff/ffff/0000"
                         (mistty-send-and-capture-command-output)))

          (mistty-send-text "echo $bg | strings")
          (should (equal "]11;rgb:0000/0000/ffff"
                         (mistty-send-and-capture-command-output))))
      (set-face-foreground 'default fg)
      (set-face-background 'default bg))))

(ert-deftest mistty-test-mark-scrollines ()
  (ert-with-test-buffer ()
    (let ((fakenl (propertize "\n" 'term-line-wrap t)))
      (insert "line1" fakenl "still line 1" fakenl "line 1 end.\n")
      (insert "line2" fakenl "line 2 end.\n")
      (insert "line3" fakenl "still line 3"))

    (mistty--mark-scrollines (point-min) 10 (point-max))

    (should (equal
             (concat "[line1\nstill line 1\nline 1 end.\n]"
                     "line2\nline 2 end.\n"
                     "line3\nstill line 3")
             (mistty-test-content :show-property '(mistty-scrolline 10))))
    (should (equal
             (concat "line1\nstill line 1\nline 1 end.\n"
                     "[line2\nline 2 end.\n]"
                     "line3\nstill line 3")
             (mistty-test-content :show-property '(mistty-scrolline 11))))
    (should (equal
             (concat "line1\nstill line 1\nline 1 end.\n"
                     "line2\nline 2 end.\n"
                     "[line3\nstill line 3]")
             (mistty-test-content :show-property '(mistty-scrolline 12))))))

(ert-deftest mistty-test-mark-scrollines-empty ()
  (ert-with-test-buffer ()
    (let ((fakenl (propertize "\n" 'term-line-wrap t)))
      (insert "line1" fakenl "still line 1\n")
      (insert "\n")
      (insert fakenl fakenl "\n")
      (insert "line3\n")
      (insert "\n"))

    (mistty--mark-scrollines (point-min) 10 (point-max))

    (should (equal
             (concat "[line1\nstill line 1\n]"
                     "\n"
                     "\n\n\n"
                     "line3\n"
                     "\n")
             (mistty-test-content :trim nil :show-property '(mistty-scrolline 10))))
    (should (equal
             (concat "line1\nstill line 1\n"
                     "[\n]"
                     "\n\n\n"
                     "line3\n"
                     "\n")
             (mistty-test-content :trim nil :show-property '(mistty-scrolline 11))))
    (should (equal
             (concat "line1\nstill line 1\n"
                     "\n"
                     "[\n\n\n]"
                     "line3\n"
                     "\n")
             (mistty-test-content :trim nil :show-property '(mistty-scrolline 12))))
    (should (equal
             (concat "line1\nstill line 1\n"
                     "\n"
                     "\n\n\n"
                     "[line3\n]"
                     "\n")
             (mistty-test-content :trim nil :show-property '(mistty-scrolline 13))))
    (should (equal
             (concat "line1\nstill line 1\n"
                     "\n"
                     "\n\n\n"
                     "line3\n"
                     "[\n]")
             (mistty-test-content :trim nil :show-property '(mistty-scrolline 14))))))

(mistty-deftest mistty-truncate-term-buffer/eterm
    (:term-size '(125 . 25) :type eterm)
  (mistty-send-text "for i in $(seq 0 55); do echo $(head -c 100 </dev/zero| tr '\\0' '-'); done")
  (mistty-send-and-wait-for-prompt)
  (ert-run-idle-timers)

  ;; there are about 30 lines above screen top on the work buffer
  (should
   (>= (mistty--count-lines
        (point-min)
        (mistty--find-scrolline
         (mistty--term-scrolline-at-screen-top mistty--term)))
       30))
  ;; but the term buffer kept only a few
  (with-current-buffer (process-buffer mistty-proc)
    (should
     (<= (mistty--count-lines (point-min) term-home-marker)
         10))))

(mistty-deftest mistty-test-osc-8 (:type all)
  (mistty--send-string
   mistty-proc "printf \"\\e]8;;http://www.example.com/\\afoob\\141r\\e]8;;\\a\\n\"\n")
  (mistty-wait-for-output :start (point-min) :str "foobar")
  (goto-char (point-min))
  (forward-line)
  (let ((button (button-at (point))))
    (should-not (null button))
    (should (eq 'ansi-osc-hyperlink (button-get button 'type)))
    (should (equal "http://www.example.com/" (button-get button 'browse-url-data)))))

(mistty-deftest mistty-test-osc-0 (:type all)
  (let ((ansi-osc-window-title nil))
    (mistty--send-string
     mistty-proc "printf \"\\e]0;new window title\\afoob\\141r\\n\"\n")
    (mistty-wait-for-output :start (point-min) :str "foobar")
    (should (equal "new window title" ansi-osc-window-title))))

(mistty-deftest mistty-test-osc-52 (:type alacritty)
  (mistty--term-update-options mistty--term :osc52 'copy-paste)
  (mistty-send-text "printf '\\e]52;c;Zm9vYmFy\\a\\157k\\n'")
  (mistty-send-command)
  (mistty-wait-for-output :str "ok")
  (should (equal "foobar" (current-kill 0)))
  
  (kill-new "barfoo")
  (mistty-send-text "printf '\\e]52;c;?\\a'; echo")
  (mistty-send-command)
  (mistty-wait-for-output :str "YmFyZm9v"))

(mistty-deftest mistty-test-change-outside-command (:type all)
  (insert "echo hello")
  (ert-run-idle-timers)
  (mistty-wait-for-empty-queue)
  (should (equal "$ echo hello<>" (mistty-test-content :show (point))))
  (should (equal "hello" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-bracketed-paste-commands (:type alacritty :shell bash)
  (let ((mistty-bracketed-paste-command-alist '((self-insert-command . nil)
                                                (yank . t)))
        (mistty-bracketed-paste-default nil)
        (inverse '(ansi-color-inverse (:extend t))))
    ;; This test uses alacritty, because it's much easier to detect
    ;; highlighted (inversed) text. The actual feature isn't specific
    ;; to any terminal.

    ;; Insert as "self-insert-command". Bracketed paste is not used so
    ;; bash doesn't highlight the new word.
    (mistty-run-command
     (setq this-command 'self-insert-command)
     (insert "echo"))
    (should (equal nil (get-text-property (mistty-test-pos "echo") 'face)))

    ;; Insert as "yank". Bracketed paste is used, so bash highlights the
    ;; word.
    (mistty-run-command
     (setq this-command 'yank)
     (insert " foo"))
    (should (equal inverse
                   (get-text-property (mistty-test-pos "foo") 'face)))

    ;; Insert as an unknown command. Bracketed paste is not used so bash doesn't
    ;; highlight the new word.
    (mistty-run-command
     (setq this-command 'other)
     (insert " bar"))
    (should (equal nil (get-text-property (mistty-test-pos "bar") 'face)))

    ;; Insert as an unknown command. Bracketed paste is not used so bash doesn't
    ;; highlight the new word.
    (mistty-run-command
     (setq this-command 'other-one)
     (insert " bar"))
    (should (equal nil (get-text-property (mistty-test-pos "bar") 'face)))

    ;; Insert as an unknown command with a newline. Usage of bracketed
    ;; paste is forced, so bash doesn't highlight the new word.
    (mistty-run-command
     (setq this-command 'other-one)
     (insert ";\n echo baz"))
    (should (equal inverse (get-text-property (mistty-test-pos "baz") 'face)))

    ;; Insert as "self-insert-command" a word containing a newline.
    ;; Bracketed paste is used so bash doesn't highlight the new
    ;; word.
    (mistty-run-command
     (setq this-command 'self-insert-command)
     (insert ";\n echo qux"))
    (should (equal inverse (get-text-property (mistty-test-pos "qux") 'face)))

    ;; Insert as an unknown command with a different default. Bracketed
    ;; paste is used so bash highlights the new word.
    (let ((mistty-bracketed-paste-default t))
      (mistty-run-command
       (setq this-command 'other-two)
       (insert " corge"))
      (should (equal inverse (get-text-property (mistty-test-pos "corge") 'face))))))

(mistty-deftest mistty-test-toggle-keymap-in-prompt-mode (:selected t :type all)
  (let ((mistty-prompt-map (make-sparse-keymap "prompt"))
        (mistty-fullscreen-mode-map (make-sparse-keymap "fs"))
        (events nil))
    (define-key mistty-prompt-map
                "t" (lambda ()
                      (interactive)
                      (push 'prompt-t events)))
    (define-key mistty-prompt-map
                "p" (lambda ()
                      (interactive)
                      (push 'prompt-p events)))
    (define-key mistty-fullscreen-mode-map
                "t" (lambda ()
                      (interactive)
                      (push 'fs-t events)))
    (define-key mistty-fullscreen-mode-map
                "f" (lambda ()
                      (interactive)
                      (push 'fs-f events)))

    ;; open a new prompt to be sure the right keymap are installed
    (mistty-send-text "echo one")
    (mistty-send-and-wait-for-prompt)

    (execute-kbd-macro (kbd "t p f"))
    (should (equal '(prompt-t prompt-p) (nreverse events)))
    ;; prompt-map is installed, fullscreen-mode-map is not installed.

    (mistty-toggle-keymap)

    (setq events nil)
    (execute-kbd-macro (kbd "t p f"))
    (should (equal '(fs-t prompt-p fs-f) (nreverse events)))
    ;; both prompt-map and fullscreen-mode-map are installed,
    ;; fullscreen-mode-map takes precedence.

    (mistty-toggle-keymap)

    (setq events nil)
    (execute-kbd-macro (kbd "t"))
    (should (equal '(prompt-t) (nreverse events)))
    ;; prompt-map is installed
  ))

(mistty-deftest mistty-test-toggle-keymap-in-fullscreen-mode (:selected t :type all)
  (let ((mistty-prompt-map (make-sparse-keymap "prompt"))
        (mistty-fullscreen-mode-map (make-sparse-keymap "fs"))
        (events nil))
    (define-key mistty-prompt-map
                "t" (lambda ()
                      (interactive)
                      (push 'prompt-t events)))
    (define-key mistty-prompt-map
                "p" (lambda ()
                      (interactive)
                      (push 'prompt-p events)))
    (define-key mistty-fullscreen-mode-map
                "t" (lambda ()
                      (interactive)
                      (push 'fs-t events)))
    (define-key mistty-fullscreen-mode-map
                "f" (lambda ()
                      (interactive)
                      (push 'fs-f events)))

    ;; switch to fullscreen and make sure the right keymap is installed
    (mistty--send-string
     mistty-proc "printf '\\e[?1049h'; read -p 'FS'; printf '\\e[?1049lPROMPT\\n'")
    (mistty-send-command)
    (mistty-wait-for-output :start (point-min) :regexp "^FS")
    (should mistty-fullscreen)

    (execute-kbd-macro (kbd "t p f"))
    (should (equal '(fs-t prompt-p fs-f) (nreverse events)))
    ;; both prompt-map and fullscreen-mode-map are installed,
    ;; fullscreen-mode-map takes precedence.

    ;; toggle to prompt keymap
    (mistty-toggle-keymap)

    (setq events nil)
    (execute-kbd-macro (kbd "t p"))
    (should (equal '(prompt-t prompt-p) (nreverse events)))
    ;; prompt-map is installed, fullscreen-mode-map is not installed.

    ;; toggle back to fullscreen keymap
    (mistty-toggle-keymap)

    (setq events nil)
    (execute-kbd-macro (kbd "t p f"))
    (should (equal '(fs-t prompt-p fs-f) (nreverse events)))
    ;; both prompt-map and fullscreen-mode-map are installed,
    ;; fullscreen-mode-map takes precedence.

    ;; leave fullscreen, back to prompt
    (mistty--send-string mistty-proc "\n")
    (mistty-wait-for-output :start (point-min) :regexp "^PROMPT")
    (should-not mistty-fullscreen)

    (setq events nil)
    (execute-kbd-macro (kbd "t p"))
    (should (equal '(prompt-t prompt-p) (nreverse events)))
    ;; prompt-map is installed
  ))

(mistty-deftest mistty-test-toggle-keymap-argument (:type all)
  (mistty-toggle-keymap 'fullscreen)
  (should (eq 'fullscreen-mode-map mistty--secondary-mode-map-override))

  (mistty-toggle-keymap 'prompt)
  (should (eq 'prompt-map mistty--secondary-mode-map-override))

  (mistty-toggle-keymap 'auto)
  (should (eq 'nil mistty--secondary-mode-map-override))

  (mistty-toggle-keymap 'toggle)
  (should (eq 'fullscreen-mode-map mistty--secondary-mode-map-override))

  (mistty-toggle-keymap 'toggle)
  (should (eq nil mistty--secondary-mode-map-override))

  (mistty-toggle-keymap 'prompt)
  (mistty-toggle-keymap 'toggle)
  (should (eq 'fullscreen-mode-map mistty--secondary-mode-map-override)))

(mistty-deftest mistty-test-default-keymap-prompt (:selected t :type all)
  (let ((mistty-terminal-zone-keymap 'prompt)
        (mistty-prompt-map (make-sparse-keymap "prompt"))
        (mistty-fullscreen-mode-map (make-sparse-keymap "fs"))
        (events nil))
    (define-key mistty-prompt-map
                "t" (lambda () (interactive) (push 'prompt-t events)))
    (define-key mistty-prompt-map
                "p" (lambda () (interactive) (push 'prompt-p events)))
    (define-key mistty-fullscreen-mode-map
                "t" (lambda () (interactive) (push 'fs-t events)))
    (define-key mistty-fullscreen-mode-map
                "f" (lambda () (interactive) (push 'fs-f events)))
    (mistty--update-secondary-mode)

    ;; In prompt mode, prompt-map is installed, fullscreen-mode-map is not.
    (execute-kbd-macro (kbd "t p"))
    (should (equal '(prompt-t prompt-p) (nreverse events)))
    (should (eq #'self-insert-command (key-binding "f")))

    ;; Toggle to fullscreen map in prompt mode
    (mistty-toggle-keymap)
    (should (eq 'fullscreen-mode-map mistty--secondary-mode-map-override))
    (setq events nil)
    (execute-kbd-macro (kbd "t p f"))
    (should (equal '(fs-t prompt-p fs-f) (nreverse events)))

    ;; Toggle back to prompt map (clears override)
    (mistty-toggle-keymap)
    (should (eq nil mistty--secondary-mode-map-override))
    (setq events nil)
    (execute-kbd-macro (kbd "t p"))
    (should (equal '(prompt-t prompt-p) (nreverse events)))
    (should (eq #'self-insert-command (key-binding "f")))

    ;; Enter fullscreen mode: prompt-map is still installed
    (mistty--send-string
     mistty-proc "printf '\\e[?1049h'; read -p 'FS'; printf '\\e[?1049lPROMPT\\n'")
    (mistty-send-command)
    (mistty-wait-for-output :start (point-min) :regexp "^FS")
    (should mistty-fullscreen)

    (setq events nil)
    (execute-kbd-macro (kbd "t p"))
    (should (equal '(prompt-t prompt-p) (nreverse events)))
    (should (eq #'self-insert-command (key-binding "f")))

    ;; Toggle to fullscreen map in fullscreen mode
    (mistty-toggle-keymap)
    (should (eq 'fullscreen-mode-map mistty--secondary-mode-map-override))
    (setq events nil)
    (execute-kbd-macro (kbd "t p f"))
    (should (equal '(fs-t prompt-p fs-f) (nreverse events)))

    ;; Toggle back to prompt map
    (mistty-toggle-keymap)
    (should (eq nil mistty--secondary-mode-map-override))
    (setq events nil)
    (execute-kbd-macro (kbd "t p"))
    (should (equal '(prompt-t prompt-p) (nreverse events)))
    (should (eq #'self-insert-command (key-binding "f")))

    ;; Leave fullscreen mode: prompt-map remains installed
    (mistty--send-string mistty-proc "\n")
    (mistty-wait-for-output :start (point-min) :regexp "^PROMPT")
    (should-not mistty-fullscreen)

    (setq events nil)
    (execute-kbd-macro (kbd "t p"))
    (should (equal '(prompt-t prompt-p) (nreverse events)))
    (should (eq #'self-insert-command (key-binding "f")))))

(mistty-deftest mistty-test-default-keymap-fullscreen (:selected t :type all)
  (let ((mistty-terminal-zone-keymap 'fullscreen)
        (mistty-prompt-map (make-sparse-keymap "prompt"))
        (mistty-fullscreen-mode-map (make-sparse-keymap "fs"))
        (events nil))
    (define-key mistty-prompt-map
                "t" (lambda () (interactive) (push 'prompt-t events)))
    (define-key mistty-prompt-map
                "p" (lambda () (interactive) (push 'prompt-p events)))
    (define-key mistty-fullscreen-mode-map
                "t" (lambda () (interactive) (push 'fs-t events)))
    (define-key mistty-fullscreen-mode-map
                "f" (lambda () (interactive) (push 'fs-f events)))
    (mistty--update-secondary-mode)

    ;; In prompt mode, fullscreen-mode-map is installed
    (execute-kbd-macro (kbd "t p f"))
    (should (equal '(fs-t prompt-p fs-f) (nreverse events)))

    ;; Toggle to prompt map in prompt mode
    (mistty-toggle-keymap)
    (should (eq 'prompt-map mistty--secondary-mode-map-override))
    (setq events nil)
    (execute-kbd-macro (kbd "t p"))
    (should (equal '(prompt-t prompt-p) (nreverse events)))
    (should (eq #'self-insert-command (key-binding "f")))

    ;; Toggle back to fullscreen map (clears override)
    (mistty-toggle-keymap)
    (should (eq nil mistty--secondary-mode-map-override))
    (setq events nil)
    (execute-kbd-macro (kbd "t p f"))
    (should (equal '(fs-t prompt-p fs-f) (nreverse events)))

    ;; Enter fullscreen mode: fullscreen-mode-map is installed
    (mistty--send-string
     mistty-proc "printf '\\e[?1049h'; read -p 'FS'; printf '\\e[?1049lPROMPT\\n'")
    (mistty-send-command)
    (mistty-wait-for-output :start (point-min) :regexp "^FS")
    (should mistty-fullscreen)

    (setq events nil)
    (execute-kbd-macro (kbd "t p f"))
    (should (equal '(fs-t prompt-p fs-f) (nreverse events)))

    ;; Toggle to prompt map in fullscreen mode
    (mistty-toggle-keymap)
    (should (eq 'prompt-map mistty--secondary-mode-map-override))
    (setq events nil)
    (execute-kbd-macro (kbd "t p"))
    (should (equal '(prompt-t prompt-p) (nreverse events)))
    (should (eq #'self-insert-command (key-binding "f")))

    ;; Reset to default with mistty-keymap-auto
    (mistty-keymap-auto)
    (should (eq nil mistty--secondary-mode-map-override))
    (setq events nil)
    (execute-kbd-macro (kbd "t p f"))
    (should (equal '(fs-t prompt-p fs-f) (nreverse events)))

    ;; Leave fullscreen mode: fullscreen-mode-map remains active
    (mistty--send-string mistty-proc "\n")
    (mistty-wait-for-output :start (point-min) :regexp "^PROMPT")
    (should-not mistty-fullscreen)

    (setq events nil)
    (execute-kbd-macro (kbd "t p f"))
    (should (equal '(fs-t prompt-p fs-f) (nreverse events)))))

(mistty-deftest mistty-test-default-keymap-customize (:type all)
  (let ((orig mistty-terminal-zone-keymap))
    (unwind-protect
        (progn
          (should (eq 'prompt-map (mistty--secondary-mode-map)))
          (customize-set-variable 'mistty-terminal-zone-keymap 'fullscreen)
          (should (eq 'fullscreen-mode-map (mistty--secondary-mode-map)))
          (customize-set-variable 'mistty-terminal-zone-keymap 'prompt)
          (should (eq 'prompt-map (mistty--secondary-mode-map)))
          (customize-set-variable 'mistty-terminal-zone-keymap 'auto)
          (should (eq 'prompt-map (mistty--secondary-mode-map))))
      (customize-set-variable 'mistty-terminal-zone-keymap orig))))

(mistty-deftest mistty-test-secondary-mode (:type all)
  ;; prompt
  (should (eq 'prompt (mistty-secondary-mode)))

  ;; special-prompt
  (mistty-send-key 1 (kbd "C-r"))
  (mistty-wait-for-output :str "reverse-i-search")
  (should (eq 'special-prompt (mistty-secondary-mode)))
  (mistty-send-key 1 (kbd "ESC"))
  (mistty-wait-for-output :str "$ " :cursor-at-end t :start (point-min))
  (should (eq 'prompt (mistty-secondary-mode)))

  ;; off (long-running command)
  (mistty-report-long-running-command 'test t)
  (should (eq 'off (mistty-secondary-mode)))
  (mistty-report-long-running-command 'test nil)
  (should (eq 'prompt (mistty-secondary-mode)))

  ;; running
  (mistty-send-text "read -p 'WAIT: '")
  (mistty-send-command)
  (mistty-wait-for-output :regexp "^WAIT: " :cursor-at-end t)
  (should (eq 'running (mistty-secondary-mode)))
  (mistty-send-and-wait-for-prompt)
  (should (eq 'prompt (mistty-secondary-mode)))

  ;; full (fullscreen)
  (mistty--send-string
   mistty-proc "printf '\\e[?1049h'; read -p 'FS'; printf '\\e[?1049l'\n")
  (mistty-wait-for-output :start (point-min) :regexp "^FS")
  (should (eq 'full (mistty-secondary-mode)))
  (mistty-send-command)
  (mistty-wait-for-output :start mistty-sync-marker :regexp "^\\$ ")
  (should (eq 'prompt (mistty-secondary-mode)))

  ;; dead
  (mistty-send-text "exit")
  (mistty-send-command)
  (mistty-wait-for-output :str "finished")
  (should (eq 'dead (mistty-secondary-mode))))

(mistty-deftest mistty-test-user-map (:selected t :type all)
  (let ((mistty-prompt-map (make-sparse-keymap "prompt"))
        (mistty-special-prompt-map (make-sparse-keymap "special"))
        (mistty-fullscreen-mode-map (make-sparse-keymap "fs"))
        (user-prompt-map (make-sparse-keymap "user-prompt"))
        (user-special-map (make-sparse-keymap "user-special"))
        (user-full-map (make-sparse-keymap "user-full"))
        (user-dead-map (make-sparse-keymap "user-dead"))
        (events nil))
    (define-key mistty-prompt-map "t"
                (lambda () (interactive) (push 'prompt-t events)))
    (define-key mistty-prompt-map "p"
                (lambda () (interactive) (push 'prompt-p events)))
    (define-key mistty-special-prompt-map "t"
                (lambda () (interactive) (push 'special-t events)))
    (define-key mistty-special-prompt-map "s"
                (lambda () (interactive) (push 'special-s events)))
    (define-key mistty-fullscreen-mode-map "t"
                (lambda () (interactive) (push 'fs-t events)))
    (define-key mistty-fullscreen-mode-map "f"
                (lambda () (interactive) (push 'fs-f events)))
    (define-key user-prompt-map "t"
                (lambda () (interactive) (push 'user-prompt-t events)))
    (define-key user-prompt-map "u"
                (lambda () (interactive) (push 'user-prompt-u events)))
    (define-key user-special-map "t"
                (lambda () (interactive) (push 'user-special-t events)))
    (define-key user-full-map "t"
                (lambda () (interactive) (push 'user-full-t events)))
    (define-key user-dead-map "t"
                (lambda () (interactive) (push 'user-dead-t events)))

    (mistty-add-user-map 'prompt user-prompt-map)
    (mistty-add-user-map 'special-prompt user-special-map)
    (mistty-add-user-map 'full user-full-map)
    (mistty-add-user-map 'dead user-dead-map)

    ;; prompt
    (setq events nil)
    (execute-kbd-macro (kbd "t p u"))
    (should (equal '(user-prompt-t prompt-p user-prompt-u) (nreverse events)))

    ;; special-prompt
    (mistty-send-key 1 (kbd "C-r"))
    (mistty-wait-for-output :str "reverse-i-search")
    (should (eq 'special-prompt (mistty-secondary-mode)))

    (setq events nil)
    (execute-kbd-macro (kbd "t s p"))
    (should (equal '(user-special-t special-s prompt-p) (nreverse events)))
    (should-not (lookup-key (overlay-get mistty--sync-ov 'keymap) "u"))

    (mistty-send-key 1 (kbd "ESC"))
    (mistty-wait-for-output :str "$ " :cursor-at-end t :start (point-min))
    (should (eq 'prompt (mistty-secondary-mode)))

    ;; fullscreen.
    (mistty--send-string
     mistty-proc "printf '\\e[?1049h'; read -p 'FS'; printf '\\e[?1049l'\n")
    (mistty-wait-for-output :start (point-min) :regexp "^FS")
    (should (eq 'full (mistty-secondary-mode)))

    (setq events nil)
    (execute-kbd-macro (kbd "t f p"))
    (should (equal '(user-full-t fs-f prompt-p) (nreverse events)))
    (should-not (lookup-key (overlay-get mistty--sync-ov 'keymap) "u"))

    (mistty-send-command)
    (mistty-wait-for-output :start mistty-sync-marker :regexp "^\\$ ")
    (should (eq 'prompt (mistty-secondary-mode)))

    ;; dead
    (let ((process-dead nil))
      (add-hook 'mistty-after-process-end-hook
                (lambda (_)
                  (setq process-dead t))
                nil t)
      (mistty-send-text "exit")
      (mistty-send-command)
      (mistty-wait-for-output :test (lambda () process-dead)))

    (setq events nil)
    (execute-kbd-macro (kbd "t"))
    (should (equal '(user-dead-t) (nreverse events)))))

(mistty-deftest mistty-test-add-remove-user-map-immediately (:selected t :type all)
  (let ((mistty-prompt-map (make-sparse-keymap "prompt"))
        (user-prompt-map (make-sparse-keymap "user-prompt"))
        (events nil))
    (define-key mistty-prompt-map "t"
                (lambda () (interactive) (push 'prompt-t events)))
    (define-key mistty-prompt-map "p"
                (lambda () (interactive) (push 'prompt-p events)))
    (define-key user-prompt-map "t"
                (lambda () (interactive) (push 'user-prompt-t events)))
    (define-key user-prompt-map "u"
                (lambda () (interactive) (push 'user-prompt-u events)))
    (mistty--update-secondary-mode-map) ;; install our copy

    (setq events nil)
    (execute-kbd-macro (kbd "t p u"))
    (should (equal '(prompt-t prompt-p) (nreverse events)))

    (mistty-add-user-map 'prompt user-prompt-map)

    (setq events nil)
    (execute-kbd-macro (kbd "t p u"))
    (should (equal '(user-prompt-t prompt-p user-prompt-u) (nreverse events)))

    (mistty-remove-user-map user-prompt-map)

    (setq events nil)
    (execute-kbd-macro (kbd "t p u"))
    (should (equal '(prompt-t prompt-p) (nreverse events)))))

(mistty-deftest mistty-test-user-map-multiple-and-edge-cases (:selected t :type all)
  (let ((map1 (make-sparse-keymap))
        (map2 (make-sparse-keymap))
        (map1-copy (make-sparse-keymap))
        (cmd1 (lambda () (interactive)))
        (cmd2 (lambda () (interactive))))
    (define-key map1 "a" cmd1)
    (define-key map1-copy "a" cmd1)
    (define-key map2 "b" cmd2)

    (should (eq 'prompt (mistty-secondary-mode)))

    ;; Adding the same map twice does not duplicate it.
    (mistty-add-user-map 'prompt map1)
    (mistty-add-user-map 'prompt map1)
    (should (equal (list map1) (alist-get 'prompt mistty--user-map-alist)))

    ;; Multiple distinct maps can be active in the same mode.
    (mistty-add-user-map 'prompt map2)
    (should (eq cmd1 (lookup-key (overlay-get mistty--sync-ov 'keymap) "a")))
    (should (eq cmd2 (lookup-key (overlay-get mistty--sync-ov 'keymap) "b")))

    ;; Removing an equal (but not eq) map does nothing.
    (mistty-remove-user-map map1-copy)
    (should (eq cmd1 (lookup-key (overlay-get mistty--sync-ov 'keymap) "a")))

    ;; Adding map1 to another mode too, then removing it removes it from all modes.
    (mistty-add-user-map 'off map1)
    (mistty-remove-user-map map1)
    (should-not (eq cmd1 (lookup-key (overlay-get mistty--sync-ov 'keymap) "a")))
    (should (eq cmd2 (lookup-key (overlay-get mistty--sync-ov 'keymap) "b")))
    (mistty-report-long-running-command 'test t)
    (should (eq 'off (mistty-secondary-mode)))
    (should-not (eq cmd1 (lookup-key (overlay-get mistty--sync-ov 'keymap) "a")))
    (mistty-report-long-running-command 'test nil)

    ;; Error when called outside a mistty-mode buffer.
    (with-temp-buffer
      (should-error (mistty-add-user-map 'prompt map1))
      (should-error (mistty-remove-user-map map1)))))

(mistty-deftest mistty-test-mode-line-prompt (:selected t :type all :turtles t)
  ;; prompt
  (should (eq 'prompt (mistty--secondary-mode)))
  (mistty-test-rename-buffer "test-mode-line")
  (turtles-with-grab-buffer (:mode-line (selected-window))
    (should (equal
             (mistty-test-trim-mode-line
              "-UUU:**- F1  test-mode-line   All  (misTTY >_) ---------------------------------")
             (mistty-test-trim-mode-line))))

  ;; special-prompt
  (mistty-send-key 1 (kbd "C-r"))
  (mistty-wait-for-output :str "reverse-i-search")
  (should (eq 'special-prompt (mistty--secondary-mode)))
  (turtles-with-grab-buffer (:mode-line (selected-window))
    (should (equal
             (mistty-test-trim-mode-line
              "-UUU:**- F1  test-mode-line   All  (misTTY ←↑↓→) -------------------------------")
             (mistty-test-trim-mode-line))))
  (mistty-send-key 1 (kbd "ESC"))

  (mistty-wait-for-output :str "$ " :cursor-at-end t :start (point-min))
  (should (eq 'prompt (mistty--secondary-mode)))

  ;; long-running command
  (mistty-report-long-running-command 'test t)
  (should (eq 'off (mistty--secondary-mode)))
  (turtles-with-grab-buffer (:mode-line (selected-window))
    (should (equal
             (mistty-test-trim-mode-line
              "-UUU:**- F1  test-mode-line   All  (misTTY …) ----------------------------------")
             (mistty-test-trim-mode-line))))

  (mistty-report-long-running-command 'test nil)
  (should (eq 'prompt (mistty--secondary-mode)))

  ;; dead
  (mistty-send-text "exit")
  (mistty-send-command)
  (mistty-wait-for-output :str "finished")

  (turtles-with-grab-buffer (:mode-line (selected-window))
    (should (equal
             (mistty-test-trim-mode-line
              "-UUU:**- F1  test-mode-line   All  (misTTY ×_×) --------------------------------")
             (mistty-test-trim-mode-line)))))

(mistty-deftest mistty-test-mode-line-tag-theme-ascii (:selected t :type all :turtles t)
  (let ((mistty-tag-theme 'ascii))

    ;; prompt
    (should (eq 'prompt (mistty--secondary-mode)))
    (mistty-test-rename-buffer "test-mode-line")
    (turtles-with-grab-buffer (:mode-line (selected-window))
      (should (equal
               (mistty-test-trim-mode-line
                "-UUU:**- F1  test-mode-line   All  (misTTY >_) ---------------------------------")
               (mistty-test-trim-mode-line))))

    ;; special-prompt
    (mistty-send-key 1 (kbd "C-r"))
    (mistty-wait-for-output :str "reverse-i-search")
    (should (eq 'special-prompt (mistty--secondary-mode)))
    (turtles-with-grab-buffer (:mode-line (selected-window))
      (should (equal
               (mistty-test-trim-mode-line
                "-UUU:**- F1  test-mode-line   All  (misTTY >_!) -------------------------------")
               (mistty-test-trim-mode-line))))
    (mistty-send-key 1 (kbd "ESC"))

    (mistty-wait-for-output :str "$ " :cursor-at-end t :start (point-min))
    (should (eq 'prompt (mistty--secondary-mode)))

    ;; long-running command
    (mistty-report-long-running-command 'test t)
    (should (eq 'off (mistty--secondary-mode)))
    (turtles-with-grab-buffer (:mode-line (selected-window))
      (should (equal
               (mistty-test-trim-mode-line
                "-UUU:**- F1  test-mode-line   All  (misTTY ...) --------------------------------")
               (mistty-test-trim-mode-line))))))

(mistty-deftest mistty-test-mode-line-capture-keyboard (:selected t :type all :turtles t)
  (mistty-test-rename-buffer "test-mode-line")
  (let ((buf (current-buffer)))
    (turtles-with-minibuffer
        (mistty-capture-keyboard)
      (with-current-buffer buf
        (should (eq 'capture (mistty--secondary-mode)))
        (should (eq 'prompt (mistty-secondary-mode))))
      (turtles-with-grab-buffer (:mode-line (selected-window))
        (should (equal
                 (mistty-test-trim-mode-line
                  "-UUU:**- F1  test-mode-line   All  (misTTY [#]) --------------------------------")
                 (mistty-test-trim-mode-line))))
      :keys "C-g")))

(mistty-deftest mistty-test-mode-line-prompt-with-fs-map (:selected t :type all :turtles t)
  ;; prompt
  (should (eq 'prompt (mistty--secondary-mode)))
  (mistty-test-rename-buffer "test-mode-line")

  (mistty-toggle-keymap)

  (turtles-with-grab-buffer (:mode-line (selected-window))
    (should (equal
             (mistty-test-trim-mode-line
              "-UUU:**- F1  test-mode-line   All  (misTTY >_ ⌨) -------------------------------")
             (mistty-test-trim-mode-line))))

  ;; special-prompt
  (mistty-send-key 1 (kbd "C-r"))
  (mistty-wait-for-output :str "reverse-i-search")
  (should (eq 'special-prompt (mistty--secondary-mode)))
  (turtles-with-grab-buffer (:mode-line (selected-window))
    (should (equal
             (mistty-test-trim-mode-line
              "-UUU:**- F1  test-mode-line   All  (misTTY ←↑↓→ ⌨) -----------------------------")
             (mistty-test-trim-mode-line))))
  (mistty-send-key 1 (kbd "ESC"))

  (mistty-wait-for-output :str "$ " :cursor-at-end t :start (point-min))
  (should (eq 'prompt (mistty--secondary-mode)))

  ;; long-running command
  (mistty-report-long-running-command 'test t)
  (should (eq 'off (mistty--secondary-mode)))
  (turtles-with-grab-buffer (:mode-line (selected-window))
    (should (equal
             (mistty-test-trim-mode-line
              "-UUU:**- F1  test-mode-line   All  (misTTY …) ----------------------------------")
             (mistty-test-trim-mode-line))))
  (mistty-report-long-running-command 'test nil)
  (should (eq 'prompt (mistty--secondary-mode)))

  ;; dead (doesn't display the keyboard icon)
  (mistty-send-text "exit")
  (mistty-send-command)
  (mistty-wait-for-output :str "finished")
  (turtles-with-grab-buffer (:mode-line (selected-window))
    (should (equal
             (mistty-test-trim-mode-line
              "-UUU:**- F1  test-mode-line   All  (misTTY ×_×) --------------------------------")
             (mistty-test-trim-mode-line)))))

(mistty-deftest mistty-test-mode-line-fullscreen (:selected t :type all :turtles t)
  (mistty-test-rename-buffer "test-mode-line")
  (mistty--send-string
   mistty-proc "printf '\\e[?1049h'; read -p 'FS'\n")
  (mistty-wait-for-output :start (point-min) :regexp "^FS")

  (should (eq 'full (mistty--secondary-mode)))
  (force-mode-line-update)
  (turtles-with-grab-buffer (:mode-line (selected-window))
    (should (equal
             (mistty-test-trim-mode-line
              "-UUU:**- F1  test-mode-line   Top  (misTTY [_] ⌨) ------------------------------")
             (mistty-test-trim-mode-line))))

  (mistty-toggle-keymap)

  (turtles-with-grab-buffer (:mode-line (selected-window))
    (should (equal
             (mistty-test-trim-mode-line
              "-UUU:**- F1  test-mode-line   Top  (misTTY [_]) --------------------------------")
             (mistty-test-trim-mode-line)))))

(mistty-deftest mistty-test-fullscreen-replay-insert
    (:type all :shell ((bash "function testcmd {\n"
                             "  printf '\\e[?1049h\\e[H' \n"
                             "  read -p 'FS: ' \n"
                             "}\n")))
  (mistty-send-text "testcmd")
  (mistty-send-command)
  (mistty-wait-for-output :start (point-min) :regexp "^FS")
  (should mistty-fullscreen)

  (should (equal "$ testcmd\nFS: <><1>"
                 (mistty-test-content :show (list (point) (mistty-cursor)))))

  (mistty-run-command
   (insert "hello, world"))
  (mistty-wait-for-output :start (point-min) :str "hello, world" :cursor-at-end t)

  (should (equal "$ testcmd\nFS: hello, world<><1>"
                 (mistty-test-content :show (list (point) (mistty-cursor))))))

(mistty-deftest mistty-test-fullscreen-replay-delete
    (:type all :shell ((bash "function testcmd {\n"
                             "  printf '\\e[?1049h\\e[H' \n"
                             "  read -p 'FS: ' \n"
                             "}\n")))
  (mistty-send-text "testcmd")
  (mistty-send-command)
  (mistty-wait-for-output :regexp "^FS")
  (should mistty-fullscreen)
  (mistty-send-text "hello, world")

  (should (equal "$ testcmd\nFS: hello, world<><1>"
                 (mistty-test-content :show (list (point) (mistty-cursor)))))

  (mistty-run-command
   (backward-kill-word 1))

  (mistty-wait-for-output :str "hello, " :cursor-at-end t)
  (should (equal "$ testcmd\nFS: hello, <><1>"
                 (mistty-test-content :show (list (point) (mistty-cursor))))))

(mistty-deftest mistty-test-fullscreen-replay-delete-to-eol
    (:type all :shell ((bash "function testcmd {\n"
                             "  printf '\\e[?1049h\\e[H' \n"
                             "  read -p 'FS: ' \n"
                             "}\n")))
  (mistty-send-text "testcmd")
  (mistty-send-command)
  (mistty-wait-for-output :regexp "^FS")
  (should mistty-fullscreen)
  (mistty-send-text "hello, world")

  (should (equal "$ testcmd\nFS: hello, world<><1>"
                 (mistty-test-content :show (list (point) (mistty-cursor)))))

  (mistty-run-command
   ;; Deleting to (point-max) also deletes any final newline not
   ;; returned by mistty-test-content. This shouldn't matter.
   (delete-region (mistty-test-pos-after "hello, wo") (point-max)))

  (mistty-wait-for-output :str "hello, wo" :cursor-at-end t)
  (should (equal "$ testcmd\nFS: hello, wo<><1>"
                 (mistty-test-content :show (list (point) (mistty-cursor))))))

(mistty-deftest mistty-test-fullscreen-replay-insert-wrong-pos
    (:type all :shell ((bash "function testcmd {\n"
                             "  printf '\\e[?1049h\\e[H' \n"
                             "  read -p 'FS: ' \n"
                             "}\n")))
  (mistty-send-text "testcmd")
  (mistty-send-command)
  (mistty-wait-for-output :start (point-min) :regexp "^FS")
  (should mistty-fullscreen)
  (mistty-send-text "hello, world")
  
  (should (equal "$ testcmd\nFS: hello, world<><1>"
                 (mistty-test-content :show (list (point) (mistty-cursor)))))

  (mistty-test-goto-after "hello")
  (should (equal "$ testcmd\nFS: hello<>, world<1>"
                 (mistty-test-content :show (list (point) (mistty-cursor)))))

  (mistty-run-command
   (insert "OOK"))

  (should (equal "$ testcmd\nFS: hello<>, world<1>"
                 (mistty-test-content :show (list (point) (mistty-cursor))))))


(mistty-deftest mistty-test-fullscreen-replay-delete-wrong-pos
    (:type all :shell ((bash "function testcmd {\n"
                             "  printf '\\e[?1049h\\e[H' \n"
                             "  read -p 'FS: ' \n"
                             "}\n")))
  (mistty-send-text "testcmd")
  (mistty-send-command)
  (mistty-wait-for-output :start (point-min) :regexp "^FS")
  (should mistty-fullscreen)
  (mistty-send-text "hello, world")
  
  (should (equal "$ testcmd\nFS: hello, world<><1>"
                 (mistty-test-content :show (list (point) (mistty-cursor)))))

  (mistty-test-goto-after "hello")
  (should (equal "$ testcmd\nFS: hello<>, world<1>"
                 (mistty-test-content :show (list (point) (mistty-cursor)))))

  (mistty-run-command
   (backward-kill-word 1))

  (should (equal "$ testcmd\nFS: <>hello, world<1>"
                 (mistty-test-content :show (list (point) (mistty-cursor))))))


(mistty-deftest mistty-test-fullscreen-replay-replace
    (:type all :shell ((bash "function testcmd {\n"
                             "  printf '\\e[?1049h\\e[H' \n"
                             "  read -p 'FS: ' \n"
                             "}\n")))
  (mistty-send-text "testcmd")
  (mistty-send-command)
  (mistty-wait-for-output :regexp "^FS")
  (should mistty-fullscreen)
  (mistty-send-text "hello, world")

  (should (equal "$ testcmd\nFS: hello, world<><1>"
                 (mistty-test-content :show (list (point) (mistty-cursor)))))

  (mistty-run-command
   (backward-kill-word 1)
   (insert "le monde"))

  (mistty-wait-for-output :str "le monde")
  (should (equal "$ testcmd\nFS: hello, le monde<><1>"
                 (mistty-test-content :show (list (point) (mistty-cursor))))))

(mistty-deftest mistty-test-fullscreen-replay-multiline-delete (:type all)
  (mistty-send-text "vi")
  (mistty-send-command)
  (mistty-wait-for-output :regexp "^~")
  (should mistty-fullscreen)
  (mistty--send-string mistty-proc "i")
  (mistty-wait-for-output :str "-- INSERT --")
  (mistty-send-text "line 1\nline 2\nline 3")
  (mistty-send-key 2 (kbd "<left>"))
  (mistty-wait-for-output :str "line" :cursor-at-end t)

  (should (equal "line 1\nline 2\nline<><1> 3"
                 (mistty-test-content
                  :start mistty-sync-marker
                  :end (mistty-test-pos "\n~")
                  :show (list (point) (mistty-cursor)))))
  (mistty-run-command
   (delete-region (point-min) (point)))
  (mistty-wait-for-output :regexp "^ 3")

  ;; While in this specific context multiline deletes would work, the
  ;; replay refused to do it and just deleted to the beginning of the
  ;; current line.
  (should (equal "line 1\nline 2\n<><1> 3"
                 (mistty-test-content
                  :start mistty-sync-marker
                  :end (mistty-test-pos "\n~")
                  :show (list (point) (mistty-cursor))))))

(mistty-deftest mistty-test-fullscreen-replay-multiline-insert (:type all)
  (mistty-send-text "vi")
  (mistty-send-command)
  (mistty-wait-for-output :regexp "^~")
  (should mistty-fullscreen)
  (mistty--send-string mistty-proc "i")
  (mistty-wait-for-output :str "-- INSERT --")
  (mistty-send-text "line 1\nline 2\nline 3")
  (mistty-send-key 2 (kbd "<left>"))
  (mistty-wait-for-output :str "line" :cursor-at-end t)

  (should (equal "line 1\nline 2\nline<><1> 3"
                 (mistty-test-content
                  :start mistty-sync-marker
                  :end (mistty-test-pos "\n~")
                  :show (list (point) (mistty-cursor)))))
  (mistty-run-command
   (insert " (A\nB\nC)"))
  (mistty-wait-for-output :str "C)" :cursor-at-end t)

  (should (equal "line 1\nline 2\nline (A\nB\nC)<><1> 3"
                 (mistty-test-content
                  :start mistty-sync-marker
                  :end (mistty-test-pos "\n~")
                  :show (list (point) (mistty-cursor))))))

(mistty-deftest mistty-test-fullscreen-set-mark
    (:selected t :type all :shell ((bash "function testcmd {\n"
                                         "  printf '\\e[?1049h\\e[H' \n"
                                         "  read -p 'FS: ' \n"
                                         "}\n")))
  (transient-mark-mode 1)
  (mistty-send-text "testcmd")
  (mistty-send-command)
  (mistty-wait-for-output :regexp "^FS: ")
  (should mistty-fullscreen)
  (should (eq 'full (mistty-secondary-mode)))
  (mistty-send-text "hello, world")
  (should (equal "$ testcmd\nFS: hello, world<><1>"
                 (mistty-test-content :show (list (point) (mistty-cursor)))))

  ;; Activating the mark enters long-running command mode and removes
  ;; mistty-fullscreen-mode-map so Emacs keys work on the region.
  (mistty-run-command
   (set-mark (point)))
  (should (region-active-p))
  (should (mistty-long-running-command-p))
  (should (eq 'off (mistty-secondary-mode)))

  (execute-kbd-macro (kbd "M-b"))
  (should (region-active-p))
  (should (equal "world"
                 (buffer-substring-no-properties (region-beginning) (region-end))))

  (execute-kbd-macro (kbd "M-w"))
  (should (equal "world" (current-kill 0)))
  (should-not (region-active-p))
  (should-not (mistty-long-running-command-p))
  (should (eq 'full (mistty-secondary-mode)))

  ;; Fullscreen keymap is restored once the mark is deactivated.
  (execute-kbd-macro (kbd "!"))
  (mistty-wait-for-output :str "hello, world!" :cursor-at-end t))

(mistty-deftest mistty-test-fullscreen-deactivate-mark-on-send
    (:selected t :type all :shell ((bash "function testcmd {\n"
                                         "  printf '\\e[?1049h\\e[H' \n"
                                         "  read -p 'FS: ' val\n"
                                         "  printf '\\e[?1049lRESULT: %s\\n' \"$val\"\n"
                                         "}\n")))
  (transient-mark-mode 1)
  (mistty-send-text "testcmd")
  (mistty-send-command)
  (mistty-wait-for-output :regexp "^FS: ")
  (should mistty-fullscreen)
  (mistty-send-text "hello, world")

  (mistty-run-command
   (set-mark (point)))
  (execute-kbd-macro (kbd "M-b"))
  (should (region-active-p))
  (should (eq 'off (mistty-secondary-mode)))

  (execute-kbd-macro (kbd "RET"))
  (should-not (region-active-p))
  (mistty-wait-for-output :str "RESULT: hello, world")
  (should-not mistty-fullscreen))

(mistty-deftest mistty-test-fullscreen-report-long-running-command
    (:selected t :type all :shell ((bash "function testcmd {\n"
                                         "  printf '\\e[?1049h\\e[H' \n"
                                         "  read -p 'FS: ' \n"
                                         "}\n")))
  (mistty-send-text "testcmd")
  (mistty-send-command)
  (mistty-wait-for-output :regexp "^FS: ")
  (should mistty-fullscreen)
  (should-not (mistty-long-running-command-p))
  (should (eq 'full (mistty-secondary-mode)))
  (should (equal " [_] ⌨" mode-line-process))

  (mistty-report-long-running-command 'test t)
  (should (mistty-long-running-command-p))
  (should (eq 'off (mistty-secondary-mode)))
  (should (equal " …" mode-line-process))

  ;; While inhibited, self-insert keys edit the buffer in Emacs
  ;; instead of being sent directly by mistty-fullscreen-mode-map.
  (execute-kbd-macro (kbd "h e l l o"))
  (should (equal "$ testcmd\nFS: hello<>"
                 (mistty-test-content :show (point))))

  (mistty-report-long-running-command 'test nil)
  (should-not (mistty-long-running-command-p))
  (should (eq 'full (mistty-secondary-mode)))
  (should (equal " [_] ⌨" mode-line-process))

  ;; Changes made during the long-running command are replayed.
  (mistty-wait-for-output :str "hello" :cursor-at-end t)
  (should (equal "$ testcmd\nFS: hello<><1>"
                 (mistty-test-content :show (list (point) (mistty-cursor))))))

(mistty-deftest mistty-test-no-prompt-replay-insert (:type all :shell bash)
  (mistty-send-text "read -p 'prompt ' val; echo \"VAL=$val\"")
  (mistty-send-command)
  (mistty-wait-for-output :start (point-min) :regexp "^prompt ")
  (should-not mistty-fullscreen)
  (should-not (mistty--active-prompt))

  (should (equal "$ read -p 'prompt ' val; echo \"VAL=$val\"\nprompt <><1>"
                 (mistty-test-content :show (list (point) (mistty-cursor)))))

  (mistty-run-command
   (insert "hello, world"))
  (mistty-wait-for-output :start (point-min) :str "hello, world" :cursor-at-end t)

  (should (equal "$ read -p 'prompt ' val; echo \"VAL=$val\"\nprompt hello, world<><1>"
                 (mistty-test-content :show (list (point) (mistty-cursor)))))

  (mistty-send-command)
  (mistty-wait-for-output :str "VAL=hello, world"))

(mistty-deftest mistty-test-no-prompt-replay-delete (:type all :shell bash)
  (mistty-send-text "read -p 'prompt ' val; echo \"VAL=$val\"")
  (mistty-send-command)
  (mistty-wait-for-output :regexp "^prompt ")
  (should-not mistty-fullscreen)
  (should-not (mistty--active-prompt))
  (mistty-send-text "hello, world")

  (should (equal "$ read -p 'prompt ' val; echo \"VAL=$val\"\nprompt hello, world<><1>"
                 (mistty-test-content :show (list (point) (mistty-cursor)))))

  (mistty-run-command
   (backward-kill-word 1))

  (mistty-wait-for-output :str "hello, " :cursor-at-end t)
  (should (equal "$ read -p 'prompt ' val; echo \"VAL=$val\"\nprompt hello, <><1>"
                 (mistty-test-content :show (list (point) (mistty-cursor)))))

  (mistty-send-command)
  (mistty-wait-for-output :str "VAL=hello,"))

(mistty-deftest mistty-test-no-prompt-replay-delete-to-eol (:type all :shell bash)
  (mistty-send-text "read -p 'prompt '")
  (mistty-send-command)
  (mistty-wait-for-output :regexp "^prompt ")
  (should-not mistty-fullscreen)
  (should-not (mistty--active-prompt))
  (mistty-send-text "hello, world")

  (should (equal "$ read -p 'prompt '\nprompt hello, world<><1>"
                 (mistty-test-content :show (list (point) (mistty-cursor)))))

  (mistty-run-command
   ;; Deleting to (point-max) also deletes any final newline not
   ;; returned by mistty-test-content. This shouldn't matter.
   (delete-region (mistty-test-pos-after "hello, wo") (point-max)))

  (mistty-wait-for-output :str "hello, wo" :cursor-at-end t)
  (should (equal "$ read -p 'prompt '\nprompt hello, wo<><1>"
                 (mistty-test-content :show (list (point) (mistty-cursor))))))

(mistty-deftest mistty-test-no-prompt-replay-insert-wrong-pos (:type all :shell bash)
  (mistty-send-text "read -p 'prompt '")
  (mistty-send-command)
  (mistty-wait-for-output :start (point-min) :regexp "^prompt ")
  (should-not mistty-fullscreen)
  (should-not (mistty--active-prompt))
  (mistty-send-text "hello, world")

  (should (equal "$ read -p 'prompt '\nprompt hello, world<><1>"
                 (mistty-test-content :show (list (point) (mistty-cursor)))))

  (mistty-test-goto-after "hello")
  (should (equal "$ read -p 'prompt '\nprompt hello<>, world<1>"
                 (mistty-test-content :show (list (point) (mistty-cursor)))))

  (mistty-run-command
   (insert "OOK"))

  (should (equal "$ read -p 'prompt '\nprompt hello<>, world<1>"
                 (mistty-test-content :show (list (point) (mistty-cursor))))))

(mistty-deftest mistty-test-no-prompt-replay-delete-wrong-pos (:type all :shell bash)
  (mistty-send-text "read -p 'prompt '")
  (mistty-send-command)
  (mistty-wait-for-output :start (point-min) :regexp "^prompt ")
  (should-not mistty-fullscreen)
  (should-not (mistty--active-prompt))
  (mistty-send-text "hello, world")

  (should (equal "$ read -p 'prompt '\nprompt hello, world<><1>"
                 (mistty-test-content :show (list (point) (mistty-cursor)))))

  (mistty-test-goto-after "hello")
  (should (equal "$ read -p 'prompt '\nprompt hello<>, world<1>"
                 (mistty-test-content :show (list (point) (mistty-cursor)))))

  (mistty-run-command
   (backward-kill-word 1))

  (should (equal "$ read -p 'prompt '\nprompt <>hello, world<1>"
                 (mistty-test-content :show (list (point) (mistty-cursor))))))

(mistty-deftest mistty-test-no-prompt-replay-replace (:type all :shell bash)
  (mistty-send-text "read -p 'prompt ' val; echo \"VAL=$val\"")
  (mistty-send-command)
  (mistty-wait-for-output :regexp "^prompt ")
  (should-not mistty-fullscreen)
  (should-not (mistty--active-prompt))
  (mistty-send-text "hello, world")

  (should (equal "$ read -p 'prompt ' val; echo \"VAL=$val\"\nprompt hello, world<><1>"
                 (mistty-test-content :show (list (point) (mistty-cursor)))))

  (mistty-run-command
   (backward-kill-word 1)
   (insert "le monde"))

  (mistty-wait-for-output :str "le monde")
  (should (equal "$ read -p 'prompt ' val; echo \"VAL=$val\"\nprompt hello, le monde<><1>"
                 (mistty-test-content :show (list (point) (mistty-cursor)))))

  (mistty-send-command)
  (mistty-wait-for-output :str "VAL=hello, le monde"))

(mistty-deftest mistty-test-no-prompt-replay-multiline-delete (:type all :shell bash)
  (mistty-send-text "printf 'line 1\\nline 2\\n'; read -p 'prompt '")
  (mistty-send-command)
  (mistty-wait-for-output :regexp "^prompt ")
  (should-not mistty-fullscreen)
  (should-not (mistty--active-prompt))
  (mistty-send-text "hello, world")

  (should (equal "line 1\nline 2\nprompt hello, world<><1>"
                 (mistty-test-content
                  :start mistty-sync-marker
                  :show (list (point) (mistty-cursor)))))

  (mistty-run-command
   (delete-region mistty-sync-marker (point)))
  (mistty-wait-for-output :str "prompt " :cursor-at-end t)

  ;; The replay refuses to delete past the beginning of the current
  ;; line, so previous lines are preserved and only the text on the
  ;; current line is deleted (read stops deleting at the prompt).
  (should (equal "line 1\nline 2\nprompt <><1>"
                 (mistty-test-content
                  :start mistty-sync-marker
                  :show (list (point) (mistty-cursor))))))

(mistty-deftest mistty-translate-replay-seq (:type all)
  ;; eterm always sends application-mode cursor keys while alacritty
  ;; follows the APP_CURSOR flag. Set the flag so we get the same
  ;; result on both terminals.
  (mistty-send-text "printf '\\e[?1h'")
  (mistty-send-and-wait-for-prompt)

  (pcase-dolist (`(,expected ,replay-seq)
                 '(("\C-a\C-e\C-k" (bol eol kill-line))
                   ("\C-a" ((repeat 1 (bol))))
                   ("\C-e\C-e" ((repeat 2 (eol))))
                   ("\C-a\C-k\C-a\C-k" ((repeat 2 (bol kill-line))))
                   ("\eOA\eOB\eOD\eOC" (up down left right))
                   ("\C-a\eOC\eOC\eOChello\C-e" (bol (repeat 3 (right)) "hello" eol))
                   ("baa, baa" ("baa" ", baa"))
                   ("\e[200~insert\e[201~" ((paste "insert")))
                   ("" nil)))
    (should (equal expected
                   (mistty--translate-replay-seq mistty--term replay-seq)))))

(mistty-deftest mistty-translate-replay-seq-kkp (:type alacritty :shell fish)
  ;; Under alacritty, fish turns on the kitty keyboard protocol, so
  ;; the output must be different from the previous test.
  (pcase-dolist (`(,expected ,replay-seq)
                 '(("\e[97;5u\e[101;5u\e[107;5u" (bol eol kill-line))
                   ("\e[A\e[B\e[D\e[C" (up down left right))))
    (should (equal expected
                   (mistty--translate-replay-seq mistty--term replay-seq)))))

(mistty-deftest mistty-translate-kkp-special-keys (:type alacritty :shell fish)
  ;; C-c, C-d and C-f are not translated to the kitty keyboard protocol, so
  ;; they can be relied upon when things go wrong.
  (should (equal "\C-c" (mistty-translate-key (kbd "C-c"))))
  (should (equal "\C-d" (mistty-translate-key (kbd "C-d"))))
  (should (equal "\C-f" (mistty-translate-key (kbd "C-f"))))

  ;; But C-e, for example, which is not special, is translated.
  (should (equal "\e[97;5u" (mistty-translate-key "\C-a"))))

(mistty-deftest mistty-TAB-RET-ESC-graphical-kitty (:type alacritty :shell fish)
  ;; On graphical frames, we can distinguish C-m from TAB and C-i from
  ;; RET when using the kitty protocol.
  (cl-letf (((symbol-function 'display-graphic-p) (lambda () t)))
    (should (equal "\e[105;5u" (mistty-translate-key (kbd "C-i"))))
    (should (equal "\e[109;5u" (mistty-translate-key (kbd "C-m"))))
    (should (equal "\e[91;5u" (mistty-translate-key (kbd "C-["))))
    (should (equal "\t" (mistty-translate-key (kbd "<tab>"))))
    (should (equal "\r" (mistty-translate-key (kbd "<return>"))))
    (should (equal "\e[27u" (mistty-translate-key (kbd "<escape>"))))))

(mistty-deftest mistty-TAB-RET-ESC-graphical-legacy (:type alacritty :shell bash)
  ;; On graphical frames, while we can distinguish C-m from TAB and
  ;; C-i from RET, if the kitty protocol is off, they're still handled
  ;; the same way.
  (cl-letf (((symbol-function 'display-graphic-p) (lambda () t)))
    (should (equal "\t" (mistty-translate-key (kbd "C-i"))))
    (should (equal "\r" (mistty-translate-key (kbd "C-m"))))
    (should (equal "\e" (mistty-translate-key (kbd "C-["))))
    (should (equal "\t" (mistty-translate-key (kbd "<tab>"))))
    (should (equal "\r" (mistty-translate-key (kbd "<return>"))))
    (should (equal "\e" (mistty-translate-key (kbd "<escape>"))))))

(mistty-deftest mistty-TAB-RET-ESC-terminal-kitty (:type alacritty :shell fish)
  ;; On terminal frames, we cannot distinguish C-m from TAB and C-i
  ;; from RET even when using the kitty protocol.
  (cl-letf (((symbol-function 'display-graphic-p) (lambda () nil)))
    (should (equal "\t" (mistty-translate-key (kbd "TAB"))))
    (should (equal "\r" (mistty-translate-key (kbd "RET"))))
    (should (equal "\e[27u" (mistty-translate-key (kbd "ESC"))))))

(mistty-deftest mistty-TAB-RET-ESC-terminal-legacy (:type alacritty :shell bash)
  ;; On terminal frames, we cannot distinguish C-m from TAB and C-i
  ;; from RET even when using the kitty protocol.
  (cl-letf (((symbol-function 'display-graphic-p) (lambda () nil)))
    (should (equal "\t" (mistty-translate-key (kbd "TAB"))))
    (should (equal "\r" (mistty-translate-key (kbd "RET"))))
    (should (equal "\e" (mistty-translate-key (kbd "ESC"))))))

(defun mistty-test-translate-mouse (action button start-posn)
  (mistty--term-translate-mouse
   mistty--term action button nil start-posn nil mistty-sync-marker))

(mistty-deftest mistty-translate-mouse-clicks-direct-match
    (:type alacritty :shell fish :selected t :turtles t)
  (mistty-send-text "echo hello")

  (should (redisplay t)) ;; for posn-at-point

  ;; target is 'o' in echo, line 0, col 5
  ;; Terminal coords match work buffer coords
  (let* ((target (mistty-test-pos-after "ech"))
         (target-posn (posn-at-point target)))
    (should target-posn)

    ;; press mouse 1
    (should
     (equal "\33[<0;6;1M"
            (mistty-test-translate-mouse
             'press 1 target-posn)))


    ;; release mouse 1
    (should
     (equal "\33[<0;6;1m"
            (mistty-test-translate-mouse
             'release 1 target-posn)))))

(mistty-deftest mistty-translate-mouse-clicks-other-buttons
    (:type alacritty :shell fish :selected t :turtles t)
  (mistty-send-text "echo hello")

  (should (redisplay t)) ;; for posn-at-point

  (let* ((target (mistty-test-pos-after "ech"))
         (target-posn (posn-at-point target)))
    (should target-posn)

    ;; press mouse 2
    (should
     (equal "\33[<1;6;1M"
            (mistty-test-translate-mouse
             'press 2 target-posn)))

    ;; release mouse 2
    (should
     (equal "\33[<1;6;1m"
            (mistty-test-translate-mouse
             'release 2 target-posn)))

    ;; press mouse 3
    (should
     (equal "\33[<2;6;1M"
            (mistty-test-translate-mouse
             'press 3 target-posn)))

    ;; release mouse 3
    (should
     (equal "\33[<2;6;1m"
            (mistty-test-translate-mouse
             'release 3 target-posn)))

    ;; press mouse 4
    (should
     (equal "\33[<64;6;1M"
            (mistty-test-translate-mouse
             'press 4 target-posn)))

    ;; release mouse 4
    (should
     (equal "\33[<64;6;1m"
            (mistty-test-translate-mouse
             'release 4 target-posn)))

    ;; press mouse 5
    (should
     (equal "\33[<65;6;1M"
            (mistty-test-translate-mouse
             'press 5 target-posn)))

    ;; release mouse 5
    (should
     (equal "\33[<65;6;1m"
            (mistty-test-translate-mouse
             'release 5 target-posn)))

    ;; press mouse 6
    (should
     (equal "\33[<66;6;1M"
            (mistty-test-translate-mouse
             'press 6 target-posn)))

    ;; release mouse 6
    (should
     (equal "\33[<66;6;1m"
            (mistty-test-translate-mouse
             'release 6 target-posn)))

    ;; press mouse 7
    (should
     (equal "\33[<67;6;1M"
            (mistty-test-translate-mouse
             'press 7 target-posn)))

    ;; release mouse 7
    (should
     (equal "\33[<67;6;1m"
            (mistty-test-translate-mouse
             'release 7 target-posn)))))

(mistty-deftest mistty-translate-mouse-clicks-scrolled-partialy
    (:type alacritty :shell fish :selected t :turtles t)

    (mistty-send-text "echo one")
    (mistty-send-and-wait-for-prompt)

    (mistty-send-text "echo two")
    (mistty-send-and-wait-for-prompt)

    (mistty-send-text "echo hello")

    (should (redisplay t)) ;; for posn-at-point
    (should (equal 10 (mistty--term-lines mistty--term)))

    ;; target the 2nd 'l' in echo, at column 10 line  4
    (let* ((target (mistty-test-pos-after "hel"))
           (target-posn (posn-at-point target)))
      (should target-posn)
      (should
       (equal "\33[<0;11;5M"
              (mistty-test-translate-mouse
               'press 1 target-posn)))))

(mistty-deftest mistty-translate-mouse-clicks-with-win-scroll
    (:type alacritty :shell fish :selected t :turtles t)

    (mistty-send-text "echo one")
    (mistty-send-and-wait-for-prompt)

    (mistty-send-text "echo two")
    (mistty-send-and-wait-for-prompt)

    (mistty-send-text "echo hello")

    ;; scroll down (2 lines) and right (2 column)
    (set-window-start (selected-window)
                      (mistty-test-pos "echo two"))

    (should (redisplay t)) ;; for posn-at-point
    (should (equal 10 (mistty--term-lines mistty--term)))

    ;; target the 2nd 'l' in echo, on terminal at column 10 line 4 on
    ;; window at column 8 line 2
    (let* ((target (mistty-test-pos-after "hel"))
           (target-posn (posn-at-point target)))
      (should target-posn)
      (should
       (equal "\33[<0;11;5M"
              (mistty-test-translate-mouse
               'press 1 target-posn)))))

(mistty-deftest mistty-translate-mouse-clicks-vertical-split
    (:type alacritty :shell fish :selected t :turtles t)

    (save-excursion
      (delete-other-windows)
      (let ((left (selected-window))
            (right (split-window-horizontally)))
      (set-window-buffer left (get-buffer "*scratch*"))
      (select-window right)))

    (mistty-send-text "echo one")
    (mistty-send-and-wait-for-prompt)

    (mistty-send-text "echo two")
    (mistty-send-and-wait-for-prompt)

    (mistty-send-text "echo hello")

    (should (redisplay t)) ;; for posn-at-point
    (should (equal 22 (mistty--term-lines mistty--term)))
    (should (equal 39 (mistty--term-columns mistty--term)))

    ;; target the 2nd 'l' in echo, on terminal at column 10 line 4 on
    ;; window at column 8 line 2
    (let* ((target (mistty-test-pos-after "hel"))
           (target-posn (posn-at-point target)))
      (should target-posn)
      (should
       (equal "\33[<0;11;5M"
              (mistty-test-translate-mouse
               'press 1 target-posn)))))

(mistty-deftest mistty-translate-mouse-clicks-left-margin
    (:type alacritty :shell fish :selected t :turtles t)

  (delete-other-windows)
  (setq left-margin-width 4)
  (set-window-buffer (selected-window) (current-buffer))
  
  (mistty-send-text "echo one")
  (mistty-send-and-wait-for-prompt)

  (mistty-send-text "echo two")
  (mistty-send-and-wait-for-prompt)

  (mistty-send-text "echo hello")

  (turtles-with-grab-buffer (:frame t)
                            (mistty-log "FRAME:\n%s\nEOF" (buffer-string)))

  (should (redisplay t)) ;; for posn-at-point

  ;; target the 2nd 'l' in echo, on terminal at column 10 line 4 on
  ;; window at column 8 line 2
  (let* ((target (mistty-test-pos-after "hel"))
         (target-posn (posn-at-point target)))
    (should target-posn)
    (should
     (equal "\33[<0;11;5M"
            (mistty-test-translate-mouse
             'press 1 target-posn)))))

(mistty-deftest mistty-translate-mouse-clicks-with-header-line
    (:type alacritty :shell fish :selected t :turtles t)

    (mistty-send-text "echo one")
    (mistty-send-and-wait-for-prompt)

    (mistty-send-text "for i in (seq 10)\necho $i")

    (setq header-line-format "This is a header\n, a large one")
    (should (redisplay t)) ;; for posn-at-point

    ;; target "in" at terminal line 2 column 8.
    ;; computation must not be thrown off by the header
    (let* ((target (mistty-test-pos "in (seq"))
           (target-posn (posn-at-point target)))
      (should target-posn)
      (should
       (equal "\33[<0;9;3M"
              (mistty-test-translate-mouse
               'press 1 target-posn)))))

(mistty-deftest mistty-translate-mouse-clicks-scrolled-fully
    (:type alacritty :shell fish :selected t :turtles t)

    ;; fill scrollback
    (mistty--send-string
     mistty-proc "for i in (seq 20); echo line $i; end")
    (mistty-send-and-wait-for-prompt)

    (mistty-send-text "echo hello")

    (should (redisplay t)) ;; for posn-at-point
    (should (equal 10 (mistty--term-lines mistty--term)))

    ;; target the 2nd 'l' in echo, at column 10
    ;; on the last line of the terminal, line 9
    (let* ((target (mistty-test-pos-after "hel"))
           (target-posn (posn-at-point target)))
      (should target-posn)
      (should
       (equal "\33[<0;11;10M"
              (mistty-test-translate-mouse
               'press 1 target-posn)))))

(mistty-deftest mistty-translate-mouse-clicks-after-clear
    (:type alacritty :shell fish :selected t :turtles t)

    ;; fill scrollback
    (mistty--send-string
     mistty-proc "for i in (seq 20); echo line $i; end")
    (mistty-send-and-wait-for-prompt)

    (mistty-send-text "clear")
    (mistty-send-and-wait-for-prompt)

    (mistty-send-text "echo one")
    (mistty-send-and-wait-for-prompt)
    (mistty-send-text "echo two")

    (should (redisplay t)) ;; for posn-at-point

    ;; target "two" at column 7 line 2 of the terminal
    (let* ((target (mistty-test-pos "two"))
           (target-posn (posn-at-point target)))
      (should target-posn)
      (should
       (equal "\33[<0;8;3M"
              (mistty-test-translate-mouse
               'press 1 target-posn)))))

(mistty-deftest mistty-translate-mouse-clicks-past-eol
    (:type alacritty :shell fish :selected t :turtles t)

    (mistty-send-text "for i in a b c\necho $i\nend")

    (should (redisplay t)) ;; for posn-at-point
    (should (equal 10 (mistty--term-lines mistty--term)))

    ;; target is past "echo $i" on line 1
    (should
     (equal "\33[<0;16;2M"
            (mistty-test-translate-mouse
             'press 1 (posn-at-x-y 15 1)))))

(mistty-deftest mistty-translate-mouse-clicks-past-eob
    (:type alacritty :shell fish :selected t :turtles t)

    (mistty-send-text "echo one")
    (mistty-send-and-wait-for-prompt)
    (mistty-send-text "echo two")
    (mistty-send-and-wait-for-prompt)
    (mistty-send-text "echo three")

    (should (redisplay t)) ;; for posn-at-point
    (should (equal 10 (mistty--term-lines mistty--term)))
    (should (equal 5 (count-lines (window-start) (point))))

    ;; target is past EOB, but still on the terminal
    (should
     (equal "\33[<0;11;9M"
            (mistty-test-translate-mouse
             'press 1 (posn-at-x-y 10 8)))))

(mistty-deftest mistty-translate-mouse-clicks-past-eob-scrolled
    (:type alacritty :shell fish :selected t :turtles t)

    ;; fill scrollback
    (mistty--send-string
     mistty-proc "for i in (seq 20); echo line $i; end")
    (mistty-send-and-wait-for-prompt)

    ;; go back to terminal top
    (mistty-send-text "clear")
    (mistty-send-and-wait-for-prompt)

    ;; write something but don't fill the screen
    (mistty-send-text "echo one")
    (mistty-send-and-wait-for-prompt)
    (mistty-send-text "echo two")

    (should (redisplay t)) ;; for posn-at-point
    (should (equal 10 (mistty--term-lines mistty--term)))
    (should (equal 3 (count-lines (window-start) (point))))

    ;; target is past EOB, but still on the terminal
    (should
     (equal "\33[<0;11;9M"
            (mistty-test-translate-mouse
             'press 1 (posn-at-x-y 10 8)))))

(mistty-deftest mistty-translate-mouse-clicks-wide-chars
    (:type alacritty :shell fish :selected t :turtles t)

    (mistty--send-string mistty-proc "echo '✅ OK'")
    (mistty-wait-for-output :str "OK")

    (should (redisplay t)) ;; for posn-at-point
    (should (equal 10 (mistty--term-lines mistty--term)))

    ;; target is the closing quote after OK, past the wide char, which
    ;; takes 2 column. It is at column 13.
    (let* ((target (mistty-test-pos-after "OK"))
           (target-posn (posn-at-point target)))
      (should target-posn)
      (should
       (equal "\33[<0;14;1M"
              (mistty-test-translate-mouse
               'press 1 target-posn)))))

(mistty-deftest mistty-move-cursor-with-click-prompt
    (:type alacritty :shell fish :selected t :turtles t)

    (mistty-send-text "echo one")
    (mistty-send-and-wait-for-prompt)
    (mistty-send-text "for i in (seq 10)\necho $i\n end")

    (should (redisplay t)) ;; for posn-at-point

    ;; target "$i"
    (let* ((target (mistty-test-pos "$i"))
           (target-posn (posn-at-point target)))
      (should target-posn)

      (execute-kbd-macro (vector `(down-mouse-1 ,target-posn 1)
                                 `(mouse-1 ,target-posn 1)))

      (mistty-wait-for-output
       :test (lambda ()
               (looking-at-p "$i")))

      (should (equal (concat "$ echo one\n"
                             "one\n"
                             "$ for i in (seq 10)\n"
                             "      echo <>$i\n"
                             "   end")
                     (mistty-test-content :show (mistty-cursor))))))

(mistty-deftest mistty-move-cursor-with-click-fullscreen
    (:type alacritty :selected t :turtles t)

  ;; Start Emacs as a convenient fullscreen app that supports mouse
  ;; that we know is installed.

  (mistty--send-string
   mistty-proc
   (concat (expand-file-name invocation-name invocation-directory)
           " -nw -Q -eval '(xterm-mouse-mode)'"))
  (mistty-send-command)
  (mistty-wait-for-output :str "scratch")
  (mistty--send-string mistty-proc "This is Emacs!")
  (mistty-wait-for-output :str "Emacs!")
  (let* ((target (mistty-test-pos "is Emacs!"))
         (target-posn (posn-at-point target)))
    (should target-posn)

    (execute-kbd-macro (vector `(down-mouse-1 ,target-posn 1)
                               `(mouse-1 ,target-posn 1)))

    (mistty-wait-for-output
     :test (lambda ()
             (looking-at-p "is Emacs!")))))

(mistty-deftest mistty-mouse-1-click-moves-to-cursor
    (:type alacritty :shell fish :selected t :turtles t)

  (mistty-send-text "echo one")
  (mistty-send-and-wait-for-prompt)
  (mistty-send-text "for i in (seq 10)\necho $i\n end")

  ;; go outside of the terminal zone
  (mistty-test-goto "echo one")

  (let ((buf (current-buffer))
        (left-win (selected-window))
        (right-win (split-window-horizontally)))
    (set-window-buffer right-win (scratch-buffer))
    (set-window-buffer left-win buf)
    (select-window left-win)
    (set-buffer buf)

    (should (redisplay t)) ;; for posn-at-point

    ;; target "$i" in the left window
    (let* ((target-posn (posn-at-point
                         (mistty-test-pos "$i"))))
      (should target-posn)

      (select-window right-win)
      (execute-kbd-macro (vector `(down-mouse-1 ,target-posn 1)
                                 `(mouse-1 ,target-posn 1))))

    (mistty-wait-for-output
     :proc mistty-proc
     :test (lambda ()
             (with-current-buffer buf
               (looking-at-p "$i"))))

    ;; clicking should have selected the window
    (should (eq (selected-window) left-win))

    ;; clicking should have moved the point back into the terminal
    ;; zone, tracking the cursor, so now point and cursor are both on
    ;; $i.
    (should
     (equal (concat "$ echo one\n"
                    "one\n"
                    "$ for i in (seq 10)\n"
                    "      echo <><1>$i\n"
                    "   end")
            (with-current-buffer buf
              (mistty-test-content
               :show (list (point) (mistty-cursor))))))))

(mistty-deftest mistty-mouse-drag-fullscreen-mark
    (:type alacritty :selected t :turtles t :term-size '(60 . 20))
  (let ((buf (current-buffer)))
    (delete-other-windows)
    (mistty--send-string
     mistty-proc
     (concat (expand-file-name invocation-name invocation-directory)
             " -nw -Q -eval '"
             "(progn "
             "  (setq initial-scratch-message \"\")"
             "  (menu-bar-mode -1)"
             "  (xterm-mouse-mode))'"))
    (mistty-send-command)
    (mistty-wait-for-output :str "*scratch*")
    (mistty--send-string mistty-proc "This is Emacs! Yeah!")
    (mistty-wait-for-output :str "Emacs!")

    (let ((word-beg-posn (posn-at-point (mistty-test-pos "is Emacs!")))
          (word-end-posn (posn-at-point (mistty-test-pos-after "is Emacs"))))
      (should word-beg-posn)
      (should word-end-posn)

      (ert-simulate-keys (vector `(drag-mouse-1 ,word-beg-posn ,word-end-posn))
        (mistty-report-mouse-event `(down-mouse-1 ,word-beg-posn)))

      ;; This should have set the mark and moved the pointer.
      ;; Highlight that with [].
      (mistty--send-string mistty-proc "]\C-x\C-x[")
      (mistty-wait-for-output :str "[")

      (turtles-with-grab-buffer (:buf buf)
        (should (equal "This [is Emacs]! Yeah!"
                       (mistty-test-content :end (pos-eol))))))))

(mistty-deftest mistty-mouse-drag-mark-event-conversion
    (:type alacritty :selected t :turtles t :term-size '(60 . 20))
  (let ((buf (current-buffer)))
    (delete-other-windows)
    (mistty--send-string
     mistty-proc
     (concat (expand-file-name invocation-name invocation-directory)
             " -nw -Q -eval '"
             "(progn "
             "  (setq initial-scratch-message \"\")"
             "  (menu-bar-mode -1)"
             "  (xterm-mouse-mode))'"))
    (mistty-send-command)
    (mistty-wait-for-output :str "*scratch*")
    (mistty--send-string mistty-proc "This is Emacs! Yeah!")
    (mistty-wait-for-output :str "Emacs!")

    ;; Send the even through the terminal, to make sure that event
    ;; conversion actually happens. When Emacs is running in a
    ;; terminal, it lets raw mouse event through to read-event. We
    ;; don't want that. This test makes sure it doesn't happen.
    (turtles-interaction
      :mouse-ev-list (turtles-mouse-selection
                      (turtles-coords "is Emacs" :at 'beginning)
                      (turtles-coords "is Emacs" :at 'end)
                      :steps 2))

    ;; The mouse should have set the mark and moved the pointer.
    ;; Highlight that with [] so we can test it.
    (mistty--send-string mistty-proc "]\C-x\C-x[")
    (mistty-wait-for-output :str "[")
    (turtles-with-grab-buffer (:buf buf)
      (should
       (equal "This [is Emacs]! Yeah!"
              (mistty-test-content :end (pos-eol)))))))

(mistty-deftest mistty-mouse-drag-fullscreen-window-above
    (:type alacritty :selected t :turtles t :term-size '(60 . 10))
  (let ((buf (current-buffer)))
    (mistty--send-string
     mistty-proc
     (concat (expand-file-name invocation-name invocation-directory)
             " -nw -Q -eval '"
             "(progn "
             "  (setq initial-scratch-message \"\")"
             "  (menu-bar-mode -1)"
             "  (xterm-mouse-mode))'"))
    (mistty-send-command)
    (mistty-wait-for-output :str "*scratch*")
    (mistty--send-string mistty-proc "This is Emacs! Yeah!")
    (mistty-wait-for-output :str "Emacs!")

    (let (x y)
      (turtles-with-grab-buffer (:frame t)
        (goto-char (point-min))
        (search-forward "Emacs!")
        (goto-char (match-beginning 0))
        (setq x (current-column))
        (setq y (1- (line-number-at-pos))))

      (let ((word-beg-posn (posn-at-point (mistty-test-pos-after "Emacs!")))
            (intermediate-pos (posn-at-x-y (+ x 1) (- y 1) (selected-frame)))
            (word-end-posn (posn-at-x-y x (- y 2) (selected-frame))))
        (should word-beg-posn)
        (should word-end-posn)

        ;; scroll from inside the window to above the window, in another
        ;; window. The x axis of the even should still be correct.
        (ert-simulate-keys (vector
                            `(mouse-movement ,intermediate-pos)
                            `(drag-mouse-1 ,word-beg-posn ,word-end-posn))
          (mistty-report-mouse-event `(down-mouse-1 ,word-beg-posn)))

        ;; This should have set the mark and moved the pointer.
        ;; Highlight that with [].
        (mistty--send-string mistty-proc "]\C-x\C-x[")
        (mistty-wait-for-output :str "[")

        (turtles-with-grab-buffer (:buf buf)
          (should (equal "This is ]Emacs![ Yeah!"
                         (mistty-test-content :end (pos-eol)))))))))

(mistty-deftest mistty-mouse-drag-fullscreen-window-same-buffer
    (:type alacritty :selected t :turtles t :term-size '(60 . 10))
  (let ((buf (current-buffer)))
    (delete-other-windows)
    (split-window-vertically)

    (mistty--send-string
     mistty-proc
     (concat (expand-file-name invocation-name invocation-directory)
             " -nw -Q -eval '"
             "(progn "
             "  (setq initial-scratch-message \"\")"
             "  (menu-bar-mode -1)"
             "  (xterm-mouse-mode))'"))
    (mistty-send-command)
    (mistty-wait-for-output :str "*scratch*")
    (mistty--send-string mistty-proc "This is Emacs! Yeah!\C-mThis buffer has two lines.")
    (mistty-wait-for-output :str "two lines.")

    (let (x y)
      (turtles-with-grab-buffer (:frame t)
        (goto-char (point-min))
        (search-forward "Emacs!")
        (goto-char (match-beginning 0))
        (setq x (current-column))
        (setq y (1- (line-number-at-pos))))

      (let ((word-beg-posn (posn-at-x-y x y (selected-frame)))
            (on-menu-pos (posn-at-x-y (+ x 2) (+ y 5) (selected-frame)))
            (word-end-posn (posn-at-x-y (+ x 5) (+ y 13) (selected-frame))))
        (should word-beg-posn)
        (should on-menu-pos)
        (should word-end-posn)

        ;; scroll from inside the window to below the window, in
        ;; another window that's showing the same buffer. It should
        ;; not confuse mistty-report-mouse-event. Everything in the
        ;; buffer should be selected.
        (ert-simulate-keys (vector
                            `(mouse-movement ,on-menu-pos)
                            `(drag-mouse-1 ,word-beg-posn ,word-end-posn))
          (mistty-report-mouse-event `(down-mouse-1 ,word-beg-posn)))

        ;; This should have set the mark and moved the pointer.
        ;; Highlight that with [].
        (mistty--send-string mistty-proc "]\C-x\C-x[")
        (mistty-wait-for-output :str "[")

        (turtles-with-grab-buffer (:buf buf)
          (should (equal "This is [Emacs! Yeah!\nThis buffer has two lines.]"
                         (mistty-test-content :end (pos-eol 2)))))))))

(mistty-deftest mistty-mouse-drag-fullscreen-window-above-menu
    (:type alacritty :selected t :turtles t :term-size '(60 . 10))
  (let ((buf (current-buffer)))
    (delete-other-windows)

    (mistty--send-string
     mistty-proc
     (concat (expand-file-name invocation-name invocation-directory)
             " -nw -Q -eval '"
             "(progn "
             "  (setq initial-scratch-message \"\")"
             "  (menu-bar-mode)" ;; for once we want a menu bar
             "  (xterm-mouse-mode))'"))
    (mistty-send-command)
    (mistty-wait-for-output :str "*scratch*")
    (mistty--send-string mistty-proc "This is Emacs! Yeah!")
    (mistty-wait-for-output :str "Yeah!")

    (let (x y)
      (turtles-with-grab-buffer (:frame t)
        (goto-char (point-min))
        (search-forward "Emacs!")
        (goto-char (match-beginning 0))
        (setq x (current-column))
        (setq y (1- (line-number-at-pos))))

      (let ((word-beg-posn (posn-at-x-y x y (selected-frame)))
            (on-menu-pos (posn-at-x-y (+ x 5) 0 (selected-frame)))
            (word-end-posn (posn-at-x-y (+ x 5) y (selected-frame))))
        (should word-beg-posn)
        (should on-menu-pos)
        (should word-end-posn)

        ;; on-menu-pos is not in any window. This should not confuse
        ;; mistty-report-mouse-event.
        (ert-simulate-keys (vector
                            `(mouse-movement ,on-menu-pos)
                            `(drag-mouse-1 ,word-beg-posn ,word-end-posn))
          (mistty-report-mouse-event `(down-mouse-1 ,word-beg-posn)))

        ;; This should have set the mark and moved the pointer.
        ;; Highlight that with [].
        (mistty--send-string mistty-proc "]\C-x\C-x[")
        (mistty-wait-for-output :str "[")

        (turtles-with-grab-buffer (:buf buf)
          (goto-char (point-min))
          (should (equal "This is [Emacs]! Yeah!"
                         (mistty-test-content :start (pos-bol 2)
                                              :end (pos-eol 2)))))


        ;; if we instead end on the menu, nothing gets selected, but
        ;; mistty-report-mouse-event doesn't fail either.
        (ert-simulate-keys (vector
                            `(mouse-movement ,word-end-posn)
                            `(drag-mouse-1 ,word-beg-posn ,on-menu-pos))
          (mistty-report-mouse-event `(down-mouse-1 ,word-beg-posn)))

        (mistty--send-string mistty-proc ">\C-x\C-x<")
        (mistty-wait-for-output :str ">")

        ;; Nothing is actually selected. Note that the actual position
        ;; of the point changes between Emacs versions.
        (turtles-with-grab-buffer (:buf buf)
          (goto-char (point-min))
          (should (string-match "<>" (mistty-test-content))))))))

(mistty-deftest mistty-test-mwheel-keymap (:selected t :type alacritty)
  (let ((check-mwheel-bindings
         (lambda (expected)
           (let ((map (overlay-get mistty--sync-ov 'keymap)))
             (dolist (key '([wheel-up] [wheel-down] [wheel-left] [wheel-right]
                            [mouse-4] [mouse-5] [mouse-6] [mouse-7]))
               (should (eq expected (lookup-key map key))))))))
    (funcall check-mwheel-bindings nil)

    (mistty-send-text "printf '\\e[?1000h'") ; report clicks
    (mistty-send-and-wait-for-prompt)
    (funcall check-mwheel-bindings #'mistty-report-mwheel-event)
    (should (eq #'mistty-report-mouse-event
                (lookup-key (overlay-get mistty--sync-ov 'keymap) [down-mouse-1])))

    (mistty-toggle-mouse)
    (funcall check-mwheel-bindings nil)

    (mistty-toggle-mouse)
    (funcall check-mwheel-bindings #'mistty-report-mwheel-event)

    (let ((mistty-allow-mwheel-support nil))
      (mistty--update-secondary-mode-map)
      (funcall check-mwheel-bindings nil)
      (should (eq #'mistty-report-mouse-event
                  (lookup-key (overlay-get mistty--sync-ov 'keymap) [down-mouse-1]))))

    (mistty-send-text "printf '\\e[?1000l'") ; don't report clicks
    (mistty-send-and-wait-for-prompt)
    (funcall check-mwheel-bindings nil)))

(mistty-deftest mistty-test-mwheel-pixel-delta-y
    (:type alacritty :shell fish :selected t :turtles t)
  (mistty-send-text "echo hello")
  (should (redisplay t))

  (let* ((target (mistty-test-pos-after "ech"))
         (target-posn (posn-at-point target))
         (sent nil))
    (should target-posn)

    (pcase-dolist (`(,delta-y ,expect-sent ,expect-pending)
                   '((4 nil 4)
                     (7 ("\33[<65;6;1M") 1)
                     (25 ("\33[<65;6;1M" "\33[<65;6;1M") 6)
                     (-9 nil -3)
                     (-9 ("\33[<64;6;1M") -2)))
        (mistty-log "delta-y: %s" delta-y)
        (cl-letf* (((symbol-function 'process-send-string)
                    (let ((orig-func (symbol-function 'process-send-string))
                          (this-proc mistty-proc))
                      (lambda (proc str)
                        (if (eq this-proc proc)
                            (push str sent)
                          (funcall orig-func proc str)))))
                   ((symbol-function 'default-line-height)
                    (lambda () 10)))
          (mistty-report-mwheel-event (list
                                       (if (< delta-y 0) 'wheel-up 'wheel-down)
                                       target-posn
                                       1 ; clicks
                                       0 ; lines
                                       (cons 0 delta-y)))
          (should (equal expect-sent sent))
          (setq sent nil)

          (should (equal expect-pending mistty--mwheel-pending-y))))))

(mistty-deftest mistty-test-mwheel-pixel-delta-x
    (:type alacritty :shell fish :selected t :turtles t)
  (mistty-send-text "echo hello")
  (should (redisplay t))

  (let* ((target (mistty-test-pos-after "ech"))
         (target-posn (posn-at-point target))
         (sent nil))
    (should target-posn)

    (pcase-dolist (`(,delta-x ,expect-sent ,expect-pending)
                   '((4 nil 4)
                     (7 ("\33[<67;1;1M") 1)
                     (25 ("\33[<67;1;1M" "\33[<67;1;1M") 6)
                     (-9 nil -3)
                     (-9 ("\33[<66;1;1M") -2)))
        (mistty-log "delta-x: %s" delta-x)
        (cl-letf* (((symbol-function 'process-send-string)
                    (let ((orig-func (symbol-function 'process-send-string))
                          (this-proc mistty-proc))
                      (lambda (proc str)
                        (if (eq this-proc proc)
                            (push str sent)
                          (funcall orig-func proc str)))))
                   ((symbol-function 'default-font-width)
                    (lambda () 10)))
          (mistty-report-mwheel-event (list
                                       (if (< delta-x 0) 'wheel-left 'wheel-right)
                                       target-posn
                                       1 ; clicks
                                       0 ; lines
                                       (cons delta-x 0)))
          (should (equal expect-sent sent))
          (setq sent nil)

          (should (equal expect-pending mistty--mwheel-pending-x))))))

(mistty-deftest mistty-test-mwheel-lines (:type alacritty :shell fish :selected t :turtles 1)
  (mistty-send-text "echo hello")
  (should (redisplay t))

  (let* ((target (mistty-test-pos-after "ech"))
         (target-posn (posn-at-point target))
         (sent nil))
    (should target-posn)

    (cl-letf (((symbol-function 'process-send-string)
               (let ((orig-func (symbol-function 'process-send-string))
                     (this-proc mistty-proc))
                 (lambda (proc str)
                   (if (eq this-proc proc)
                       (push str sent)
                     (funcall orig-func proc str)))))
              ((symbol-function 'default-line-height)
               (lambda () 10)))
      (mistty-report-mwheel-event `(wheel-up ,target-posn 1 1 (0 . -2)))
      (should (equal '("\33[<64;6;1M") (nreverse sent))))))

(mistty-deftest mistty-test-mwheel-forward-mouse-ev
    (:type alacritty :shell fish :selected t :turtles t)
  (mistty-send-text "echo hello")
  (should (redisplay t))

  (let* ((target (mistty-test-pos-after "ech"))
         (target-posn (posn-at-point target))
         (sent nil))
    (should target-posn)

    (cl-letf (((symbol-function 'process-send-string)
               (let ((orig-func (symbol-function 'process-send-string))
                     (this-proc mistty-proc))
                 (lambda (proc str)
                   (if (eq this-proc proc)
                       (push str sent)
                     (funcall orig-func proc str))))))
      (mistty-report-mwheel-event `(mouse-4 ,target-posn 1))
      (should (equal '("\33[<64;6;1M") (nreverse sent)))
      (setq sent nil)

      (mistty-report-mwheel-event `(mouse-5 ,target-posn 1))
      (should (equal '("\33[<65;6;1M") (nreverse sent)))
      (setq sent nil))))

(mistty-deftest mistty-test-mwheel-fullscreen
    (:type alacritty :selected t :turtles t :term-size '(60 . 15))
  (let ((buf (current-buffer)))
    (delete-other-windows)
    (mistty--send-string
     mistty-proc
     (concat (expand-file-name invocation-name invocation-directory)
             " -nw -Q -eval '"
             "(progn "
             "  (setq initial-scratch-message \"\")"
             "  (menu-bar-mode -1)"
             "  (xterm-mouse-mode)"
             "  (mouse-wheel-mode 1)"
             "  (dotimes (i 40) (insert (format \"line %02d\\n\" (1+ i))))"
             "  (goto-char (point-min)))'"))
    (mistty-send-command)
    (mistty-wait-for-output :str "*scratch*")
    (mistty-wait-for-output
     :test (lambda ()
             (and mistty--mouse-reporting
                  (save-excursion
                    (goto-char mistty-sync-marker)
                    (search-forward "line 01" nil t)))))

    (turtles-with-grab-buffer (:buf buf)
      (goto-char (point-min))
      (should (search-forward "line 01" nil t)))

    ;; scroll down
    (turtles-interaction
      :mouse-ev 'down-mouse-5 (turtles-coords "line 01")
      (mistty-wait-for-output
       :test (lambda ()
               (with-current-buffer buf
                 (save-excursion
                   (goto-char mistty-sync-marker)
                   (not (search-forward "line 01" nil t)))))))

    (turtles-with-grab-buffer (:buf buf)
      (goto-char (point-min))
      (should-not (search-forward "line 01" nil t)))

    ;; scroll up
    (turtles-interaction
      :mouse-ev 'down-mouse-4 (turtles-coords "line")
      (mistty-wait-for-output
       :test (lambda ()
               (with-current-buffer buf
                 (save-excursion
                   (goto-char mistty-sync-marker)
                   (search-forward "line 01" nil t))))))))

(mistty-deftest mistty-test-mwheel-disabled
    (:type alacritty :selected t :turtles t :term-size '(60 . 15))
  (let ((mistty-allow-mwheel-support nil))
    (delete-other-windows)
    (mistty--send-string
     mistty-proc
     (concat (expand-file-name invocation-name invocation-directory)
             " -nw -Q -eval '"
             "(progn "
             "  (setq initial-scratch-message \"\")"
             "  (menu-bar-mode -1)"
             "  (xterm-mouse-mode)"
             "  (mouse-wheel-mode 1)"
             "  (dotimes (i 40) (insert (format \"line %02d\\n\" (1+ i))))"
             "  (goto-char (point-min)))'"))
    (mistty-send-command)
    (mistty-wait-for-output :str "*scratch*")
    (mistty-wait-for-output
     :test (lambda ()
             (and mistty--mouse-reporting
                  (save-excursion
                    (goto-char mistty-sync-marker)
                    (search-forward "line 01" nil t)))))

    ;; translated to wheel-down, which should hide line 01 - if it
    ;; weren't discarded.
    (turtles-interaction
      :mouse-ev 'down-mouse-5 (turtles-coords "line 01"))

    ;; To make sure the mouse even has been processed, add a key press
    ;; and wait until it has been processed.
    (mistty--send-string mistty-proc "X")
    (mistty-wait-for-output :str "X" :cursor-at-end t)

    ;; If the wheel event had been sent, it would have hidden line 01 and
    ;; the X would have appeared before line 02
    (should (equal "Xline 01"
                   (mistty-test-content
                    :start (mistty--bol (mistty-cursor))
                    :end (mistty--eol (mistty-cursor)))))))

(mistty-deftest mistty-test-mouse-motion-keymap (:selected t :type alacritty)
  (let ((motion-binding
         (lambda ()
           (lookup-key (overlay-get mistty--sync-ov 'keymap) [mouse-movement]))))
    (should-not (funcall motion-binding))
    (should-not track-mouse)

    ;; click and drag modes do not enable motion map or track-mouse
    (mistty-send-text "printf '\\e[?1000h'")
    (mistty-send-and-wait-for-prompt)
    (should-not (funcall motion-binding))
    (should-not track-mouse)

    (mistty-send-text "printf '\\e[?1002h'")
    (mistty-send-and-wait-for-prompt)
    (should-not (funcall motion-binding))
    (should-not track-mouse)

    ;; motion mode enables motion map and sets track-mouse to 'dragging
    (mistty-send-text "printf '\\e[?1003h'")
    (mistty-send-and-wait-for-prompt)
    (should (eq #'mistty-report-motion-event (funcall motion-binding)))
    (should (eq 'dragging track-mouse))

    ;; toggling mouse reporting off disables both
    (mistty-toggle-mouse)
    (should-not (funcall motion-binding))
    (should-not track-mouse)

    ;; toggling mouse reporting back on re-enables both
    (mistty-toggle-mouse)
    (should (eq #'mistty-report-motion-event (funcall motion-binding)))
    (should (eq 'dragging track-mouse))

    ;; disabling motion mode disables both
    (mistty-send-text "printf '\\e[?1003l\\e[?1002l\\e[?1000l'")
    (mistty-send-and-wait-for-prompt)
    (should-not (funcall motion-binding))
    (should-not track-mouse)))

(mistty-deftest mistty-test-mouse-reporting-secondary-modes
    (:selected t :type alacritty)
  (let ((check-mouse-active
         (lambda (active)
           (let ((map (overlay-get mistty--sync-ov 'keymap)))
             (if active
                 (progn
                   (should (eq #'mistty-report-mouse-event
                               (lookup-key map [down-mouse-1])))
                   (should (eq #'mistty-report-mouse-event
                               (lookup-key map [mouse-1])))
                   (should (eq #'mistty-report-mwheel-event
                               (lookup-key map [wheel-up])))
                   (should (eq #'mistty-report-motion-event
                               (lookup-key map [mouse-movement])))
                   (should (eq 'dragging track-mouse)))
               (should-not (when map (lookup-key map [down-mouse-1])))
               (should-not (when map (lookup-key map [mouse-1])))
               (should-not (when map (lookup-key map [wheel-up])))
               (should-not (when map (lookup-key map [mouse-movement])))
               (should-not track-mouse))))))

    (mistty-send-text "printf '\\e[?1003h'")
    (mistty-send-and-wait-for-prompt)

    ;; prompt
    (should (eq 'prompt (mistty--secondary-mode)))
    (funcall check-mouse-active t)

    ;; off
    (mistty-report-long-running-command 'test t)
    (should (eq 'off (mistty--secondary-mode)))
    (funcall check-mouse-active nil)
    (should-not (overlay-get mistty--sync-ov 'keymap))
    (mistty-report-long-running-command 'test nil)
    (should (eq 'prompt (mistty--secondary-mode)))

    ;; special-prompt
    (mistty-send-key 1 (kbd "C-r"))
    (mistty-wait-for-output :str "reverse-i-search" :start mistty-sync-marker)
    (should (eq 'special-prompt (mistty--secondary-mode)))
    (funcall check-mouse-active t)
    (mistty-send-key 1 (kbd "ESC"))
    (mistty-wait-for-output :str "$ " :cursor-at-end t :start mistty-sync-marker)
    (should (eq 'prompt (mistty--secondary-mode)))

    ;; running
    (mistty--send-string mistty-proc "read -p 'WAIT'\n")
    (mistty-wait-for-output :str "WAIT" :start mistty-sync-marker)
    (should (eq 'running (mistty--secondary-mode)))
    (funcall check-mouse-active t)
    (mistty--send-string mistty-proc "\n")
    (mistty-wait-for-output :test (lambda () (eq 'prompt (mistty--secondary-mode))))
    (should (eq 'prompt (mistty--secondary-mode)))

    ;; full
    (mistty--send-string mistty-proc "printf '\\e[?1049h'; read -p 'FS'; printf '\\e[?1049l'\n")
    (mistty-wait-for-output :start (point-min) :regexp "^FS")
    (should (eq 'full (mistty--secondary-mode)))
    (funcall check-mouse-active t)
    (mistty--send-string mistty-proc "\n")
    (mistty-wait-for-output :test (lambda () (eq 'prompt (mistty--secondary-mode))))
    (should (eq 'prompt (mistty--secondary-mode)))

    ;; dead
    (mistty-send-text "exit")
    (mistty-send-command)
    (mistty-wait-for-output :test (lambda () (null mistty-proc)))
    (should (eq 'dead (mistty--secondary-mode)))
    (funcall check-mouse-active nil)))

(mistty-deftest mistty-test-mouse-motion-events
    (:type alacritty :selected t :turtles t)
  (mistty-send-text "echo scrollback")
  (mistty-send-and-wait-for-prompt)
  (mistty-send-text "printf '\\e[?1003h\\e[?1006h'")
  (mistty-send-and-wait-for-prompt)
  (mistty-send-text "echo hello")
  (should (redisplay t))

  (let* ((scrollback-pos (mistty-test-pos "scrollback"))
         (pos1 (mistty-test-pos "echo hello"))
         (pos2 (mistty-test-pos "hello"))
         (posn1 (posn-at-point pos1))
         (posn2 (posn-at-point pos2))
         (orig-point (point))
         (sent nil))
    (should posn1)
    (should posn2)
    (should (< scrollback-pos mistty-sync-marker))
    (should (>= pos1 mistty-sync-marker))
    (should (eq 'dragging track-mouse))

    ;; [mouse-movement] is bound on mistty--sync-ov, not in scrollback
    (should-not (when-let* ((map (get-char-property scrollback-pos 'keymap)))
                  (lookup-key map [mouse-movement])))
    (should (eq #'mistty-report-motion-event
                (lookup-key (get-char-property pos1 'keymap) [mouse-movement])))

    (cl-letf (((symbol-function 'process-send-string)
               (let ((orig-func (symbol-function 'process-send-string))
                     (this-proc mistty-proc))
                 (lambda (proc str)
                   (if (eq this-proc proc)
                       (push str sent)
                     (funcall orig-func proc str))))))
      ;; Motion to pos1 sends SGR motion event with no button (35 = 32 + 3)
      (mistty-report-motion-event `(mouse-movement ,posn1))
      (should (= 1 (length sent)))
      (should (string-match-p "\\`\33\\[<35;[0-9]+;[0-9]+M\\'" (car sent)))
      ;; Motion does not move point
      (should (= orig-point (point)))

      ;; Repeated motion in the same cell is deduplicated
      (setq sent nil)
      (mistty-report-motion-event `(mouse-movement ,posn1))
      (should-not sent)

      ;; Motion to a different cell sends a new sequence
      (mistty-report-motion-event `(mouse-movement ,posn2))
      (should (= 1 (length sent)))
      (should (string-match-p "\\`\33\\[<35;[0-9]+;[0-9]+M\\'" (car sent)))

      ;; When mouse reporting is toggled off, motion is not sent
      (setq sent nil)
      (mistty-toggle-mouse)
      (mistty-report-motion-event `(mouse-movement ,posn1))
      (should-not sent)
      (mistty-toggle-mouse))))

(mistty-deftest mistty-test-mouse-motion-drag-interaction
    (:type alacritty :selected t :turtles t)
  (mistty-send-text "printf '\\e[?1003h\\e[?1006h'")
  (mistty-send-and-wait-for-prompt)
  (mistty-send-text "echo hello")
  (should (redisplay t))

  (let* ((posn1 (posn-at-point (mistty-test-pos "echo")))
         (posn2 (posn-at-point (mistty-test-pos "hello")))
         (sent nil))
    (should posn1)
    (should posn2)
    (should (eq 'dragging track-mouse))

    (cl-letf (((symbol-function 'process-send-string)
               (let ((orig-func (symbol-function 'process-send-string))
                     (this-proc mistty-proc))
                 (lambda (proc str)
                   (if (eq this-proc proc)
                       (push str sent)
                     (funcall orig-func proc str))))))
      ;; Drag while in motion mode sends press (0), button-1 motion (32), release (0m)
      ;; and keeps track-mouse as 'dragging afterwards.
      (ert-simulate-keys (vector `(mouse-movement ,posn2)
                                 `(drag-mouse-1 ,posn1 ,posn2))
        (mistty-report-mouse-event `(down-mouse-1 ,posn1)))
      (let ((events (nreverse sent)))
        (should (= 3 (length events)))
        (should (string-match-p "\\`\33\\[<0;[0-9]+;[0-9]+M\\'" (nth 0 events)))
        (should (string-match-p "\\`\33\\[<32;[0-9]+;[0-9]+M\\'" (nth 1 events)))
        (should (string-match-p "\\`\33\\[<0;[0-9]+;[0-9]+m\\'" (nth 2 events))))
      (should (eq 'dragging track-mouse))

      ;; If motion mode is disabled during a drag, track-mouse must be
      ;; cleared once the drag finishes.
      (let ((orig-read-key (symbol-function 'read-key)))
        (cl-letf (((symbol-function 'read-key)
                   (lambda (&rest args)
                     (mistty--request-mouse-reporting nil)
                     (apply orig-read-key args))))
          (ert-simulate-keys (vector `(drag-mouse-1 ,posn1 ,posn2))
            (mistty-report-mouse-event `(down-mouse-1 ,posn1)))))
      (should-not track-mouse)

      ;; If motion mode is enabled during a drag, track-mouse must
      ;; become 'dragging once the drag finishes.
      (mistty--request-mouse-reporting 'drag)
      (should-not track-mouse)
      (let ((orig-read-key (symbol-function 'read-key)))
        (cl-letf (((symbol-function 'read-key)
                   (lambda (&rest args)
                     (mistty--request-mouse-reporting 'motion)
                     (apply orig-read-key args))))
          (ert-simulate-keys (vector `(drag-mouse-1 ,posn1 ,posn2))
            (mistty-report-mouse-event `(down-mouse-1 ,posn1)))))
      (should (eq 'dragging track-mouse))

      ;; If secondary-mode becomes 'off during a drag, track-mouse
      ;; must be cleared once the drag finishes.
      (let ((orig-read-key (symbol-function 'read-key)))
        (cl-letf (((symbol-function 'read-key)
                   (lambda (&rest args)
                     (mistty-report-long-running-command 'test t)
                     (apply orig-read-key args))))
          (ert-simulate-keys (vector `(drag-mouse-1 ,posn1 ,posn2))
            (mistty-report-mouse-event `(down-mouse-1 ,posn1)))))
      (should (eq 'off (mistty--secondary-mode)))
      (should-not track-mouse)
      (mistty-report-long-running-command 'test nil)
      (should (eq 'dragging track-mouse)))))

(mistty-deftest mistty-test-mouse-motion-track-mouse-cleanup
    (:selected t :type alacritty)
  (mistty-send-text "printf '\\e[?1003h'")
  (mistty-send-and-wait-for-prompt)
  (should (eq 'dragging track-mouse))

  (mistty-send-text "exit")
  (mistty-send-command)
  (mistty-wait-for-output :test (lambda () (null mistty-proc)))
  (should-not track-mouse))

(mistty-deftest mistty-test-motion-fullscreen
    (:type alacritty :selected t :turtles t :term-size '(76 . 15))
  (delete-other-windows)
  (mistty--send-string
   mistty-proc
   (concat (expand-file-name invocation-name invocation-directory)
           " -nw -Q -eval "
           (shell-quote-argument
            (prin1-to-string
             '(progn
                (menu-bar-mode -1)
                (xterm-mouse-mode)
                (setq tooltip-delay 0.1)
                (setq tooltip-hide-delay 3600)
                (setq show-help-function (lambda (msg) (message "YEAH %s." msg)))
                (with-current-buffer (get-scratch-buffer-create)
                  (setq mode-line-format
                        (propertize (concat "This "
                                            "here "
                                            "mode line "
                                            "says things")
                                    ;; avoid matching the search strings below by accident
                                    'help-echo "I do! I do!")))
                (scratch-buffer))))))
  (mistty-send-command)
  (mistty-wait-for-output :str "This here mode line")
  (mistty-wait-for-output
   :test (lambda ()
           mistty--mouse-reporting))
  (should (equal 'motion mistty--mouse-reporting-requested))

  ;; The mode-line sometimes gets garbled on eterm. Redraw just before
  ;; computing mouse movements to work around that.
  (redraw-display)
  (mistty-wait-for-output :str "This here mode line")

  ;; If we move the mouse over modeline, Emacs displays the help
  ;; message.
  (turtles-interaction
   :mouse-ev 'mouse-movement (turtles-coords "This here" :at 'beginning)
   :mouse-ev 'mouse-movement (turtles-coords "This here" :at 'end)
   :mouse-ev 'mouse-movement (turtles-coords "This here mode line says" :at 'center)
   (mistty-wait-for-output :start mistty-sync-marker :regexp "YEAH I do!")))

(ert-deftest mistty-test-tag-lookup ()
  (let ((mistty-tag-alist-alist
         '((theme-a
            (dead . "dead-a")
            (prompt . "prompt-a"))
           (theme-b
            (dead . "dead-b")
            (prompt . "prompt-b")))))
    (let ((mistty-tag-theme 'theme-a))
      (should (equal "dead-a" (mistty--tag 'dead)))
      (should (equal "prompt-a" (mistty--tag 'prompt))))
    (let ((mistty-tag-theme 'theme-b))
      (should (equal "dead-b" (mistty--tag 'dead)))
      (should (equal "prompt-b" (mistty--tag 'prompt))))))

(mistty-deftest mistty-test-tag-nerd-icons (:features nerd-icons :shell none)
  (let* ((mistty-tag-alist-alist
          (copy-tree
           '((nerd-icons
              (dead . (nerd-icons-mdicon "nf-md-robot_dead_outline"))))))
         (mistty-tag-theme 'nerd-icons)
         (expected (nerd-icons-mdicon "nf-md-robot_dead_outline"))
         (orig-fn (symbol-function 'nerd-icons-mdicon))
         (eval-count 0))
    (cl-letf (((symbol-function 'nerd-icons-mdicon)
               (lambda (&rest args)
                 (cl-incf eval-count)
                 (apply orig-fn args))))
      ;; First call evaluates the nerd-icons form and caches the string
      (should (equal expected (mistty--tag 'dead)))
      (should (equal 1 eval-count))
      (should (equal expected
                     (alist-get 'dead (alist-get 'nerd-icons mistty-tag-alist-alist))))

      ;; Second call returns the cached string without re-evaluating
      (should (equal expected (mistty--tag 'dead)))
      (should (equal 1 eval-count)))))

(ert-deftest mistty-test-tag-invalid-theme ()
  (let ((mistty-tag-alist-alist '((theme-a (prompt . ">_"))))
        (mistty-tag-theme 'unknown-theme))
    (should-error (mistty--tag 'prompt))))

(ert-deftest mistty-test-tag-missing-or-invalid-id ()
  (let ((mistty-tag-alist-alist
         '((theme-a
            (non-string . 42)
            (non-nerd-icons . (concat "a" "b"))
            (bad-nerd-icons . (nerd-icons-mdicon "nf-md-robot_outline")))))
        (mistty-tag-theme 'theme-a))
    (should-error (mistty--tag 'missing))
    (should-error (mistty--tag 'non-string))
    (should-error (mistty--tag 'non-nerd-icons))
    (cl-letf (((symbol-function 'nerd-icons-mdicon) (lambda (&rest _) nil)))
      (should-error (mistty--tag 'bad-nerd-icons)))))

(mistty-deftest mistty-test-toggle-mouse (:selected t :type alacritty)
  (let ((mistty-prompt-map (make-sparse-keymap "prompt"))
        (mistty--report-click-map (make-sparse-keymap "mouse")))
    (should-error (mistty-toggle-mouse) :type 'user-error)

    (mistty-send-text "printf '\\e[?1000h'")
    (mistty-send-and-wait-for-prompt)
    (should (eq t mistty--mouse-reporting))
    (should (eq 'click mistty--mouse-reporting-requested))

    (mistty-toggle-mouse)
    (should-not mistty--mouse-reporting)
    (should (eq 'click mistty--mouse-reporting-requested))

    (mistty-toggle-mouse)
    (should (eq t mistty--mouse-reporting))
    (should (eq 'click mistty--mouse-reporting-requested))

    (mistty-send-text "printf '\\e[?1000l'")
    (mistty-send-and-wait-for-prompt)
    (should-not mistty--mouse-reporting)
    (should-not mistty--mouse-reporting-requested)
    (should-error (mistty-toggle-mouse) :type 'user-error)))

(mistty-deftest mistty-test-click-events-mixed-with-terminal-modes
                (:selected t :type alacritty :shell fish)
  (let ((mistty-prompt-map (make-sparse-keymap "prompt"))
        (mistty--report-click-map (make-sparse-keymap "mouse")))
    ;; fish prompt automatically sets click_events=1 via OSC 133 this
    ;; test makes sure that the terminal enabling or disabling mouse
    ;; reporting won't interfere with that.
    (should (eq t mistty--mouse-reporting))
    (should (eq 'click mistty--mouse-reporting-requested))
    (should-not (mistty--term-mouse-reporting mistty--term))

    (mistty-toggle-mouse)
    (should-not mistty--mouse-reporting)
    (should (eq 'click mistty--mouse-reporting-requested))

    (mistty-toggle-mouse)
    (should (eq t mistty--mouse-reporting))
    (should (eq 'click mistty--mouse-reporting-requested))

    ;; click
    (mistty-send-text "printf '\\e[?1000h'")
    (mistty-send-and-wait-for-prompt)
    (should (eq t mistty--mouse-reporting))
    (should (eq 'click mistty--mouse-reporting-requested))
    (should (eq 'click (mistty--term-mouse-reporting mistty--term)))

    ;; drag
    (mistty-send-text "printf '\\e[?1002h'")
    (mistty-send-and-wait-for-prompt)
    (should (eq t mistty--mouse-reporting))
    (should (eq 'drag mistty--mouse-reporting-requested))
    (should (eq 'drag (mistty--term-mouse-reporting mistty--term)))

    ;; motion
    (mistty-send-text "printf '\\e[?1003h'")
    (mistty-send-and-wait-for-prompt)
    (should (eq t mistty--mouse-reporting))
    (should (eq 'motion mistty--mouse-reporting-requested))
    (should (eq 'motion (mistty--term-mouse-reporting mistty--term)))

    ;; disable
    (mistty-send-text "printf '\\e[?1003l\\e[?1002l\\e[?1000l'")
    (mistty-send-and-wait-for-prompt)
    (should-not (mistty--term-mouse-reporting mistty--term))
    (should (eq t mistty--mouse-reporting))
    (should (eq 'click mistty--mouse-reporting-requested))

    (mistty-toggle-mouse)
    (should-not mistty--mouse-reporting)
    (should (eq 'click mistty--mouse-reporting-requested))

    (mistty-toggle-mouse)
    (should (eq t mistty--mouse-reporting))
    (should (eq 'click mistty--mouse-reporting-requested))))

(mistty-deftest mistty-test-disallow-mouse-reporting (:selected t :type alacritty)
  (let ((mistty-allow-mouse-reporting nil))
    (should-error (mistty-toggle-mouse) :type 'user-error)

    (mistty-send-text "printf '\\e[?1000h'")
    (mistty-send-and-wait-for-prompt)
    (should-not mistty--mouse-reporting)
    (should (eq 'click mistty--mouse-reporting-requested))

    (mistty-toggle-mouse)
    (should (eq t mistty--mouse-reporting))

    ;; Changing the value of mistty--mouse-reporting-requested doesn't
    ;; clear mistty--mouse-reporting if it was set.
    (mistty-send-text "printf '\\e[?1002h'")
    (mistty-send-and-wait-for-prompt)
    (should (eq 'drag mistty--mouse-reporting-requested))
    (should (eq t mistty--mouse-reporting))

    (mistty-toggle-mouse)
    (should-not mistty--mouse-reporting)

    (mistty-toggle-mouse)
    (should (eq t mistty--mouse-reporting))

    ;; Disabling mouse reporting not only clears
    ;; mistty--mouse-reporting-requested, but also resets
    ;; mistty--mouse-reporting if it is set.
    (mistty-send-text "printf '\\e[?1002l\\e[?1000l'")
    (mistty-send-and-wait-for-prompt)
    (should-not mistty--mouse-reporting-requested)
    (should-not mistty--mouse-reporting)))

(mistty-deftest mistty-test-mode-line-mouse (:selected t :type alacritty :turtles t)
  (mistty-test-rename-buffer "test-mode-line")

  ;; initial state
  (turtles-with-grab-buffer (:mode-line (selected-window))
    (should (equal
             (mistty-test-trim-mode-line
              "-UUU:**- F1  test-mode-line   All  (misTTY >_) ---------------------------------")
             (mistty-test-trim-mode-line))))

  ;; mouse reporting requested and enabled
  (mistty-send-text "printf '\\e[?1000h'")
  (mistty-send-and-wait-for-prompt)
  (turtles-with-grab-buffer (:mode-line (selected-window))
    (should (equal
             (mistty-test-trim-mode-line
              "-UUU:**- F1  test-mode-line   All  (misTTY >_ ▮) -------------------------------")
             (mistty-test-trim-mode-line))))

  ;; mouse reporting requested and disabled
  (mistty-toggle-mouse)
  (turtles-with-grab-buffer (:mode-line (selected-window))
    (should (equal
             (mistty-test-trim-mode-line
              "-UUU:**- F1  test-mode-line   All  (misTTY >_ ▯) -------------------------------")
             (mistty-test-trim-mode-line))))

  ;; mouse reporting re-enabled
  (mistty-toggle-mouse)
  (turtles-with-grab-buffer (:mode-line (selected-window))
    (should (equal
             (mistty-test-trim-mode-line
              "-UUU:**- F1  test-mode-line   All  (misTTY >_ ▮) -------------------------------")
             (mistty-test-trim-mode-line)))))

(mistty-deftest mistty-test-mode-menu (:selected t :turtles t :type alacritty)
  (menu-bar-mode)
  (turtles-interaction
    :mouse-ev 'mouse-1 (turtles-coords "MisTTY" :menu-bar t)
    (turtles-with-grab-buffer (:menu t)
      (should
       (equal
        (mistty-test-trim-menu
         " MisTTY >\n"
         "     Clear                        C-c C-l\n"
         "     Yank                         C-c C-y\n"
         "     Exit Command\n"
         " ----------------------------------------\n"
         "     Prev Output                  C-c C-p\n"
         "     Next Output                  C-c C-n\n"
         "     New Buffer With Output       C-c C-r\n"
         " ----------------------------------------\n"
         " (*) Prompt Keymap                C-c C-k\n"
         " ( ) Fullscreen Keymap            C-c C-k\n"
         "     Capture Keyboard             C-c C-q\n"
         " ----------------------------------------\n"
         "     Set Terminal Size\n"
         "     Fit Terminal to Window       C-c C-f\n"
         " [ ] Terminal Size Tracks Window  C-c C-t\n"
         " ----------------------------------------\n"
         "     About")
        (mistty-test-content))))

    ;; close menu
    :keys "C-g"))

(mistty-deftest mistty-test-mode-menu-fullscreen (:selected t :turtles t :type alacritty)
  (menu-bar-mode)

  ;; make sure there's something in scrollback for "Go To Scrollback"
  (mistty-send-text "echo scrollback")
  (mistty-send-and-wait-for-prompt)

  ;; turn terminal fullscreen
  (mistty--send-string
   mistty-proc "printf '\\e[?1049h'; read -p 'FS'; printf '\\e[?1049lPROMPT\\n'")
  (mistty-send-command)
  (mistty-wait-for-output :start (point-min) :regexp "^FS")
  (should mistty-fullscreen)
  (mistty-goto-cursor)

  ;; make sure the menu reflects the current state
  (redisplay)

  (turtles-interaction
    :mouse-ev 'mouse-1 (turtles-coords "MisTTY" :menu-bar t)
    (turtles-with-grab-buffer (:menu t)
      (should
       (equal
        (mistty-test-trim-menu
         " MisTTY >\n"
         "     Go to Scrollback             C-c C-j\n"
         "     Clear                        C-c C-l\n"
         "     Yank                         C-c C-y\n"
         "     Exit Command\n"
         " ----------------------------------------\n"
         "     Prev Output                  C-c C-p\n"
         "     Next Output                  C-c C-n\n"
         "     New Buffer With Output       C-c C-r\n"
         " ----------------------------------------\n"
         " ( ) Prompt Keymap                C-c C-k\n"
         " (*) Fullscreen Keymap            C-c C-k\n"
         "     Capture Keyboard             C-c C-q\n"
         " ----------------------------------------\n"
         "     Set Terminal Size\n"
         "     Shrink Terminal Vertically   C-c <\n"
         "     Grow Terminal Vertically     C-c >\n"
         "     Fit Terminal to Window       C-c C-f\n"
         " [ ] Terminal Size Tracks Window  C-c C-t\n"
         " ----------------------------------------\n"
         "     About")
        (mistty-test-content))))

    ;; close menu
    :keys "C-g"))

(mistty-deftest mistty-test-secondary-mode-menu (:selected t :turtles t :type alacritty)
  ;; The default buffer name is too long; the button wouldn't be visible
  (mistty-test-rename-buffer "test")
  (redisplay) ; make sure menu is up-to-date
  (turtles-interaction
    :mouse-ev 'down-mouse-1 (turtles-coords ">_" :mode-line (current-buffer))
    (turtles-with-grab-buffer (:menu t)
      (should
       (equal
        (mistty-test-trim-menu
         " MisTTY >\n"
         " (*) Prompt Keymap      C-c C-k\n"
         " ( ) Fullscreen Keymap  C-c C-k\n"
         " ------------------------------\n"
         "     Capture Keyboard   C-c C-q")
        (mistty-test-content))))

    ;; close menu
    :mouse-ev 'up-mouse-1 '(0 . 1))

  (mistty-toggle-keymap)
  (redisplay) ; make sure menu is up-to-date

  (turtles-interaction
    :mouse-ev 'down-mouse-1 (turtles-coords ">_" :mode-line (current-buffer))
    (turtles-with-grab-buffer (:menu t)
      (should
       (equal
        (mistty-test-trim-menu
         " MisTTY >\n"
         " ( ) Prompt Keymap      C-c C-k\n"
         " (*) Fullscreen Keymap  C-c C-k\n"
         " ------------------------------\n"
         "     Capture Keyboard   C-c C-q")
        (mistty-test-content))))

    ;; close menu
    :mouse-ev 'up-mouse-1 '(0 . 1)))

(mistty-deftest mistty-test-button-to-toggle-long-running-command (:selected t :type all :turtles t)
  (mistty-test-rename-buffer "test-mode-line")

  (mistty-report-long-running-command 'test t)
  (should (eq 'off (mistty--secondary-mode)))
  (turtles-with-grab-buffer (:mode-line (selected-window))
    (should (equal
             (mistty-test-trim-mode-line
              "-UUU:**- F1  test-mode-line   All  (misTTY …) --------------------------------")
             (mistty-test-trim-mode-line))))

  (turtles-interaction
    :mouse-ev 'mouse-1 (turtles-coords "…" :mode-line (current-buffer)))
  (should (eq 'prompt (mistty--secondary-mode))))

(mistty-deftest mistty-test-button-to-toggle-fullscreen-keyboard
    (:selected t :type alacritty :turtles t)
  (let ((mistty-tag-theme 'textual))
    (delete-other-windows)
    (mistty-test-rename-buffer "test-mode-line")
    (mistty--send-string
     mistty-proc "printf '\\e[?1049h'; read -p 'FS'\n")
    (mistty-wait-for-output :start (point-min) :regexp "^FS")

    (should (eq 'full (mistty--secondary-mode)))
    (should (redisplay t)) ;; update window start
    (force-mode-line-update)
    (turtles-interaction
      (turtles-with-grab-buffer (:mode-line (selected-window))
        (should (equal
                 (mistty-test-trim-mode-line
                  "-UUU:**- F1  test-mode-line   Top  [(misTTY fullscreen [kb])] ------")
                 (mistty-test-trim-mode-line))))

      :mouse-ev 'mouse-1 (turtles-coords "[kb]" :mode-line (current-buffer))

      (should mistty--secondary-mode-map-override)
      (turtles-with-grab-buffer (:mode-line (selected-window))
        (should (equal
                 (mistty-test-trim-mode-line
                  "-UUU:**- F1  test-mode-line   Top  [(misTTY fullscreen (kb))] ------")
                 (mistty-test-trim-mode-line))))

      :mouse-ev 'mouse-1 (turtles-coords "(kb)" :mode-line (current-buffer))
      (should-not mistty--secondary-mode-map-override))))

(mistty-deftest mistty-test-process-env (:type all)
  (mistty-send-text "echo $COLORTERM")
  (should (equal "truecolor" (mistty-send-and-capture-command-output)))

  (let ((mistty-process-env '("COLORTERM=24bit" "TERM=custom-term"))
        (mistty-alacritty-term-name "xterm-256color"))
    (mistty-with-test-buffer ()
      (mistty-send-text "echo $COLORTERM $TERM")
      (should (equal "24bit custom-term" (mistty-send-and-capture-command-output))))))


(mistty-deftest mistty-report-focus (:type all :turtles t :selected t)
  (let* ((buf (current-buffer))
         (win (selected-window))
         (frame (window-frame win)))
    (should mistty--focused) ; buffer window is selected
    
    (mistty--send-string
     mistty-proc
     (concat "printf '\\e[?1004h'; "
             "for i in a b c;"
             " do read -p '### ' -N 3 $i >/dev/null;"
             " printf \"\\rreceived $i\\n\";"
             "done"))
    (mistty-send-command)
    (mistty-wait-for-output :regexp "^received a")
    (should mistty--report-focus)
    
    (other-window 1)
    (should-not (eq win (frame-selected-window frame)))
    ;; redisplay triggers window-selection-change-functions to report
    ;; selection change
    (redisplay t)
    
    (with-current-buffer buf

      (mistty-wait-for-output :regexp "^received b")
      (should-not mistty--focused))

    (select-window win)
    (should (eq win (frame-selected-window frame)))
    (redisplay t)

    (with-current-buffer buf
      (mistty-wait-for-output :regexp "^received c")
      (should mistty--focused)

      (mistty-send-text "echo -n \"$a$b$c\" | xxd")
      (mistty-send-command)
      (mistty-wait-for-output :regexp "^00000000: ")
      (should
       (equal
        "00000000: 1b5b 491b 5b4f 1b5b 49                   .[I.[O.[I"
        (mistty-test-content
         :start (mistty--bol (mistty-test-pos "00000000:"))
         :end (mistty--eol (mistty-test-pos "00000000:")))))

      (mistty--send-string mistty-proc "printf '\\e[?1004ldisabled\\n'")
      (mistty-send-command)
      (mistty-wait-for-output :regexp "^disabled")
      (should-not mistty--report-focus))))

(mistty-deftest mistty-window-track-cursor (:type all :turtles t :selected t)
  (delete-other-windows)
  (let ((wina (selected-window))
        (winb (split-window-vertically)))
    (redisplay)

    (mistty-send-text "echo one")
    (mistty-send-and-wait-for-prompt)

    (mistty-send-text "echo two")
    (redisplay)

    ;; All points track cursor
    (should (equal (concat "$ echo one\n"
                           "one\n"
                           "$ echo two<><1><2>")
                   (mistty-test-content
                    :show (list (point)
                                (window-point wina)
                                (window-point winb)))))

    (mistty-send-and-wait-for-prompt)
    (redisplay)

    ;; All points continue tracking cursor
    (should (equal (concat "$ echo one\n"
                           "one\n"
                           "$ echo two\n"
                           "two\n"
                           "$ <><1><2>")
                   (mistty-test-content
                    :show (list (point)
                                (window-point wina)
                                (window-point winb)))))

    
    (mistty-test-goto "echo one")
    (redisplay)
    
    ;; Point moved to scrollback. Wina's follow since it's selected.
    (should (equal (concat "$ <><1>echo one\n"
                           "one\n"
                           "$ echo two\n"
                           "two\n"
                           "$ <2>")
                   (mistty-test-content
                    :show (list (point)
                                (window-point wina)
                                (window-point winb)))))
    
    (select-window winb)
    (redisplay)
    
    ;; Selecting winb moves the buffer point to the cursor position.
    (should (equal (concat "$ <1>echo one\n"
                           "one\n"
                           "$ echo two\n"
                           "two\n"
                           "$ <><2>")
                   (mistty-test-content
                    :show (list (point)
                                (window-point wina)
                                (window-point winb)))))
    
    (mistty-send-and-wait-for-prompt)
    (redisplay)
    
    ;; The point and winb's moved to track cursor, but wina didn't,
    ;; because it was in scrollback when wina was deselected.
    (should (equal (concat "$ <1>echo one\n"
                           "one\n"
                           "$ echo two\n"
                           "two\n"
                           "$\n"
                           "$ <><2>")
                   (mistty-test-content
                    :show (list (point)
                                (window-point wina)
                                (window-point winb)))))

    (select-window wina)
    (redisplay)
    (mistty-goto-cursor)
    (select-window winb)
    (redisplay)

    ;; All points are back at cursor
    (should (equal (concat "$ echo one\n"
                           "one\n"
                           "$ echo two\n"
                           "two\n"
                           "$\n"
                           "$ <><1><2>")
                   (mistty-test-content
                    :show (list (point)
                                (window-point wina)
                                (window-point winb)))))

    (mistty-send-text "echo three")

    ;; All points continue tracking cursor
    (should (equal (concat "$ echo one\n"
                           "one\n"
                           "$ echo two\n"
                           "two\n"
                           "$\n"
                           "$ echo three<><1><2>")
                   (mistty-test-content
                    :show (list (point)
                                (window-point wina)
                                (window-point winb)))))))

(mistty-deftest mistty-can-click-to-move-p-default (:type alacritty)
  (let ((prompt (mistty--active-prompt)))
    (let ((mistty-allow-click-to-move 'always))
      (should-not (mistty--can-click-to-move-p prompt)))
    (let ((mistty-allow-click-to-move 'osc133))
      (should-not (mistty--can-click-to-move-p prompt)))
    (let ((mistty-allow-click-to-move nil))
      (should-not (mistty--can-click-to-move-p prompt)))))

(mistty-deftest mistty-can-click-to-move-p-with-mouse-reporting (:type alacritty)
  (mistty-send-text "printf '\\e[?1000h'")
  (mistty-send-and-wait-for-prompt)
  (let ((prompt (mistty--active-prompt)))
    (let ((mistty-allow-click-to-move 'always))
      (should (mistty--can-click-to-move-p prompt)))
    (let ((mistty-allow-click-to-move 'osc133))
      (should-not (mistty--can-click-to-move-p prompt)))
    (let ((mistty-allow-click-to-move nil))
      (should-not (mistty--can-click-to-move-p prompt)))))

(mistty-deftest mistty-can-click-to-move-p-with-osc (:type alacritty :shell (fish nushell))
  ;; fish 4 and nushell enable OSC 133 with click_events=1
  (let ((prompt (mistty--active-prompt)))
    (let ((mistty-allow-click-to-move 'always))
      (should (mistty--can-click-to-move-p prompt)))
    (let ((mistty-allow-click-to-move 'osc133))
      (should (mistty--can-click-to-move-p prompt)))
    (let ((mistty-allow-click-to-move nil))
      (should-not (mistty--can-click-to-move-p prompt)))))

(mistty-deftest mistty-test-reconcile-with-click-to-move
    (:type alacritty :shell fish)
  (let ((mistty-allow-click-to-move 'osc133))
    (should (mistty--can-click-to-move-p (mistty--active-prompt)))
    (mistty-send-text "for i in a b c\necho $i\nend")
    (mistty-run-command
     (goto-char (point-min))
     (search-forward "echo $i")
     (replace-match "echo \"hello $i\"" nil t))
    (mistty-send-and-wait-for-prompt)

    (should (equal (concat "$ for i in a b c\n"
                           "      echo \"hello $i\"\n"
                           "  end\n"
                           "hello a\n"
                           "hello b\n"
                           "hello c\n"
                           "$ \n")
                   (mistty-test-content :trim nil)))))

(mistty-deftest mistty-test-cursor-to-point-with-click-to-move
    (:type alacritty :shell fish)
  (let ((mistty-allow-click-to-move 'osc133))
    (should (mistty--can-click-to-move-p (mistty--active-prompt)))
    (mistty-send-text "for i in a b c\necho $i\nend")
    (mistty-run-command
     (goto-char (point-min))
     (search-forward "echo $"))
    (mistty-wait-for-output :str "echo $" :cursor-at-end t)

    (should (equal (concat "$ for i in a b c\n"
                           "      echo $<>i\n"
                           "  end\n")
                   (mistty-test-content
                    :trim nil
                    :show (mistty-cursor))))))

(mistty-deftest mistty-test-cursor-to-point
    (:type all :shell fish)
  (mistty-send-text "for i in a b c\necho $i\nend")
  (mistty-run-command
   (goto-char (point-min))
   (search-forward "echo $"))
  (mistty-wait-for-output :str "echo $" :cursor-at-end t)

  (should (equal (concat "$ for i in a b c\n"
                         "      echo $<>i\n"
                         "  end\n")
                 (mistty-test-content
                  :trim nil
                  :show (mistty-cursor)))))

(mistty-deftest mistty-test-cursor-to-point-down
    (:type all :shell fish)
  (mistty-send-text "for i in a b c\necho $i\nend")
  (mistty-run-command
   (goto-char (point-min))
   (search-forward "for "))
  (mistty-wait-for-output :str "for " :cursor-at-end t)
  (should (equal (concat "$ for <>i in a b c\n"
                         "      echo $i\n"
                         "  end\n")
                 (mistty-test-content :trim nil :show (mistty-cursor))))

  (mistty-run-command
   (goto-char (point-min))
   (search-forward "en"))
  (mistty-wait-for-output :str "en" :cursor-at-end t)
  (should (equal (concat "$ for i in a b c\n"
                         "      echo $i\n"
                         "  en<>d\n")
                 (mistty-test-content :trim nil :show (mistty-cursor)))))

(mistty-deftest mistty-test-cursor-to-point-same-line
    (:type all :shell fish)
  (mistty-send-text "echo hello world")
  ;; Move left on the same line
  (mistty-run-command
   (goto-char (point-min))
   (search-forward "echo "))
  (mistty-wait-for-output :str "echo " :cursor-at-end t)
  (should (equal "$ echo <>hello world\n"
                 (mistty-test-content :trim nil :show (mistty-cursor))))

  ;; Move right on the same line
  (mistty-run-command
   (goto-char (point-min))
   (search-forward "hello "))
  (mistty-wait-for-output :str "hello " :cursor-at-end t)
  (should (equal "$ echo hello <>world\n"
                 (mistty-test-content :trim nil :show (mistty-cursor)))))

(mistty-deftest mistty-test-cursor-to-point-wrapped-line
    (:type all :shell fish)
  (mistty--send-string mistty-proc (concat "echo " (make-string 80 ?a) " end"))
  (mistty-wait-for-output :str "end")
  (mistty-run-command
   (goto-char (point-min))
   (search-forward "echo aaaaa"))
  (mistty-wait-for-output :str "echo aaaaa" :cursor-at-end t)
  (should (= (mistty-test-pos-after "echo aaaaa")
             (mistty-cursor))))

(mistty-deftest mistty-test-cursor-to-point-on-prompt
    (:type all :shell fish)
  (mistty-send-text "echo hello")
  (let ((mistty-expected-issues '(hard-timeout)))
    (mistty-run-command
     (goto-char (point-min))))
  (should (equal "$ <>echo hello\n"
                 (mistty-test-content :trim nil :show (mistty-cursor)))))

(mistty-deftest mistty-test-cursor-to-point-on-prompt-with-click-to-move
    (:type alacritty :shell (fish nushell))
  (let ((mistty-allow-click-to-move 'osc133))
    (should (mistty--can-click-to-move-p (mistty--active-prompt)))
    (mistty-send-text "echo hello")
    (mistty-run-command
     (goto-char (point-min)))
    (should-not mistty-expected-issues)
    (should (equal "$ <>echo hello\n"
                   (mistty-test-content :trim nil :show (mistty-cursor))))))

(mistty-deftest mistty-test-cursor-to-point-trailing-ws
    (:type all :shell (fish nushell))
  (mistty-send-text "echo hello")
  (let ((cursor-before (mistty-cursor)))
    ;; point is in trailing whitespace/newline at end of buffer; don't
    ;; even try.
    (mistty-run-command
     (goto-char (point-max)))
    (should (equal cursor-before (mistty-cursor)))))

(mistty-deftest mistty-test-cursor-to-point-in-fish-indentation
    (:type all :shell fish)
  (mistty-send-text "for i in a b c\necho $i\nend")
  (mistty-run-command
   (goto-char (point-min))
   (search-forward "      ")
   (backward-char 3))
  (mistty-wait-for-output :str "$ for i in a b c\n      " :cursor-at-end t)
  (should (equal (concat "$ for i in a b c\n"
                         "      <>echo $i\n"
                         "  end\n")
                 (mistty-test-content :trim nil :show (mistty-cursor))))

  ;; moving point into the indentation spaces is a no-op
  (let ((cursor-before (mistty-cursor)))
    (mistty-run-command
     (goto-char (point-min))
     (search-forward "   "))
    (should (equal cursor-before (mistty-cursor)))))

(mistty-deftest mistty-test-nushell-cursor-to-point-same-line
    (:type all :shell nushell)
  (mistty-send-text "echo hello world")
  ;; Move left on the same line
  (mistty-run-command
   (goto-char (point-min))
   (search-forward "echo "))
  (mistty-wait-for-output :str "echo " :cursor-at-end t)
  (should (equal "$ echo <>hello world"
                 (mistty-test-content :show (mistty-cursor))))

  ;; Move right on the same line
  (mistty-run-command
   (goto-char (point-min))
   (search-forward "hello "))
  (mistty-wait-for-output :str "hello " :cursor-at-end t)
  (should (equal "$ echo hello <>world"
                 (mistty-test-content :show (mistty-cursor)))))

(mistty-deftest mistty-test-nushell-cursor-to-point
    (:type alacritty :shell nushell)
  (mistty--send-string mistty-proc "for i in [a b c] {\nprint $i\n}")
  (mistty-wait-for-output :str "::: }" :cursor-at-end t)
  (mistty-run-command
   (goto-char (point-min))
   (search-forward "print $"))
  (mistty-wait-for-output :str "print $" :cursor-at-end t)

  (should (equal (concat "$ for i in [a b c] {\n"
                         "::: print $<>i\n"
                         "::: }")
                 (mistty-test-content
                  :show (mistty-cursor)))))

(mistty-deftest mistty-test-nushell-cursor-to-point-down
    (:type alacritty :shell nushell)
  (mistty--send-string mistty-proc "for i in [a b c] {\nprint $i\n}")
  (mistty-wait-for-output :str "::: }" :cursor-at-end t)
  (mistty-run-command
   (goto-char (point-min))
   (search-forward "for "))
  (mistty-wait-for-output :str "for " :cursor-at-end t)
  (should (equal (concat "$ for <>i in [a b c] {\n"
                         "::: print $i\n"
                         "::: }")
                 (mistty-test-content :show (mistty-cursor))))

  (mistty-run-command
   (goto-char (point-min))
   (search-forward "::: }")
   (backward-char 1))
  (mistty-wait-for-output :str "::: " :cursor-at-end t)
  (should (equal (concat "$ for i in [a b c] {\n"
                         "::: print $i\n"
                         "::: <>}")
                 (mistty-test-content :show (mistty-cursor)))))

(mistty-deftest mistty-test-nushell-cursor-to-point-with-click-to-move
    (:type alacritty :shell nushell)
  (let ((mistty-allow-click-to-move 'osc133))
    (should (mistty--can-click-to-move-p (mistty--active-prompt)))
    (mistty--send-string mistty-proc "for i in [a b c] {\nprint $i\n}")
    (mistty-wait-for-output :str "::: }" :cursor-at-end t)
    (mistty-run-command
     (goto-char (point-min))
     (search-forward "print $"))
    (mistty-wait-for-output :str "print $" :cursor-at-end t)

    (should (equal (concat "$ for i in [a b c] {\n"
                           "::: print $<>i\n"
                           "::: }")
                   (mistty-test-content
                    :show (mistty-cursor))))))

(mistty-deftest mistty-test-cursor-to-point-in-tab-completion
    (:type all :shell fish)
  (dotimes (i 4)
    (mistty-send-text (format "function foobar_%s; echo foobar %s; end" i i))
    (mistty-send-and-wait-for-prompt))
  (mistty-send-text "fooba")
  (let ((start (point))
        (mistty-expected-issues '(hard-timeout)))
    (mistty-run-command
     (mistty-tab-command))
    (mistty-wait-for-output :str "foobar_" :start start)
    (let ((cursor-before (mistty-cursor)))
      (mistty-run-command
       (goto-char start)
       (search-forward "foobar_2"))
      (should (equal cursor-before (mistty-cursor))))))

(mistty-deftest mistty-test-cursor-to-point-can-move-vertically
    (:type all :shell ((zsh "
bindkey '^[[A' up-line
bindkey '^[[B' down-line")))
  (let ((mistty-move-vertically-regexps '("^\\$ ")))
     ;; open a new prompt to refresh prompt settings
    (mistty-send-and-wait-for-prompt)

    (should (equal 'vertical (mistty--prompt-movement-type (mistty--active-prompt))))
    (mistty-send-text "for i in a b c; do")
    (mistty-newline)
    (mistty-send-text "  echo $i")
    (mistty-newline)
    (mistty-send-text "done")


    ;; move up
    (mistty-run-command
     (goto-char (point-min))
     (search-forward "echo $"))
    (mistty-wait-for-output :str "echo $" :cursor-at-end t)
    (should (equal (concat "$\n"
                           "$ for i in a b c; do\n"
                           "  echo $<>i\n"
                           "done")
                   (mistty-test-content :show (mistty-cursor))))

    ;; move down
    (mistty-run-command
     (goto-char (point-min))
     (search-forward "don"))
    (mistty-wait-for-output :str "don" :cursor-at-end t)
    (should (equal (concat "$\n"
                           "$ for i in a b c; do\n"
                           "  echo $i\n"
                           "don<>e")
                   (mistty-test-content :show (mistty-cursor))))))

(mistty-deftest mistty-test-cursor-to-point-osc133-vertical
    (:type all :shell ((zsh "
function osc133_precmd() { printf '\\033]133;A;cl=v\\007'; }
precmd_functions+=(osc133_precmd)

function osc133_preexec() { printf '\\033]133;C\\007'; }
preexec_functions+=(osc133_preexec)

bindkey '^[[A' up-line
bindkey '^[[B' down-line")))
  (should (equal 'vertical (mistty--prompt-movement-type (mistty--active-prompt))))
  (mistty-send-text "for i in a b c; do")
  (mistty-newline)
  (mistty-send-text "  echo $i")
  (mistty-newline)
  (mistty-send-text "done")

  ;; move up
  (mistty-run-command
   (goto-char (point-min))
   (search-forward "echo $"))
  (mistty-wait-for-output :str "echo $" :cursor-at-end t)
  (should (equal (concat "$ for i in a b c; do\n"
                         "  echo $<>i\n"
                         "done")
                 (mistty-test-content :show (mistty-cursor))))

  ;; move down
  (mistty-run-command
   (goto-char (point-min))
   (search-forward "don"))
  (mistty-wait-for-output :str "don" :cursor-at-end t)
  (should (equal (concat "$ for i in a b c; do\n"
                         "  echo $i\n"
                         "don<>e")
                 (mistty-test-content :show (mistty-cursor)))))

(defconst mistty-test-zsh-osc133-vertical-multiline-prompt "
function osc133_precmd() {
      printf '\\033]133;A;cl=v\\007'
      echo '<--->'
}
precmd_functions+=(osc133_precmd)

function osc133_preexec() { printf '\\033]133;C\\007'; }
preexec_functions+=(osc133_preexec)

PS1='$ %{'$(printf '\\033]133;B\\007')'%}'
")

(mistty-deftest mistty-test-cursor-to-point-osc133-vertical-above-input-start
    (:type all :shell ((zsh mistty-test-zsh-osc133-vertical-multiline-prompt)))
  (should (equal 'vertical (mistty--prompt-movement-type (mistty--active-prompt))))
  (mistty-send-text "echo first")
  (mistty-send-and-wait-for-prompt)
  (mistty-send-text "echo second")

  ;; MisTTY not attempt to move up to reach the prompt, or it could
  ;; trigger history
  (mistty-run-command
   (goto-char (point-max))
   (search-backward "<--->")
   (forward-char 2))
  (mistty-wait-for-output :str "$ " :cursor-at-end t)
  (should (equal (concat "<--->\n"
                         "$ echo first\n"
                         "first\n"
                         "<--->\n"
                         "$ <>echo second")
                 (mistty-test-content :show (mistty-cursor)))))

(mistty-deftest mistty-test-cursor-to-point-osc133-vertical-above-input-start-multiline
    (:type all :shell ((zsh mistty-test-zsh-osc133-vertical-multiline-prompt)))
  (should (equal 'vertical (mistty--prompt-movement-type (mistty--active-prompt))))
  (mistty-send-text "echo first")
  (mistty-send-and-wait-for-prompt)
  (mistty-send-text "for i in a b c; do")
  (mistty-newline)
  (mistty-send-text "  echo $i")
  (mistty-newline)
  (mistty-send-text "done")

  ;; Moving up with arrows, but not so far up that it triggers history.
  (mistty-run-command
   (goto-char (point-max))
   (search-backward "<--->")
   (forward-char 2))
  (mistty-wait-for-output :str "$ " :cursor-at-end t)
  (should (equal (concat "<--->\n"
                         "$ echo first\n"
                         "first\n"
                         "<--->\n"
                         "$ <>for i in a b c; do\n"
                         "  echo $i\n"
                         "done")
                 (mistty-test-content :show (mistty-cursor)))))

(mistty-deftest mistty-test-replay-delete-above-input-start-osc133-vertical
    (:type all :shell ((zsh mistty-test-zsh-osc133-vertical-multiline-prompt)))
  (should (equal 'vertical (mistty--prompt-movement-type (mistty--active-prompt))))
  (mistty-send-text "echo first")
  (mistty-send-and-wait-for-prompt)
  (mistty-send-text "echo second")

  ;; Deleting text in the prompt header above user-input-start must be
  ;; reverted without corrupting user input or jumping into history.
  (mistty-run-command
   (goto-char (point-max))
   (search-backward "<--->")
   (forward-char 2)
   (delete-region (point) (mistty-test-pos "ho second")))
  (should (equal (concat "<--->\n"
                         "$ echo first\n"
                         "first\n"
                         "<--->\n"
                         "$ ho second")
                 (mistty-test-content))))

(mistty-deftest mistty-test-cursor-to-point-osc133-multiline
    (:type all :shell ((zsh "
function osc133_precmd() { printf '\\033]133;A;cl=m\\007'; }
precmd_functions+=(osc133_precmd)

function osc133_preexec() { printf '\\033]133;C\\007'; }
preexec_functions+=(osc133_preexec)

# using these would break the test
bindkey '^A' self-insert-unmeta
bindkey '^E' self-insert-unmeta")))
  (should (equal 'multiline (mistty--prompt-movement-type (mistty--active-prompt))))
  (mistty-send-text "for i in a b c; do")
  (mistty-newline)
  (mistty-send-text "  echo $i")
  (mistty-newline)
  (mistty-send-text "done")

  ;; move up
  (mistty-run-command
   (goto-char (point-min))
   (search-forward "for "))
  (mistty-wait-for-output :str "for " :cursor-at-end t)
  (should (equal (concat "$ for <>i in a b c; do\n"
                         "  echo $i\n"
                         "done")
                 (mistty-test-content :show (mistty-cursor))))

  ;; move down
  (mistty-run-command
   (goto-char (point-min))
   (search-forward "don"))
  (mistty-wait-for-output :str "don" :cursor-at-end t)
  (should (equal (concat "$ for i in a b c; do\n"
                         "  echo $i\n"
                         "don<>e")
                 (mistty-test-content :show (mistty-cursor)))))

(mistty-deftest mistty-test-cursor-to-point-osc133-special-key
    (:type all :shell ((zsh "
function osc133_precmd() { printf '\\033]133;A;special_key=1\\007'; }
precmd_functions+=(osc133_precmd)

function osc133_preexec() { printf '\\033]133;C\\007'; }
preexec_functions+=(osc133_preexec)

bindkey '^[[1;1u' backward-char
bindkey '^[[1u' forward-char

# using other keys would break the test
bindkey '^A' self-insert-unmeta
bindkey '^E' self-insert-unmeta
bindkey '^[[C' self-insert-unmeta
bindkey '^[[D' self-insert-unmeta
bindkey '^[OC' self-insert-unmeta
bindkey '^[OD' self-insert-unmeta")))
  (should (equal 'multiline (mistty--prompt-movement-type (mistty--active-prompt))))
  (should (equal "\e[1;1u" (mistty--prompt-left-key (mistty--active-prompt))))
  (should (equal "\e[1u" (mistty--prompt-right-key (mistty--active-prompt))))
  (mistty-send-text "for i in a b c; do")
  (mistty-newline)
  (mistty-send-text "  echo $i")
  (mistty-newline)
  (mistty-send-text "done")

  ;; up/left 
  (mistty-run-command
   (goto-char (point-min))
   (search-forward "for "))
  (mistty-wait-for-output :str "for " :cursor-at-end t)
  (should (equal (concat "$ for <>i in a b c; do\n"
                         "  echo $i\n"
                         "done")
                 (mistty-test-content :show (mistty-cursor))))

  ;; down/right 
  (mistty-run-command
   (goto-char (point-min))
   (search-forward "echo $"))
  (mistty-wait-for-output :str "echo $" :cursor-at-end t)
  (should (equal (concat "$ for i in a b c; do\n"
                         "  echo $<>i\n"
                         "done")
                 (mistty-test-content :show (mistty-cursor)))))

(mistty-deftest mistty-test-cursor-to-point-osc133-line
    (:type all :shell ((zsh "
function osc133_precmd() { printf '\\033]133;A;cl=line\\007'; }
precmd_functions+=(osc133_precmd)

function osc133_preexec() { printf '\\033]133;C\\007'; }
preexec_functions+=(osc133_preexec)")))
  (should (equal 'line (mistty--prompt-movement-type (mistty--active-prompt))))
  (mistty-send-text "for i in a b c; do")
  (mistty-newline)
  (mistty-send-text "  echo $i")
  (mistty-newline)
  (mistty-send-text "done")
  (mistty--send-string mistty-proc "\e[D\e[D\e[D\e[D\e[D\e[D\e[D")
  (mistty-wait-for-output :str "  echo " :cursor-at-end t)
  (should (equal (concat "$ for i in a b c; do\n"
                         "  echo <>$i\n"
                         "done")
                 (mistty-test-content :show (mistty-cursor))))

  ;; Moving to a line above clamps to beginning of current line
  (mistty-run-command
   (goto-char (point-min))
   (search-forward "for "))
  (mistty-wait-for-output :str "for i in a b c; do\n" :cursor-at-end t)
  (should (equal (concat "$ for i in a b c; do\n"
                         "<>  echo $i\n"
                         "done")
                 (mistty-test-content :show (mistty-cursor))))

  ;; Moving within the current line works normally
  (mistty-run-command
   (goto-char (point-min))
   (search-forward "  ec"))
  (mistty-wait-for-output :str "  ec" :cursor-at-end t)
  (should (equal (concat "$ for i in a b c; do\n"
                         "  ec<>ho $i\n"
                         "done")
                 (mistty-test-content :show (mistty-cursor))))

  ;; Moving to a line below clamps to end of current line
  (mistty-run-command
   (goto-char (point-min))
   (search-forward "don"))
  (mistty-wait-for-output :str "  echo $i" :cursor-at-end t)
  (should (equal (concat "$ for i in a b c; do\n"
                         "  echo $i<>\n"
                         "done")
                 (mistty-test-content :show (mistty-cursor)))))

(mistty-deftest mistty-test-app-cursor (:type alacritty)
  (should (equal "\e[A" (mistty--term-translate-key mistty--term (kbd "<up>"))))
  (should (equal "\e[B" (mistty--term-translate-key mistty--term (kbd "<down>"))))
  (should (equal "\e[C" (mistty--term-translate-key mistty--term (kbd "<right>"))))
  (should (equal "\e[D" (mistty--term-translate-key mistty--term (kbd "<left>"))))

  (mistty-send-text "printf '\\e[?1h'") ;; APP_CURSOR on
  (mistty-send-and-wait-for-prompt)

  (should (equal "\eOA" (mistty--term-translate-key mistty--term (kbd "<up>"))))
  (should (equal "\eOB" (mistty--term-translate-key mistty--term (kbd "<down>"))))
  (should (equal "\eOC" (mistty--term-translate-key mistty--term (kbd "<right>"))))
  (should (equal "\eOD" (mistty--term-translate-key mistty--term (kbd "<left>"))))

  (mistty-send-text "printf '\\e[?1l'") ;; APP_CURSOR off
  (mistty-send-and-wait-for-prompt)

  (should (equal "\e[A" (mistty--term-translate-key mistty--term (kbd "<up>")))))

(mistty-deftest mistty-test-app-keypad (:type alacritty)
  (let ((numeric-expected
         '(("<kp-0>" . "0")
           ("<kp-1>" . "1")
           ("<kp-2>" . "2")
           ("<kp-3>" . "3")
           ("<kp-add>" . "+")
           ("<kp-enter>" . "\r")
           ("<kp-tab>" . "\t")))
        (app-expected
         '(("<kp-0>" . "\eOp")
           ("<kp-1>" . "\eOq")
           ("<kp-2>" . "\eOr")
           ("<kp-3>" . "\eOs")
           ("<kp-add>" . "\eOk")
           ("<kp-enter>" . "\eOM")
           ("<kp-tab>" . "\eOI"))))
    (pcase-dolist (`(,key . ,expected) numeric-expected)
      (should (equal expected (mistty--term-translate-key mistty--term (kbd key)))))

    (mistty-send-text "printf '\\e='") ;; DECKPAM (APP_KEYPAD on)
    (mistty-send-and-wait-for-prompt)

    (pcase-dolist (`(,key . ,expected) app-expected)
      (should (equal expected (mistty--term-translate-key mistty--term (kbd key)))))

    (mistty-send-text "printf '\\e>'") ;; DECKPNM (APP_KEYPAD off)
    (mistty-send-and-wait-for-prompt)

    (pcase-dolist (`(,key . ,expected) numeric-expected)
      (should (equal expected (mistty--term-translate-key mistty--term (kbd key)))))))

(mistty-deftest mistty-test-yank (:selected t :type all)
  (kill-new "echo hello")
  (execute-kbd-macro (kbd "C-c C-y"))
  (mistty-wait-for-output :str "echo hello" :cursor-at-end t)
  (should (equal "$ echo hello<>" (mistty-test-content :show (point))))
  (should (equal "hello" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-yank-bracketed-paste (:selected t :type all)
  (kill-new "for i in a b c; do\necho $i\ndone")
  (execute-kbd-macro (kbd "C-c C-y"))
  (mistty-wait-for-output :str "done" :cursor-at-end t)
  (should (equal "$ for i in a b c; do\necho $i\ndone<>" (mistty-test-content :show (point))))
  (should (equal "a\nb\nc" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-test-yank-fullscreen (:selected t :type all)
  (kill-new "hello")
  (mistty--send-string
   mistty-proc "printf '\\e[?1049h\\e[H'; read -p 'FS: ' val; printf '\\e[?1049lRESULT: %s\\n' \"$val\"\n")
  (mistty-wait-for-output :start (point-min) :regexp "^FS: ")
  (should mistty-fullscreen)

  (execute-kbd-macro (kbd "C-c C-y"))
  (mistty-wait-for-output :start (point-min) :regexp "^FS: hello")
  (should (equal "FS: hello<>" (mistty-test-content :start mistty-sync-marker :show (point))))

  (execute-kbd-macro (kbd "RET"))
  (mistty-wait-for-output :str "RESULT: hello")
  (should-not mistty-fullscreen))

(mistty-deftest mistty-test-fast-fs-switch
    (:selected t :type all :shell ((bash "function testcmd {\n"
                                         "  printf '\\e[?1049h\\e[HFS' \n"
                                         "  read -p '> ' \n"
                                         "  printf '\\e[?1049lMAIN\\n' \n"
                                         "}\n")))
  (mistty-send-text "testcmd")
  (mistty-send-command)
  (mistty-wait-for-output :start (point-min) :regexp "^FS")
  (should mistty-fullscreen)

  (should (equal "$ testcmd\nFS> <><1>"
                 (mistty-test-content
                  :show (list (point) (mistty-cursor)))))

  (mistty--send-string mistty-proc "\n")
  (mistty-wait-for-output :start (point-min) :regexp "^MAIN\n$ ")

  (should (equal "$ testcmd\nMAIN\n$ <><1>"
                 (mistty-test-content
                  :show (list (point) (mistty-cursor))))))

(ert-deftest mistty-test-fake-cursor-overlay ()
  (ert-with-test-buffer ()
    (mistty-mode)

    (should-not mistty-cursor-mode)
    (should-not mistty--cursor-ov)

    (mistty-cursor-mode 1)
    (should mistty-cursor-mode)
    (let ((ov mistty--cursor-ov))
      (should (overlayp ov))
      (should (memq ov mistty--ignored-overlays))

      (mistty-cursor-mode -1)
      (should-not mistty-cursor-mode)
      (should-not mistty--cursor-ov)
      (should-not (overlay-buffer ov))
      (should-not (memq ov mistty--ignored-overlays)))))

(ert-deftest mistty-test-fake-cursor-mode-requires-mistty ()
  (ert-with-test-buffer ()
    (should-error (mistty-cursor-mode 1))))

(ert-deftest mistty-test-fake-cursor-at-eob ()
  (ert-with-test-buffer ()
    (mistty-mode)
    (mistty-cursor-mode 1)

    (should (= (overlay-start mistty--cursor-ov) (point-min)))
    (should (= (overlay-end mistty--cursor-ov) (point-min)))
    (should-not (overlay-get mistty--cursor-ov 'face))
    (let ((after (overlay-get mistty--cursor-ov 'after-string)))
      (should (equal " " after))
      (should (eq 'mistty-cursor-face (get-text-property 0 'face after))))))

(ert-deftest mistty-test-fake-cursor-insert-before ()
  (ert-with-test-buffer ()
    (mistty-mode)
    (mistty-cursor-mode 1)

    (goto-char mistty--cursor)
    (insert "hello")
    (should (= (marker-position mistty--cursor) (point-max)))
    (should (= (overlay-start mistty--cursor-ov) (point-max)))
    (should (= (overlay-end mistty--cursor-ov) (point-max)))))

(ert-deftest mistty-test-fake-cursor-at-character ()
  (ert-with-test-buffer ()
    (mistty-mode)
    (mistty-cursor-mode 1)
    (insert "hello")

    ;; Moving cursor onto a character highlights that 1 character.
    (move-marker mistty--cursor 2)
    (mistty--update-cursor-overlay)
    (should (= (overlay-start mistty--cursor-ov) 2))
    (should (= (overlay-end mistty--cursor-ov) 3))
    (should (eq 'mistty-cursor-face (overlay-get mistty--cursor-ov 'face)))))

(mistty-deftest mistty-test-fake-cursor-display (:turtles t :selected t :type all)
  (mistty-send-text "echo hello")
  (mistty-cursor-mode 1)
  (goto-char (point-min)) ;; move point away so fake cursor is visible

  (turtles-with-grab-buffer (:trim nil)
    (goto-char (point-min))
    (search-forward "$ echo hello")
    (should (equal (char-after) ?\s))
    (should (equal (color-values (background-color-at-point))
                   (color-values "#1b345a")))
    (should (equal (color-values (foreground-color-at-point))
                   (color-values (face-background 'default)))))

  (mistty-send-key 5 (kbd "<left>"))
  (mistty-wait-for-output
   :test (lambda ()
           (equal "$ echo <>hello"
                  (mistty-test-content :show (mistty-cursor)))))


  (turtles-with-grab-buffer ()
    (goto-char (point-min))
    (search-forward "$ echo ")
    (should (equal (char-after) ?h))
    (should (equal (color-values (background-color-at-point))
                   (color-values "#1b345a")))
    (should (equal (color-values (foreground-color-at-point))
                   (color-values (face-background 'default))))

    (forward-char 1)
    (should (equal (char-after) ?e))
    (should (equal (color-values (background-color-at-point))
                   (color-values (face-background 'default))))))

(mistty-deftest mistty-test-fake-cursor-mode-toggle (:turtles t :selected t :type all)
  (mistty-send-text "echo hello")

  (mistty-send-key 5 (kbd "<left>"))
  (mistty-wait-for-output
   :test (lambda ()
           (equal "$ echo <>hello"
                  (mistty-test-content :show (mistty-cursor)))))

  (mistty-cursor-mode 1)
  (goto-char (point-min)) ;; move point away

  (turtles-with-grab-buffer ()
    (goto-char (point-min))
    (search-forward "$ echo ")
    (should (equal (char-after) ?h))
    (should (equal (color-values (background-color-at-point))
                   (color-values "#1b345a"))))

  (mistty-cursor-mode -1)
  (turtles-with-grab-buffer ()
    (goto-char (point-min))
    (search-forward "$ echo ")
    (should (equal (char-after) ?h))
    (should (equal (color-values (background-color-at-point))
                   (color-values (face-background 'default)))))

  (mistty-send-key 1 (kbd "<right>"))
  (mistty-wait-for-output
   :test (lambda ()
           (equal "$ echo h<>ello"
                  (mistty-test-content :show (mistty-cursor)))))

  ;; re-enabling mode shows fake cursor at the new position
  (mistty-cursor-mode 1)
  (turtles-with-grab-buffer ()
    (goto-char (point-min))
    (search-forward "$ echo h")
    (should (equal (char-after) ?e))
    (should (equal (color-values (background-color-at-point))
                   (color-values "#1b345a")))))

(mistty-deftest mistty-test-fake-cursor-dec-mode-25 (:turtles t :selected t :type all)
  (mistty-cursor-mode 1)
  (mistty-send-text "printf 'o\\e[?25lk\\n'")
  (should (equal "ok" (mistty-send-and-capture-command-output)))
  (should (eq nil cursor-type))
  (let ((face (overlay-get mistty--cursor-ov 'face))
        (after-string (overlay-get mistty--cursor-ov 'after-string)))
    (should-not face)
    (should-not after-string))

  ;; point reappears if it is moved away, but fake cursor stays hidden.
  (mistty-run-command (goto-char (point-min)))
  (should cursor-type)
  (turtles-with-grab-buffer (:trim nil)
    (goto-char (point-max))
    (search-backward "$ ")
    (forward-char 2)
    (should (equal (color-values (background-color-at-point))
                   (color-values (face-background 'default)))))

  (goto-char (mistty-cursor))
  (mistty-send-text "printf 'o\\e[?25hk\\n'")
  (should (equal "ok" (mistty-send-and-capture-command-output)))
  (should cursor-type)

  (goto-char (point-min))
  (turtles-with-grab-buffer (:trim nil)
    (goto-char (point-max))
    (search-backward "$ ")
    (forward-char 2)
    (should (equal (char-after) ?\s))
    (should (equal (color-values (background-color-at-point))
                   (color-values "#1b345a")))
    (should (equal (color-values (foreground-color-at-point))
                   (color-values (face-background 'default))))))

(mistty-deftest mistty-test-backstage-get-and-release (:type all)
  (mistty-send-text "echo hello")
  (let* ((term mistty--term)
         (scrolline mistty--scrolline-home-num)
         (backstage (mistty--get-backstage term scrolline)))
    (should (buffer-live-p backstage))
    (should (string-prefix-p " *mistty-backstage" (buffer-name backstage)))
    (should (eq backstage mistty--backstage-buffer))
    
    (let (pooled-marker)
      (with-current-buffer backstage
        (should (eq term mistty--term))
        (should (equal scrolline mistty--scrolline-home-num))
        (should (equal (point-min) (marker-position mistty--scrolline-home-mark)))
        (should (markerp mistty--cursor))
        (should (eq backstage (marker-buffer mistty--cursor)))
        (should (equal "$ echo hello<><1>"
                       (mistty-test-content
                        :show (list (point) (mistty-cursor)))))
        (setq pooled-marker (mistty--get-marker-from-pool (mistty-test-pos "hello")))
        (should (equal (mistty-test-pos "hello") (marker-position pooled-marker))))

      (mistty--release-backstage backstage)

      ;; Buffer stays alive for reuse, but is cleared and markers released.
      (should (buffer-live-p backstage))
      (should-not (marker-position pooled-marker))
      (should-not (marker-buffer pooled-marker))
      (with-current-buffer backstage
        (should (equal "" (buffer-string)))))))

(mistty-deftest mistty-test-backstage-reuse (:type all)
  (mistty-send-text "echo first")
  (let* ((backstage1 (mistty--get-backstage mistty--term mistty--scrolline-home-num)))
    (mistty--release-backstage backstage1)

    ;; New content, new scrolline
    (should (equal "first" (mistty-send-and-capture-command-output)))
    (mistty-send-text "echo second")

    (let* ((scrolline2 mistty--scrolline-home-num)
           (backstage2 (mistty--get-backstage mistty--term scrolline2)))
      (should (eq backstage1 backstage2))

      (with-current-buffer backstage2
        (should (equal scrolline2 mistty--scrolline-home-num))
        (should (equal "$ echo second<><1>"
                       (mistty-test-content
                        :show (list (point) (mistty-cursor)))))))))

(mistty-deftest mistty-test-backstage-reuse-without-release (:type all)
  (mistty-send-text "echo first")
  (let* ((backstage1 (mistty--get-backstage mistty--term mistty--scrolline-home-num))
         backstage-marker)
    (with-current-buffer backstage1
      (setq backstage-marker (mistty--get-marker-from-pool (mistty-test-pos "first")))
      (should (equal (mistty-test-pos "first") (marker-position backstage-marker))))

    ;; New content, new scrolline
    (should (equal "first" (mistty-send-and-capture-command-output)))
    (mistty-send-text "echo second")

    ;; Reuse without calling mistty--release-backstage release the
    ;; marker allocated in the previous call and rewrite the buffer.
    (let* ((scrolline2 mistty--scrolline-home-num)
           (backstage2 (mistty--get-backstage mistty--term scrolline2)))
      (should (eq backstage1 backstage2))
      (should-not (marker-position backstage-marker))

      (with-current-buffer backstage2
        (should (equal scrolline2 mistty--scrolline-home-num))
        (should (equal "$ echo second<><1>"
                       (mistty-test-content
                        :show (list (point) (mistty-cursor)))))))))

(mistty-deftest mistty-test-backstage-recreate-after-kill (:type all)
  (mistty-send-text "echo hello")
  (let ((backstage1 (mistty--get-backstage mistty--term mistty--scrolline-home-num)))
    (kill-buffer backstage1)
    (should-not (buffer-live-p backstage1))

    (let ((backstage2 (mistty--get-backstage mistty--term mistty--scrolline-home-num)))
      (unwind-protect
          (progn
            (should (buffer-live-p backstage2))
            (should-not (eq backstage1 backstage2))
            (should (eq backstage2 mistty--backstage-buffer))
            (with-current-buffer backstage2
              (should (equal "$ echo hello<><1>"
                             (mistty-test-content
                              :show (list (point) (mistty-cursor)))))))
        (mistty--release-backstage backstage2)))))

(mistty-deftest mistty-test-backstage-delete-on-kill-buffer (:type all)
  (let ((term mistty--term)
        (scrolline mistty--scrolline-home-num)
        backstage)
    (ert-with-test-buffer ()
      ;; backstage is tied to the buffer that was current when
      ;; mistty--get-backstage was called.
      (setq backstage (mistty--get-backstage term scrolline))
      (should (buffer-live-p backstage)))
    
    ;; the temp buffer was killed so its backstage buffer should have
    ;; been killed, too.
    (should-not (buffer-live-p backstage))))

(mistty-deftest mistty-test-backstage-update (:type all)
  (mistty-send-text "echo line1")
  (should (equal "line1" (mistty-send-and-capture-command-output)))
  (mistty-send-text "echo hello")

  (let ((backstage (mistty--get-backstage mistty--term mistty--scrolline-home-num)))
    (let (hello-marker)
      (with-current-buffer backstage
        (should (equal "$ echo hello<><1>"
                       (mistty-test-content
                        :show (list (point) (mistty-cursor)))))
        (setq hello-marker (mistty--get-marker-from-pool (mistty-test-pos "hello"))))

      (mistty--send-string mistty-proc " world")
      (mistty-wait-for-output :str "echo hello world" :cursor-at-end t)

      (with-current-buffer backstage
        (mistty--update-backstage)
        (should (equal "$ echo hello world<><1>"
                       (mistty-test-content
                        :show (list (point) (mistty-cursor)))))
        (should (equal (mistty-test-pos "hello") (marker-position hello-marker))))

      (mistty-send-key 5 (kbd "<left>"))
      (mistty-wait-for-output
       :test (lambda ()
               (equal "$ echo hello <>world"
                      (mistty-test-content :start mistty-sync-marker
                                           :show (mistty-cursor)))))

      (with-current-buffer backstage
        (mistty--update-backstage)
        (should (equal "$ echo hello <><1>world"
                       (mistty-test-content
                        :show (list (point) (mistty-cursor)))))
        (should (equal (mistty-test-pos "hello") (marker-position hello-marker))))

      (mistty--release-backstage backstage)
      (should-not (marker-position hello-marker))
      (with-current-buffer backstage
        (should (equal "" (buffer-string)))))))

(mistty-deftest mistty-test-empty-screen-p (:type all)
  ;; Prompt is visible on screen
  (should-not (mistty--term-empty-screen-p mistty--term))

  ;; Clear screen and wait for input: screen should be empty
  (mistty-send-text "printf '\\e[2J\\e[H'; read -s l")
  (mistty--send-string mistty-proc "\C-m")
  (mistty-wait-for-output
   :test (lambda () (mistty--term-empty-screen-p mistty--term)))
  (should (mistty--term-empty-screen-p mistty--term))
  (mistty--send-string mistty-proc "\C-m")
  (mistty-wait-for-output
   :test (lambda () (not (mistty--term-empty-screen-p mistty--term))))

  ;; Clear screen and print only spaces, tabs and newlines: still empty
  (mistty-send-text "printf '\\e[2J\\e[H   \\t\\r\\n  \\t '; read -s l")
  (mistty--send-string mistty-proc "\C-m")
  (mistty-wait-for-output
   :test (lambda () (mistty--term-empty-screen-p mistty--term)))
  (should (mistty--term-empty-screen-p mistty--term))
  (mistty--send-string mistty-proc "\C-m")
  (mistty-wait-for-output
   :test (lambda () (not (mistty--term-empty-screen-p mistty--term))))

  ;; Clear screen and print only brackets: must not be treated as empty
  (mistty-send-text "printf '\\e[2J\\e[H[]'; read -s l")
  (mistty--send-string mistty-proc "\C-m")
  (mistty-wait-for-output :str "[]" :start mistty-sync-marker)
  (should-not (mistty--term-empty-screen-p mistty--term))
  (mistty--send-string mistty-proc "\C-m")
  (mistty-wait-for-output :str "$ " :start mistty-sync-marker))

(mistty-deftest mistty-test-empty-screen-skips-intermediate (:type all)
  ;; Case 1: screen clears and stays empty -> no 'intermediate, only 'stable
  (mistty-send-text "echo -n 'read> '; read -s l; printf '\\e[2J\\e[H'; read -s l2")
  (mistty-send-and-wait-for-prompt :prompt "read> ")
  (let ((events nil)
        (mistty-stable-delay-s 0.1))
    (mistty--enqueue
     mistty--queue
     (mistty--interact test (interact)
       (cl-labels ((on-event (event)
                     (push (cons event (and (mistty--term-empty-screen-p mistty--term) t))
                           events)
                     (if (eq event 'stable)
                         (mistty--interact-done)
                       (throw 'mistty--interact-return #'on-event))))
         (mistty--interact-send interact "\C-m")
         (throw 'mistty--interact-return #'on-event))))
    (mistty-wait-for-output :test (lambda () (mistty--queue-empty-p mistty--queue)))
    (should (equal '((stable . t)) (nreverse events))))
  (mistty--send-string mistty-proc "\C-m")
  (mistty-wait-for-output :str "$ " :start mistty-sync-marker)

  ;; Case 2: screen clears briefly then prints content -> empty screen
  ;; does not trigger 'intermediate, non-empty content does.
  (mistty-send-text
   "echo -n 'r> '; read -s l; printf '\\e[2J\\e[H'; sleep 0.05; echo ok")
  (mistty-send-and-wait-for-prompt :prompt "r> ")
  (let ((events nil)
        (mistty-stable-delay-s 0.5))
    (mistty--enqueue
     mistty--queue
     (mistty--interact test (interact)
       (cl-labels ((on-event (event)
                     (push (cons event (and (mistty--term-empty-screen-p mistty--term) t))
                           events)
                     (if (or (eq event 'stable)
                             (mistty-test-find-p "ok" mistty-sync-marker))
                         (mistty--interact-done)
                       (throw 'mistty--interact-return #'on-event))))
         (mistty--interact-send interact "\C-m")
         (throw 'mistty--interact-return #'on-event))))
    (mistty-wait-for-output :test (lambda () (mistty--queue-empty-p mistty--queue)))
    (setq events (nreverse events))
    (should-not (member '(intermediate . t) events))
    (should (member '(intermediate . nil) events))))

(mistty-deftest mistty-test-prompt-opened-hook (:type all)
  (let ((called nil)
        (second-hook-called nil)
        (mistty-buf (current-buffer)))
    (add-hook 'mistty-prompt-opened-hook
              (lambda ()
                (should (eq (current-buffer) mistty-buf))
                (should (eq 'prompt (mistty-secondary-mode)))
                (should (equal (point) (marker-position mistty-sync-marker)))
                (push (mistty--scrolline-at-point) called)
                (goto-char (point-min))
                t)
              nil t)
    (add-hook 'mistty-prompt-opened-hook
              (lambda ()
                (should (equal (point) (marker-position mistty-sync-marker)))
                (push (mistty--scrolline-at-point) second-hook-called))
              nil t)

    (mistty-send-text "echo hello")
    (mistty-send-and-wait-for-prompt)
    (should (equal '(2) (nreverse called)))
    (should (equal '(2) (nreverse second-hook-called)))
    (should (equal (point) (mistty-cursor)))

    (setq called nil
          second-hook-called nil)
    (mistty-send-text "echo world")
    (mistty-send-and-wait-for-prompt)
    (should (equal '(4) (nreverse called)))
    (should (equal '(4) (nreverse second-hook-called)))
    (should (equal (point) (mistty-cursor)))))

(mistty-deftest mistty-test-prompt-opened-hook-regexp (:type all)
  (let ((called nil)
        (mistty-buf (current-buffer)))
    (mistty-send-text
     "printf 'say %s>> ' something; read something; echo something: $something")
    (mistty-send-command)
    (mistty-wait-for-output :str "say something")

    (add-hook 'mistty-prompt-opened-hook
              (lambda ()
                (should (eq (current-buffer) mistty-buf))
                (should (eq 'prompt (mistty-secondary-mode)))
                (push (buffer-substring-no-properties
                       (point) (line-end-position))
                      called))
              nil t)

    (mistty-run-command (insert "foo"))
    (should (equal '("say something>> foo") (nreverse called)))))

(mistty-deftest mistty-test-command-started-hook (:type all)
  (let ((called nil)
        (second-hook-called nil)
        (mistty-buf (current-buffer)))
    (add-hook 'mistty-command-started-hook
              (lambda (cmdline)
                (should (eq (current-buffer) mistty-buf))
                (push cmdline called)
                t)
              nil t)
    (add-hook 'mistty-command-started-hook
              (lambda (cmdline)
                (push cmdline second-hook-called))
              nil t)

    (mistty-send-text "echo hello")
    (mistty-send-and-wait-for-prompt)
    (should (equal '(nil) (nreverse called)))
    (should (equal '(nil) (nreverse second-hook-called)))

    (setq called nil
          second-hook-called nil)
    (mistty-send-text "echo world")
    (mistty-send-and-wait-for-prompt)
    (should (equal '(nil) (nreverse called)))
    (should (equal '(nil) (nreverse second-hook-called)))))

(defconst mistty-test-zsh-osc133-c-cmdline "
setopt no_prompt_sp
setopt no_prompt_cr

osc133_cmdline_url=''
function osc133_precmd() {
      printf '\\033]133;A\\007'
}
precmd_functions+=(osc133_precmd)

function osc133_preexec() {
      if [ -n \"$osc133_cmdline_url\" ]; then
            printf '\\033]133;C;cmdline_url=%s\\007' \"$osc133_cmdline_url\"
      else
            printf '\\033]133;C\\007'
      fi
}
preexec_functions+=(osc133_preexec)
")

(mistty-deftest mistty-test-command-started-hook-osc133-cmdline
    (:type alacritty :shell ((zsh mistty-test-zsh-osc133-c-cmdline)))
  (let ((called nil)
        (mistty-buf (current-buffer)))
    (add-hook 'mistty-command-started-hook
              (lambda (cmdline)
                (should (eq (current-buffer) mistty-buf))
                (push cmdline called))
              nil t)

    (mistty-send-text "osc133_cmdline_url='echo%20%22hello%20%E4%B8%96%E7%95%8C%22'")
    (mistty-send-and-wait-for-prompt)
    (should (equal '(nil) (nreverse called)))

    (setq called nil)
    (mistty-send-text "echo ignored")
    (mistty-send-and-wait-for-prompt)
    (should (equal '("echo \"hello 世界\"") (nreverse called)))

    (setq called nil)
    (mistty-send-text "osc133_cmdline_url=''")
    (mistty-send-and-wait-for-prompt)
    (should (equal '("echo \"hello 世界\"") (nreverse called)))

    (setq called nil)
    (mistty-send-text "echo plain")
    (mistty-send-and-wait-for-prompt)
    (should (equal '(nil) (nreverse called)))))

(defconst mistty-test-zsh-osc133-c-cmdline-q "
setopt no_prompt_sp
setopt no_prompt_cr

function osc133_precmd() {
      printf '\\033]133;A\\007'
}
precmd_functions+=(osc133_precmd)

function osc133_preexec() {
      printf '\\033]133;C;cmdline=%q\\007' \"$1\"
}
preexec_functions+=(osc133_preexec)
")

(defconst mistty-test-bash-osc133-c-cmdline-q "
osc133_in_prompt=0
function osc133_precmd() {
      printf '\\033]133;A\\007'
      osc133_in_prompt=1
}
PROMPT_COMMAND=osc133_precmd

function osc133_preexec() {
      if [ \"$osc133_in_prompt\" = 1 ]; then
            osc133_in_prompt=0
            printf '\\033]133;C;cmdline=%q\\007' \"$BASH_COMMAND\"
      fi
}
trap osc133_preexec DEBUG
")

(mistty-deftest mistty-test-command-started-hook-osc133-cmdline-q
    (:type alacritty
     :shell ((bash mistty-test-bash-osc133-c-cmdline-q)
             (zsh mistty-test-zsh-osc133-c-cmdline-q)))
  (let ((called nil)
        (mistty-buf (current-buffer)))
    (add-hook 'mistty-command-started-hook
              (lambda (cmdline)
                (should (eq (current-buffer) mistty-buf))
                (push cmdline called))
              nil t)

    (mistty-send-text "echo \"hello 世界\"")
    (mistty-send-and-wait-for-prompt)
    (should (equal '("echo \"hello 世界\"") (nreverse called)))

    (setq called nil)
    (mistty-send-text "echo 'a' $HOME")
    (mistty-send-and-wait-for-prompt)
    (should (equal '("echo 'a' $HOME") (nreverse called)))))

(mistty-deftest mistty-test-secondary-mode-changed-hook (:type all)
  (let ((called nil)
        (second-hook-called nil)
        (mistty-buf (current-buffer)))
    (should (eq 'prompt (mistty-secondary-mode)))
    (add-hook 'mistty-secondary-mode-changed-hook
              (lambda (mode)
                (should (eq (current-buffer) mistty-buf))
                (should (eq mode (mistty-secondary-mode)))
                (push mode called)
                t)
              nil t)
    (add-hook 'mistty-secondary-mode-changed-hook
              (lambda (mode)
                (push mode second-hook-called))
              nil t)

    ;; Unchanged mode does not trigger hook.
    (mistty--update-secondary-mode)
    (should (equal nil called))
    (should (equal nil second-hook-called))

    ;; off -> prompt
    (mistty-report-long-running-command 'test t)
    (should (equal '(off) (nreverse called)))
    (should (equal '(off) (nreverse second-hook-called)))
    (setq called nil
          second-hook-called nil)
    (mistty-report-long-running-command 'test nil)
    (should (equal '(prompt) (nreverse called)))
    (should (equal '(prompt) (nreverse second-hook-called)))

    ;; special-prompt -> prompt
    (setq called nil)
    (mistty-send-key 1 (kbd "C-r"))
    (mistty-wait-for-output :str "reverse-i-search" :start mistty-sync-marker)
    (should (equal '(special-prompt) (nreverse called)))
    (setq called nil)
    (mistty-send-key 1 (kbd "ESC"))
    (mistty-wait-for-output :str "$ " :cursor-at-end t :start mistty-sync-marker)
    (should (equal '(prompt) (nreverse called)))

    ;; running -> prompt
    (setq called nil)
    (mistty--send-string mistty-proc "read -p 'WAIT'\n")
    (mistty-wait-for-output :str "WAIT" :start mistty-sync-marker)
    (should (equal '(running) (nreverse called)))
    (setq called nil)
    (mistty--send-string mistty-proc "\n")
    (mistty-wait-for-output :test (lambda () (eq 'prompt (mistty-secondary-mode))))
    (should (equal '(prompt) (nreverse called)))

    ;; full -> prompt
    (setq called nil)
    (mistty--send-string
     mistty-proc "printf '\\e[?1049h'; read -p 'FS'; printf '\\e[?1049l'\n")
    (mistty-wait-for-output :start (point-min) :regexp "^FS")
    (should (eq 'full (car called)))
    (setq called nil)
    (mistty--send-string mistty-proc "\n")
    (mistty-wait-for-output :test (lambda () (eq 'prompt (mistty-secondary-mode))))
    (should (eq 'prompt (car called)))

    ;; dead
    (setq called nil)
    (mistty-send-text "exit")
    (mistty-send-command)
    (mistty-wait-for-output :test (lambda () (null mistty-proc)))
    (should (eq 'dead (car called)))))

(mistty-deftest mistty-test-sync-update-mode-single-chunk (:type all)
  (mistty-send-text "printf '\\e[?2026hhello world\\e[?2026l\\n'")
  (should (equal "hello world" (mistty-send-and-capture-command-output)))
  (should-not mistty--sync-update-mode)
  (should-not mistty--sync-update-mode-timer))

(mistty-deftest mistty-test-sync-update-mode-query (:type all)
  (let ((start (point)))
    (mistty--send-string
     mistty-proc
     (concat "stty -echo; "
             "printf '\\e[?2026$p'; read -r -d y r1; "
             "printf '\\e[?2026h\\e[?2026$p'; read -r -d y r2; "
             "printf '\\e[?2026l\\e[?2026$p'; read -r -d y r3; "
             "stty echo; "
             "printf 'RES:%s|%s|%s\\n' \"${r1}y\" \"${r2}y\" \"${r3}y\" | cat -v\n"))
    (mistty-wait-for-output :start start :regexp "^RES:.*$")
    (should (equal "RES:^[[?2026;2$y|^[[?2026;1$y|^[[?2026;2$y"
                   (match-string 0)))))

(mistty-deftest mistty-test-sync-update-mode-defers-refresh (:type all)
  (mistty--send-string
   mistty-proc
   "stty -echo; printf '\\e[?2026hDEFERRED''_OUTPUT\\n'; read -r _; printf '\\e[?2026l\'; read -r _; stty echo\n")
  (mistty-wait-for-output
   :test (lambda ()
           (and mistty--sync-update-mode mistty--need-refresh)))
  (should mistty--sync-update-mode-timer)
  (cancel-timer mistty--sync-update-mode-timer) ;; In case the test runs slow
  (should-not (save-excursion
                (goto-char (point-min))
                (search-forward "DEFERRED_OUTPUT" nil 'noerror)))

  ;; End sync update mode
  (mistty--send-string mistty-proc "\n")
  (mistty-wait-for-output :str "DEFERRED_OUTPUT")
  (should-not mistty--sync-update-mode)
  (should-not mistty--sync-update-mode-timer))

(mistty-deftest mistty-test-sync-update-mode-timeout (:type all)
  (mistty--send-string
   mistty-proc
   "printf '\\e[?2026hTIMEOUT''_OUTPUT\\n'; read -r _\n")
  (mistty-wait-for-output
   :test (lambda () (and mistty--sync-update-mode mistty--need-refresh)))
  (let ((timer mistty--sync-update-mode-timer)
        (has-timeout-output
         (lambda ()
           (save-excursion
             (goto-char (point-min))
             (search-forward "TIMEOUT_OUTPUT" nil 'noerror)))))
    (should-not (funcall has-timeout-output))
  
    ;; The timer times out. This forces a refresh so the output should
    ;; contain TIMEOUT_OUTPUT right away.
    (timer-event-handler timer)
    (should (funcall has-timeout-output))))


