;;; Tests compatibility with other packages -*- lexical-binding: t -*-

(require 'mistty)
(require 'test/mistty-testing)
(require 'thingatpt)
(require 'minibuffer)
(require 'cua-base)

(require 'yasnippet nil 'noerror)
(require 'tempel nil 'noerror)

(ert-deftest mistty-test-detect-foreign-overlay-cua-rectangle/alacritty ()
  (let ((orig-cua-mode cua-mode)
        (mistty-terminal-type 'alacritty))
    (unwind-protect
        (mistty-with-test-buffer (:selected t :shell fish :type alacritty)
          (mistty-test-detect-foreign-overlay-cua-rectangle))
      (cua-mode (if orig-cua-mode nil -1)))))

(ert-deftest mistty-test-detect-foreign-overlay-cua-rectangle/eterm ()
  (let ((orig-cua-mode cua-mode)
        (mistty-terminal-type 'eterm))
    (unwind-protect
        (mistty-with-test-buffer (:selected t :shell fish :type eterm)
          (mistty-test-detect-foreign-overlay-cua-rectangle))
      (cua-mode (if orig-cua-mode nil -1)))))

(defun mistty-test-detect-foreign-overlay-cua-rectangle ()
  (let ((mistty-detect-foreign-overlays t))
    ;; CUA rectangle mark mode is an example of an interactive command
    ;; that uses overlays. It has the advantage of being built-in.
    ;; Other examples would be template engines, such as yasnippet and
    ;; templ.
    (cua-mode 'on)
    (mistty-send-text "for i in a b c\necho $i\nend")
    (mistty-test-goto "in")
    (execute-kbd-macro (kbd "C-<return> <down> <right> <right> b o o SPC"))
    (mistty-wait-for-output :test (lambda ()
                                    (memq 'mistty-overlays mistty--inhibit)))
    (should (mistty-long-running-command-p))

    (should (equal (concat "$ for i in boo a b c\n"
                           "      echo<> boo $i\n"
                           "  end")
                   (mistty-test-content :show (point))))
    (execute-kbd-macro (kbd "C-<return>"))
    (mistty-wait-for-output :str "boo a b c" :start (point-min))
    (mistty-wait-for-output :test (lambda ()
                                    (not mistty--inhibit)))
    (should-not (mistty-long-running-command-p))
    (should (equal (concat "$ for i in boo a b c\n"
                           "      echo<> boo $i\n"
                           "  end")
                   (mistty-test-content :show (point))))))

(mistty-deftest mistty-compat-test-hippie-expand (:type all)
  (mistty-send-text "echo hello, hullo, hallo, hi")
  (mistty-send-and-wait-for-prompt)

  (let ((hippie-expand-try-functions-list '(try-expand-dabbrev))
        (start (point)))

    (mistty-send-text "echo h")
    (should (equal "echo h<>"
                   (mistty-test-content :start start :show (point))))

    (mistty-run-command
     (let ((this-command 'hippie-expand)
           (last-command nil))
       (call-interactively 'hippie-expand)))
    (should (equal "echo hi<>"
                   (mistty-test-content :start start :show (point))))

    (mistty-run-command
     (let ((this-command 'hippie-expand)
           (last-command 'hippie-expand))
       (call-interactively 'hippie-expand)))
    (should (equal "echo hallo<>"
                   (mistty-test-content :start start :show (point))))))

(mistty-deftest mistty-compat-test-hippie-expand-fullscreen
    (:selected t :type all :shell ((bash "function testcmd {\n"
                                         "  printf '\\e[?1049h\\e[H' \n"
                                         "  read -p 'FS: ' val\n"
                                         "  printf '\\e[?1049lRESULT: %s\\n' \"$val\"\n"
                                         "}\n")))
  (mistty-send-text "echo hello, hullo, hallo, hi")
  (mistty-send-and-wait-for-prompt)

  (mistty-send-text "testcmd")
  (mistty-send-command)
  (mistty-wait-for-output :regexp "^FS: ")
  (should mistty-fullscreen)

  (let ((hippie-expand-try-functions-list '(try-expand-dabbrev)))
    (mistty-send-text "h")
    (should (equal "FS: h<><1>"
                   (mistty-test-content
                    :start mistty-sync-marker
                    :show (list (point) (mistty-cursor)))))

    (mistty-run-command
     (let ((this-command 'hippie-expand)
           (last-command nil))
       (call-interactively 'hippie-expand)))
    (mistty-wait-for-output :str "FS: hi" :cursor-at-end t)
    (should (equal "FS: hi<><1>"
                   (mistty-test-content
                    :start mistty-sync-marker
                    :show (list (point) (mistty-cursor)))))

    (mistty-run-command
     (let ((this-command 'hippie-expand)
           (last-command 'hippie-expand))
       (call-interactively 'hippie-expand)))
    (mistty-wait-for-output :str "FS: hallo" :cursor-at-end t)
    (should (equal "FS: hallo<><1>"
                   (mistty-test-content
                    :start mistty-sync-marker
                    :show (list (point) (mistty-cursor))))))

  (execute-kbd-macro (kbd "RET"))
  (mistty-wait-for-output :str "RESULT: hallo")
  (should-not mistty-fullscreen))

(mistty-deftest mistty-compat-test-yas-expand
    (:selected t :type all :features yasnippet)
  (yas-define-snippets
   'mistty-mode
   ;; (KEY TEMPLATE NAME ...)
   '(("bif" "if ${1}; then ${0}; fi" "bif")))
  (yas-minor-mode-on)
  (keymap-local-set "C-c y" #'yas-expand)
  (mistty-send-text "bif")
  (execute-kbd-macro (kbd "C-c y t r u e TAB e c h o SPC o k TAB"))
  (mistty-wait-for-output :test (lambda () (not mistty--inhibit)))
  (mistty-wait-for-output :str "echo ok")
  (should-not mistty--inhibit)
  (should (equal "$ if true; then echo ok; fi<>"
                 (mistty-test-content :show (point))))
  (should (equal "ok" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-compat-yas-expand-multiline
    (:selected t: :type all :features yasnippet)
  (yas-define-snippets
   'mistty-mode
   ;; (KEY TEMPLATE NAME ...)
   '(("bif" "if ${1}\nthen ${0}\nfi" "bif")))
  (yas-minor-mode-on)
  (keymap-local-set "C-c y" #'yas-expand)
  (mistty-send-text "bif")
  (execute-kbd-macro (kbd "C-c y t r u e TAB e c h o SPC o k TAB"))
  (mistty-wait-for-output :test (lambda () (not mistty--inhibit)))
  (mistty-wait-for-output :str "echo ok")
  (should-not mistty--inhibit)
  (should (equal "$ if true\nthen echo ok\nfi<>"
                 (mistty-test-content :show (point))))
  (should (equal "ok" (mistty-send-and-capture-command-output))))

(mistty-deftest mistty-compat-yas-expand-multiline-fish
    (:shell fish :selected t :type all :features yasnippet)
  (yas-define-snippets
   'mistty-mode
   ;; (KEY TEMPLATE NAME ...)
   '(("fif" "if ${1}\n${0}\nend" "fif")))
  (yas-minor-mode-on)
  (keymap-local-set "C-c y" #'yas-expand)
  (mistty-send-text "fif")
  (execute-kbd-macro (kbd "C-c y t r u e TAB e c h o SPC o k TAB"))
  (mistty-wait-for-output :test (lambda () (not mistty--inhibit)))
  (mistty-wait-for-output :test (lambda () (mistty--queue-empty-p mistty--queue)))
  (should (equal (concat "$ if true\n"
                         "      echo ok\n"
                         "  end<>")
                 (mistty-test-content :show (point))))
  (mistty-send-and-wait-for-prompt)
  (should (equal (concat "$ if true\n"
                         "      echo ok\n"
                         "  end\n"
                         "ok\n"
                         "$ <>")
                 (mistty-test-content :show (point)))))

(mistty-deftest mistty-compat-yas-expand-multiline-fish-insert
    (:shell fish :selected t :type all :features yasnippet)
  (yas-define-snippets
   'mistty-mode
   ;; (KEY TEMPLATE NAME ...)
   '(("fif" "if ${1}\n${0}\nend" "fif")))
  (yas-minor-mode-on)
  (keymap-local-set "C-c y" #'yas-expand)
  (mistty-send-text "fif")
  (execute-kbd-macro (kbd "C-c y"))
  (mistty-run-command
   (insert "true"))
  (execute-kbd-macro (kbd "TAB"))
  (mistty-run-command
   (insert "echo ok"))
  (execute-kbd-macro (kbd "TAB"))
  (mistty-wait-for-output :test (lambda () (not mistty--inhibit)))
  (mistty-wait-for-output :test (lambda () (mistty--queue-empty-p mistty--queue)))
  (should (equal (concat "$ if true\n"
                         "      echo ok\n"
                         "  end<>")
                 (mistty-test-content :show (point))))
  (mistty-send-and-wait-for-prompt)
  (should (equal (concat "$ if true\n"
                         "      echo ok\n"
                         "  end\n"
                         "ok\n"
                         "$ <>")
                 (mistty-test-content :show (point)))))

(mistty-deftest mistty-compat-test-yas-expand-fullscreen
    (:selected t :type all :features yasnippet
               :shell ((bash "function testcmd {\n"
                             "  printf '\\e[?1049h\\e[H' \n"
                             "  read -p 'FS: ' val\n"
                             "  printf '\\e[?1049lRESULT: %s\\n' \"$val\"\n"
                             "}\n")))
  (yas-define-snippets
   'mistty-mode
   ;; (KEY TEMPLATE NAME ...)
   '(("bif" "if ${1}; then ${0}; fi" "bif")))
  (yas-minor-mode-on)
  (keymap-local-set "C-c y" #'yas-expand)

  (mistty-send-text "testcmd")
  (mistty-send-command)
  (mistty-wait-for-output :regexp "^FS: ")
  (should mistty-fullscreen)
  (should (eq 'full (mistty-secondary-mode)))

  (mistty-send-text "bif")
  (execute-kbd-macro (kbd "C-c y"))
  (mistty-wait-for-output :test (lambda () mistty--inhibit))
  (should (mistty-long-running-command-p))
  (should (eq 'off (mistty-secondary-mode)))

  (execute-kbd-macro (kbd "t r u e TAB e c h o SPC o k TAB"))
  (mistty-wait-for-output :test (lambda () (not mistty--inhibit)))
  (mistty-wait-for-output :str "if true; then echo ok; fi" :cursor-at-end t)
  (should-not mistty--inhibit)
  (should (eq 'full (mistty-secondary-mode)))
  (should (equal "FS: if true; then echo ok; fi<><1>"
                 (mistty-test-content
                  :start mistty-sync-marker
                  :show (list (point) (mistty-cursor)))))

  (execute-kbd-macro (kbd "RET"))
  (mistty-wait-for-output :str "RESULT: if true; then echo ok; fi")
  (should-not mistty-fullscreen))

(ert-deftest mistty-compat-test-wrap-capf/alacritty ()
  (let ((completion-at-point-functions (list #'mistty-compat-test-capf))
        (completion-in-region-function #'mistty-compat-test-completion-in-region)
        (mistty-wrap-capf-functions t))
    (mistty-with-test-buffer (:shell fish :type alacritty)
      (mistty-compat-test-wrap-capf))))


(ert-deftest mistty-compat-test-wrap-capf/eterm ()
  (let ((completion-at-point-functions (list #'mistty-compat-test-capf))
        (completion-in-region-function #'mistty-compat-test-completion-in-region)
        (mistty-wrap-capf-functions t))
    (mistty-with-test-buffer (:shell fish :type eterm)
      (mistty-compat-test-wrap-capf))))

(defun mistty-compat-test-wrap-capf ()
  (let (start)
    (mistty-send-text "echo hello")
    (mistty-send-and-wait-for-prompt)

    (setq start (pos-bol))

    ;; hello should be suggested
    (let ((start (point)))
      (mistty-send-text "echo h")
      (mistty-wait-for-output :str "echo hello" :start start))
    (should (equal "$ echo h<>ello"
                   (mistty-test-content
                    :start start :show (point))))
    (mistty-run-command
     (completion-at-point))

    ;; hallo doesn't start with hello, but it does start with h.
    (should (equal "$ echo hallo<>"
                   (mistty-test-content
                    :start start :show (point))))))

(ert-deftest mistty-compat-test-wrap-capf-in-scrollback-region/alarcitty ()
  (let ((completion-at-point-functions (list #'mistty-compat-test-capf))
        (completion-in-region-function #'mistty-compat-test-completion-in-region)
        (mistty-wrap-capf-functions t))
    (mistty-with-test-buffer (:shell fish :type alacritty)
      (mistty-compat-test-wrap-capf-in-scrollback-region))))

(ert-deftest mistty-compat-test-wrap-capf-in-scrollback-region/eterm ()
  (let ((completion-at-point-functions (list #'mistty-compat-test-capf))
        (completion-in-region-function #'mistty-compat-test-completion-in-region)
        (mistty-wrap-capf-functions t))
    (mistty-with-test-buffer (:shell fish :type eterm)
      (mistty-compat-test-wrap-capf-in-scrollback-region))))

(defun mistty-compat-test-wrap-capf-in-scrollback-region ()
  (mistty-send-text "echo hel")
  (mistty-send-and-wait-for-prompt)

  (mistty-test-goto-after "echo h")
  (should (equal
           (concat "$ echo h<>el\n"
                   "hel\n"
                   "$")
           (mistty-test-content
            :show (point))))
  (mistty-run-command
   (completion-at-point))

  ;; completion-at-point should have seen "hel" not just h "h"
  (should (equal
           (concat "$ echo hello<>\n"
                   "hel\n"
                   "$")
           (mistty-test-content
            :show (point)))))

(ert-deftest mistty-compat-test-wrap-capf-disabled/alacritty ()
  (let ((completion-at-point-functions (list #'mistty-compat-test-capf))
        (completion-in-region-function #'mistty-compat-test-completion-in-region)
        (mistty-wrap-capf-functions nil))
  (mistty-with-test-buffer (:shell bash :type alacritty)
    (mistty-compat-test-wrap-capf-disabled))))


(ert-deftest mistty-compat-test-wrap-capf-disabled/eterm ()
  (let ((completion-at-point-functions (list #'mistty-compat-test-capf))
        (completion-in-region-function #'mistty-compat-test-completion-in-region)
        (mistty-wrap-capf-functions nil))
  (mistty-with-test-buffer (:shell bash :type eterm)
    (mistty-compat-test-wrap-capf-disabled))))

(defun mistty-compat-test-wrap-capf-disabled ()
  (let (start)
    (mistty-send-text "echo hello")
    (mistty-send-and-wait-for-prompt)

    (setq start (pos-bol))

    (mistty-send-text "echo ho")
    (mistty-run-command
     (goto-char (1- (point))))
    (should (equal "$ echo h<>o"
                   (mistty-test-content
                    :start start :show (point))))

    (mistty-run-command
     (completion-at-point))

    ;; completion-at-point should have seen "ho" not just "h"
    (should (equal "$ echo ho!ho!ho!<>"
                   (mistty-test-content
                    :start start :show (point))))))

(defun mistty-compat-test-capf ()
  "Test function for `completion-at-point-functions'."
  (let ((bounds (bounds-of-thing-at-point 'word)))
    (list (car bounds) (cdr bounds)
          (list "ho!ho!ho!" "hi" "hello" "hallo"))))

(defun mistty-compat-test-completion-in-region (start end collection &optional _)
  "Strange `completion-in-region-function'.

It overwrites START-END with the *last* element of COLLECTION
that starts with the text currently between START and END."
  (let ((text (buffer-substring-no-properties start end)))
    (when-let* ((replacement (car
                             (last
                              (delq nil
                                    (mapcar (lambda (completion)
                                              (when (string-prefix-p text completion)
                                                completion))
                                            collection))))))
      (goto-char start)
      (delete-region start end)
      (insert replacement))))

(mistty-deftest mistty-compat-test-tempel-smoke (:shell none :features tempel)
  ;; This makes sure that the tempel integration works at all
  (ert-with-test-buffer ()
    (let* ((mistty-test-tempel-templates '((test "THIS IS A TEST")))
           (tempel-template-sources (list (lambda () mistty-test-tempel-templates))))
      (tempel-insert 'test)
      (should (equal "THIS IS A TEST" (mistty-test-content))))))

(mistty-deftest mistty-compat-test-tempel-detect-overlays/alacritty (:type all :selected t :features tempel)
  (let* ((mistty-test-tempel-templates '((test "for " p " in " p "; do " p "; done")))
         (tempel-template-sources (list (lambda () mistty-test-tempel-templates))))
    (keymap-local-set "C-c n" #'tempel-next)
    (keymap-local-set "C-c d" #'tempel-done)
    (mistty-run-command
     (tempel-insert 'test))
    (mistty-wait-for-output :test (lambda () mistty--inhibit))
    (execute-kbd-macro (kbd "i C-c n a SPC b SPC c C-c n e c h o SPC $ i C-c d"))
    (mistty-wait-for-output :test (lambda () (not mistty--inhibit)))
    (mistty-wait-for-output :str "for i in a b c; do echo $i; done")))

(mistty-deftest mistty-compat-test-tempel-detect-overlays-fullscreen
    (:type all :selected t :features tempel
           :shell ((bash "function testcmd {\n"
                         "  printf '\\e[?1049h\\e[H' \n"
                         "  read -p 'FS: ' val\n"
                         "  printf '\\e[?1049lRESULT: %s\\n' \"$val\"\n"
                         "}\n")))
  (mistty-send-text "testcmd")
  (mistty-send-command)
  (mistty-wait-for-output :regexp "^FS: ")
  (should mistty-fullscreen)
  (should (eq 'full (mistty-secondary-mode)))

  (let* ((mistty-test-tempel-templates '((test "for " p " in " p "; do " p "; done")))
         (tempel-template-sources (list (lambda () mistty-test-tempel-templates))))
    (keymap-local-set "C-c n" #'tempel-next)
    (keymap-local-set "C-c d" #'tempel-done)
    (mistty-run-command
     (tempel-insert 'test))
    (mistty-wait-for-output :test (lambda () mistty--inhibit))
    (should (eq 'off (mistty-secondary-mode)))
    (execute-kbd-macro (kbd "i C-c n a SPC b SPC c C-c n e c h o SPC $ i C-c d"))
    (mistty-wait-for-output :test (lambda () (not mistty--inhibit)))
    (mistty-wait-for-output :str "for i in a b c; do echo $i; done" :cursor-at-end t)
    (should (eq 'full (mistty-secondary-mode))))

  (execute-kbd-macro (kbd "RET"))
  (mistty-wait-for-output :str "RESULT: for i in a b c; do echo $i; done")
  (should-not mistty-fullscreen))

(mistty-deftest mistty-compat-goto-address-mode/alacritty (:turtles t :shell none)
  (unwind-protect
      (progn
        (global-goto-address-mode)
        (mistty-with-test-buffer (:selected t :type alacritty)
          (mistty-compat-goto-address-mode)))
    (global-goto-address-mode -1)))


(mistty-deftest mistty-compat-goto-address-mode/eterm (:turtles t :shell none)
  (unwind-protect
      (progn
        (global-goto-address-mode)
        (mistty-with-test-buffer (:selected t :type eterm)
          (mistty-compat-goto-address-mode)))
    (global-goto-address-mode -1)))

(defun mistty-compat-goto-address-mode ()
  (mistty-send-text "echo http://www.example.com/")
  (redisplay t) ;; force fontification
  (mistty-send-and-wait-for-prompt)
  (redisplay t)
  (goto-char (point-min))
  (search-forward "http://www.example.com")
  (should (mistty-test-has-goto-address-overlay-at (match-beginning 0)))
  (search-forward "http://www.example.com")
  (should (mistty-test-has-goto-address-overlay-at (match-beginning 0))))

(defun mistty-test-has-goto-address-overlay-at (pos)
  "Check whether POS has goto-address overlays."
  (when (delq nil (mapcar (lambda (ov) (overlay-get ov 'goto-address))
                          (overlays-at pos)))
    t))

(mistty-deftest mistty-compat-test-expand-abbrev-disabled (:selected t :type all)
  (let ((local-abbrev-table (make-abbrev-table)))
    (define-abbrev local-abbrev-table "eh" "echo hello")
    (define-abbrev local-abbrev-table "wld" "world")

    (abbrev-mode -1)
    (should-not abbrev-mode)
    (execute-kbd-macro (kbd "e h SPC"))
    (mistty-wait-for-output :str "$ eh " :cursor-at-end t)
    (should (equal "$ eh <><1>"
                   (mistty-test-content :show (list (point) (mistty-cursor)))))))

(mistty-deftest mistty-compat-test-expand-abbrev-with-space (:selected t :type all)
  (let ((local-abbrev-table (make-abbrev-table)))
    (define-abbrev local-abbrev-table "eh" "echo hello")
    (define-abbrev local-abbrev-table "wld" "world")

    (abbrev-mode 1)
    (execute-kbd-macro (kbd "e h SPC"))
    (mistty-wait-for-output :str "echo hello ")
    (mistty-wait-for-output :test (lambda () (mistty--queue-empty-p mistty--queue)))
    (should (equal "$ echo hello <><1>"
                   (mistty-test-content :show (list (point) (mistty-cursor)))))
    (execute-kbd-macro (kbd "w l d SPC"))
    (mistty-wait-for-output :str "echo hello world ")
    (mistty-wait-for-output :test (lambda () (mistty--queue-empty-p mistty--queue)))
    (should (equal "$ echo hello world <><1>"
                   (mistty-test-content :show (list (point) (mistty-cursor)))))
    (should (equal "hello world" (mistty-send-and-capture-command-output)))))

(mistty-deftest mistty-compat-test-expand-abbrev-multiple (:selected t :type all)
  (let ((local-abbrev-table (make-abbrev-table)))
    (define-abbrev local-abbrev-table "eh" "echo hello")
    (define-abbrev local-abbrev-table "wld" "world")

    (abbrev-mode 1)
    (execute-kbd-macro (kbd "e h SPC w l d SPC"))
    (mistty-wait-for-output :str "world ")
    (mistty-wait-for-output :test (lambda () (mistty--queue-empty-p mistty--queue)))
    (should (equal "$ echo hello world <><1>"
                   (mistty-test-content :show (list (point) (mistty-cursor)))))
    (should (equal "hello world" (mistty-send-and-capture-command-output)))))

(mistty-deftest mistty-compat-test-expand-abbrev-with-punctuation (:selected t :type all)
  (let ((local-abbrev-table (make-abbrev-table)))
    (define-abbrev local-abbrev-table "eh" "echo hello")
    (define-abbrev local-abbrev-table "wld" "world")

    (abbrev-mode 1)
    (execute-kbd-macro (kbd "e h ."))
    (mistty-wait-for-output :str "hello")
    (mistty-wait-for-output :test (lambda () (mistty--queue-empty-p mistty--queue)))
    (should (equal "$ echo hello.<><1>"
                   (mistty-test-content :show (list (point) (mistty-cursor)))))))

(mistty-deftest mistty-compat-test-expand-abbrev-in-line (:selected t :type all)
  (let ((local-abbrev-table (make-abbrev-table)))
    (define-abbrev local-abbrev-table "eh" "echo hello")
    (define-abbrev local-abbrev-table "wld" "world")

    (abbrev-mode 1)
    (let ((start (pos-bol)))
      (mistty-send-text "world")
      (mistty-run-command (backward-word))
      (mistty-wait-for-output :test (lambda () (= (point) (mistty-cursor))))
      (execute-kbd-macro (kbd "e h SPC"))
      (mistty-wait-for-output :str "echo hello world" :start start)
      (mistty-wait-for-output :test (lambda () (mistty--queue-empty-p mistty--queue)))
      (should (equal "$ echo hello <><1>world"
                     (mistty-test-content
                      :start start
                      :show (list (point) (mistty-cursor)))))
      (should (equal "hello world" (mistty-send-and-capture-command-output))))))

(mistty-deftest mistty-compat-test-expand-abbrev-at-eol-not-echoed (:selected t :type all)
  (let ((local-abbrev-table (make-abbrev-table)))
    (define-abbrev local-abbrev-table "eh" "echo hello")
    (define-abbrev local-abbrev-table "wld" "world")
    (abbrev-mode 1)

    ;; Fast typer: RET pressed before "eh" is echoed back.
    (execute-kbd-macro (kbd "e h RET"))
    (mistty-wait-for-output :str "\n$ " :cursor-at-end t)
    (should (equal "$ echo hello\nhello\n$ <><1>"
                   (mistty-test-content
                    :show (list (point) (mistty-cursor)))))))

(mistty-deftest mistty-compat-test-expand-abbrev-at-eol-fully-echoed (:selected t :type all)
  (let ((local-abbrev-table (make-abbrev-table)))
    (define-abbrev local-abbrev-table "eh" "echo hello")
    (define-abbrev local-abbrev-table "wld" "world")
    (abbrev-mode 1)

    (mistty-run-command
     (let ((this-command 'mistty-self-insert))
       (mistty-self-insert 1 ?e)))
    (mistty-wait-for-output :str "$ e" :cursor-at-end t)
    (mistty-run-command
     (let ((this-command 'mistty-self-insert)
           (last-command 'mistty-self-insert))
       (mistty-self-insert 1 ?h)))
    (mistty-wait-for-output :str "$ eh" :cursor-at-end t)
    (should-not mistty--self-insert-line)
    (mistty-run-command
     (let ((this-command 'mistty-send-command)
           (last-command 'mistty-self-insert))
       (mistty-send-command)))
    (mistty-wait-for-output :str "\n$ " :cursor-at-end t)
    (should (equal "$ echo hello\nhello\n$ <><1>"
                   (mistty-test-content
                    :show (list (point) (mistty-cursor)))))))

(mistty-deftest mistty-compat-test-expand-abbrev-at-eol-half-echoed (:selected t :type all)
  (let ((local-abbrev-table (make-abbrev-table)))
    (define-abbrev local-abbrev-table "eh" "echo hello")
    (define-abbrev local-abbrev-table "wld" "world")
    (abbrev-mode 1)

    (mistty-run-command
     (let ((this-command 'mistty-self-insert))
       (mistty-self-insert 1 ?e)))
    (mistty-wait-for-output :str "$ e" :cursor-at-end t)
    (should-not mistty--self-insert-line)
    (execute-kbd-macro (kbd "h RET"))
    (mistty-wait-for-output :str "\n$ " :cursor-at-end t)
    (should (equal "$ echo hello\nhello\n$ <><1>"
                   (mistty-test-content
                    :show (list (point) (mistty-cursor)))))))

(mistty-deftest mistty-compat-test-expand-abbrev-at-eol-multiple (:selected t :type all)
  (let ((local-abbrev-table (make-abbrev-table)))
    (define-abbrev local-abbrev-table "eh" "echo hello")
    (define-abbrev local-abbrev-table "wld" "world")
    (abbrev-mode 1)

    (execute-kbd-macro (kbd "e h SPC w l d RET"))
    (mistty-wait-for-output :str "\n$ " :cursor-at-end t)
    (should (equal "$ echo hello world\nhello world\n$ <><1>"
                   (mistty-test-content
                    :show (list (point) (mistty-cursor)))))))

(mistty-deftest mistty-compat-test-expand-abbrev-at-eol-not-typed (:selected t :type all)
  (let ((local-abbrev-table (make-abbrev-table)))
    (define-abbrev local-abbrev-table "eh" "echo hello")
    (define-abbrev local-abbrev-table "wld" "world")
    (abbrev-mode 1)

    ;; Text not typed with mistty-self-insert must not expand on RET.
    (mistty-send-text "echo wld")
    (let ((last-command nil))
      (execute-kbd-macro (kbd "RET")))
    (mistty-wait-for-output :str "\n$ " :cursor-at-end t)
    (should (equal "$ echo wld\nwld\n$ <><1>"
                   (mistty-test-content
                    :show (list (point) (mistty-cursor)))))))

(mistty-deftest mistty-compat-test-expand-abbrev-at-eol-non-echoing (:selected t :type all)
  (let ((local-abbrev-table (make-abbrev-table)))
    (define-abbrev local-abbrev-table "eh" "echo hello")
    (define-abbrev local-abbrev-table "wld" "world")
    (abbrev-mode 1)

    ;; Non-echoing prompt (e.g. password): must not expand abbrev.
    (let ((mistty-timeout-s 0.2)
          (mistty-expected-issues '(hard-timeout)))
      (mistty-send-text "read -s -p 'PW: ' pw; printf '\\nGOT:%s\\n' \"$pw\"")
      (mistty-send-command)
      (mistty-wait-for-output :str "PW: ")
      (execute-kbd-macro (kbd "e h RET"))
      (mistty-wait-for-output :str "\n$ " :cursor-at-end t)
      (should-not mistty-expected-issues)
      (should (string-match-p "GOT:eh\n" (mistty-test-content))))))

(mistty-deftest mistty-compat-test-expand-abbrev-at-eol-disabled (:selected t :type all)
  (let ((local-abbrev-table (make-abbrev-table)))
    (define-abbrev local-abbrev-table "eh" "echo hello")
    (define-abbrev local-abbrev-table "wld" "world")
    (abbrev-mode -1)

    (execute-kbd-macro (kbd "e c h o SPC w l d RET"))
    (mistty-wait-for-output :str "\n$ " :cursor-at-end t)
    (should (equal "$ echo wld\nwld\n$ <><1>"
                   (mistty-test-content
                    :show (list (point) (mistty-cursor)))))))

(mistty-deftest mistty-compat-test-expand-abbrev-at-eol-newline (:selected t :type all)
  (let ((local-abbrev-table (make-abbrev-table)))
    (define-abbrev local-abbrev-table "eh" "echo 'hello")
    (abbrev-mode 1)

    ;; S-<return> inserts a newline in a way that doesn't submit the
    ;; command. It should also expand abbrevs.
    (execute-kbd-macro (kbd "e h S-<return> w o r l d '"))
    (mistty-wait-for-output :str "world'")
    (should (equal "$ echo 'hello\nworld'<><1>"
                   (mistty-test-content
                    :show (list (point) (mistty-cursor)))))))

(mistty-deftest mistty-compat-test-expand-abbrev-at-eol-chained (:selected t :type all)
  (let ((local-abbrev-table (make-abbrev-table)))
    (define-abbrev local-abbrev-table "eh" "echo 'hello")
    (abbrev-mode 1)

    (execute-kbd-macro (kbd "e h ' RET"))
    (mistty-wait-for-output :str "\n$ " :cursor-at-end t)
    (should (equal "$ echo 'hello'\nhello\n$ <><1>"
                   (mistty-test-content
                    :show (list (point) (mistty-cursor)))))))
