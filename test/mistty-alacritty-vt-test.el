;;; Tests the module mistty-alacritty-vt -*- lexical-binding: t -*-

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
(require 'mistty-alacritty) ; loads mistty-alacritty-vt
(require 'test/mistty-testing)
(require 'turtles nil 'noerror)

(mistty-alacritty-load)

(when (eval-when-compile (featurep 'mistty-alacritty-vt))
  (defun mistty-test-process-bytes (vterm data)
    "Have VTERM process DATA and return responses."
    (let ((capture))
      (mistty-alacritty-vt-process-bytes
       vterm data
       (lambda (data)
         (push data capture)))
      (nreverse capture))))

(mistty-deftest mistty-alacritty-vt-render (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil))
        (cursor (make-marker)))
    ;; fill the screen
    (mistty-alacritty-vt-process-bytes term "\r0 " #'ignore)
    (dotimes (i 9)
      (mistty-alacritty-vt-process-bytes term (format "\r\n%d" (1+ i)) #'ignore))
    (ert-with-test-buffer ()
        (insert "---\n") ; before point; will not be overwritten
        (save-excursion
          (insert "===\n")) ; after point; will be overwritten
        (mistty-alacritty-vt-render term cursor 0)
        (should
         (equal
          (concat
           "---\n"
           "0 \n"
           "1\n"
           "2\n"
           "3\n"
           "4\n"
           "5\n"
           "6\n"
           "7\n"
           "8\n"
           "9<>\n")
          (mistty-test-content :trim nil :show cursor))))))

(mistty-deftest mistty-alacritty-vt-render-skip-above-screen (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil))
        (cursor (make-marker)))
    ;; fill the screen with 10 lines (0 to 9)
    (mistty-alacritty-vt-process-bytes term "\r0 " #'ignore)
    (dotimes (i 9)
      (mistty-alacritty-vt-process-bytes term (format "\r\n%d" (1+ i)) #'ignore))
    (ert-with-test-buffer ()
      ;; skip above line 4 (lines 0..3 are skipped)
      (should (equal (cons (point-min) 4)
                     (mistty-alacritty-vt-render term cursor 4)))
      (should
       (equal
        (concat
         "4\n"
         "5\n"
         "6\n"
         "7\n"
         "8\n"
         "9<>\n")
        (mistty-test-content :trim nil :show cursor))))

    ;; skip above line 8 (lines 0..7 are skipped)
    (erase-buffer)
    (should (equal (cons (point-min) 8)
                   (mistty-alacritty-vt-render term cursor 8)))
    (should
     (equal
      (concat
       "8\n"
       "9<>\n")
      (mistty-test-content :trim nil :show cursor)))))

(mistty-deftest mistty-alacritty-vt-render-skip-above-damage (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil))
        (cursor (make-marker)))
    (mistty-alacritty-vt-process-bytes term "\r0" #'ignore)
    (dotimes (i 9)
      (mistty-alacritty-vt-process-bytes term (format "\r\n%d" (1+ i)) #'ignore))
    (ert-with-test-buffer ()
      ;; First render skipping lines 0..3
      (should (equal (cons (point-min) 4)
                     (mistty-alacritty-vt-render term cursor 4)))
      (should
       (equal
        "4\n5\n6\n7\n8\n9<>\n"
        (mistty-test-content :trim nil :show cursor)))

      ;; Mark existing text with a property to detect re-rendering
      (put-text-property (point-min) (point-max) 'existing 1)

      ;; Modify line 6 on the screen
      ;; Cursor is on line 9. Move 3 lines up (\e[3A) to line 6, write "x"
      (mistty-alacritty-vt-process-bytes term "\e[3A\rx" #'ignore)
      (goto-char (point-min))
      (should (equal (cons (point-min) 4)
                     (mistty-alacritty-vt-render term cursor 4)))
      (should
       (equal
        "[4\n5\n]x<>\n[7\n8\n]9\n"
        (mistty-test-content :trim nil :show cursor :show-property '(existing 1))))

      ;; Now modify line 1, which is above skip_above (4)
      (mistty-alacritty-vt-process-bytes term "\e[5A\ry" #'ignore)
      (goto-char (point-min))
      (should (equal (cons (point-min) 4)
                     (mistty-alacritty-vt-render term cursor 4)))
      (should
       (equal
        "4\n5\nx\n7\n8\n9\n"
        (mistty-test-content :trim nil))))))

(mistty-deftest mistty-alacritty-vt-render-skip-above-scrollback (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil))
        (cursor (make-marker)))
    (mistty-alacritty-vt-enable-scrollback term)
    ;; Write 20 lines (0 to 19): 10 in scrollback (0..9), 10 on screen (10..19)
    (mistty-alacritty-vt-process-bytes term "\r0" #'ignore)
    (dotimes (i 19)
      (mistty-alacritty-vt-process-bytes term (format "\r\n%d" (1+ i)) #'ignore))
    (ert-with-test-buffer ()
      ;; skip above line 5: scrollback 0..4 skipped, 5..9 rendered, screen 10..19 rendered
      (should (equal (cons 11 10)
                     (mistty-alacritty-vt-render term cursor 5)))
      ;; Screen begins after "5\n6\n7\n8\n9\n" (which is 10 chars, 1-based pos 11)
      (should
       (equal
        (concat
         "5\n6\n7\n8\n9\n"
         "10\n11\n12\n13\n14\n15\n16\n17\n18\n19<>\n")
        (mistty-test-content :trim nil :show cursor)))))

  ;; Now test skipping all scrollback (skip_above = screen_top = 10)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil))
        (cursor (make-marker)))
    (mistty-alacritty-vt-enable-scrollback term)
    (mistty-alacritty-vt-process-bytes term "\r0" #'ignore)
    (dotimes (i 19)
      (mistty-alacritty-vt-process-bytes term (format "\r\n%d" (1+ i)) #'ignore))
    (ert-with-test-buffer ()
      (should (equal (cons (point-min) 10)
                     (mistty-alacritty-vt-render term cursor 10)))
      (should
       (equal
        "10\n11\n12\n13\n14\n15\n16\n17\n18\n19<>\n"
        (mistty-test-content :trim nil :show cursor))))))

(mistty-deftest mistty-alacritty-vt-render-skip-above-wrapped-lines (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 10 10 nil))
        (cursor (make-marker)))
    (mistty-alacritty-vt-enable-scrollback term)
    ;; Line 0: wraps into 2 terminal lines
    (mistty-alacritty-vt-process-bytes term "0123456789abcde\r\n" #'ignore)
    ;; Line 1: normal line
    (mistty-alacritty-vt-process-bytes term "line 1\r\n" #'ignore)
    ;; Line 2: wraps into 2 terminal lines
    (mistty-alacritty-vt-process-bytes term "fghijklmnofghij\r\n" #'ignore)
    ;; Line 3: normal line
    (mistty-alacritty-vt-process-bytes term "line 3" #'ignore)
    (ert-with-test-buffer ()
      ;; Skip above scrolline 1: skips wrapped line 0, renders line 1, wrapped line 2, line 3
      (should (equal (cons (point-min) 1)
                     (mistty-alacritty-vt-render term cursor 1)))
      (should
       (equal
        (concat
         "line 1\n"
         "fghijklmno\nfghij\n"
         "line 3<>\n")
        (mistty-test-content :trim nil :show cursor)))

      ;; Skip above scrolline 2: skips line 0 and line 1, renders wrapped line 2 and line 3
      (erase-buffer)
      (should (equal (cons (point-min) 2)
                     (mistty-alacritty-vt-render term cursor 2)))
      (should
       (equal
        (concat
         "fghijklmno\nfghij\n"
         "line 3<>\n")
        (mistty-test-content :trim nil :show cursor))))))

(mistty-deftest mistty-alacritty-vt-render-skip-above-beyond (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil))
        (cursor (make-marker)))
    ;; Fill only 5 lines (0 to 4)
    (mistty-alacritty-vt-process-bytes term "\r0" #'ignore)
    (dotimes (i 4)
      (mistty-alacritty-vt-process-bytes term (format "\r\n%d" (1+ i)) #'ignore))
    (ert-with-test-buffer ()
      ;; skip above line 4 (the cursor/last-written line): only line 4 is rendered
      (should (equal (cons (point-min) 4)
                     (mistty-alacritty-vt-render term cursor 4)))
      (should (equal "4<>\n" (mistty-test-content :trim nil :show cursor)))

      ;; skip above line 6 (beyond last written line & cursor, but within screen height)
      (erase-buffer)
      (should (equal (cons (point-min) 6)
                     (mistty-alacritty-vt-render term cursor 6)))
      (should (equal "" (mistty-test-content :trim nil)))

      ;; skip above line 50 (beyond total screen lines)
      (erase-buffer)
      (should (equal (cons (point-min) 50)
                     (mistty-alacritty-vt-render term cursor 50)))
      (should (equal "" (mistty-test-content :trim nil))))))

(mistty-deftest mistty-alacritty-vt-render-to-last-nonblank (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil)))
    ;; fill the screen
    (mistty-alacritty-vt-process-bytes term "\r0" #'ignore)
    (dotimes (i 5)
      (mistty-alacritty-vt-process-bytes term (format "\r\n%d" (1+ i)) #'ignore))
    (ert-with-test-buffer ()
      (let ((cursor (make-marker)))
        ;; render only up to the last written line
        (mistty-alacritty-vt-render term cursor 0)
        (should
         (equal
          (concat
           "0\n"
           "1\n"
           "2\n"
           "3\n"
           "4\n"
           "5<>\n")
          (mistty-test-content :trim nil :show cursor)))

        ;; The cursor goes past the last written line, which should
        ;; now be rendered.
        (mistty-alacritty-vt-process-bytes term "\e[3B" #'ignore)
        (goto-char (point-min))
        (mistty-alacritty-vt-render term cursor 0)
        (should
         (equal
          (concat
           "0\n"
           "1\n"
           "2\n"
           "3\n"
           "4\n"
           "5\n"
           "\n"
           "\n"
           " <>\n")
          (mistty-test-content :trim nil :show cursor)))

        ;; The cursor comes back up, so blank lines disappear.
        (mistty-alacritty-vt-process-bytes term "\e[3A" #'ignore)
        (goto-char (point-min))
        (mistty-alacritty-vt-render term cursor 0)
        (should
         (equal
          (concat
           "0\n"
           "1\n"
           "2\n"
           "3\n"
           "4\n"
           "5<>\n")
          (mistty-test-content :trim nil :show cursor)))

        ;; The number of written lines shrink
        (mistty-alacritty-vt-process-bytes term "\e[2A\e[0J" #'ignore)
        (goto-char (point-min))
        (mistty-alacritty-vt-render term cursor 0)
        (should
         (equal
          (concat
           "0\n"
           "1\n"
           "2\n"
           "3<>\n")
          (mistty-test-content :trim nil :show cursor)))

        ;; The number of written lines expands
        (mistty-alacritty-vt-process-bytes term "\r\n4\r\n5\r\n6" #'ignore)
        (goto-char (point-min))
        (mistty-alacritty-vt-render term cursor 0)
        (should
         (equal
          (concat
           "0\n"
           "1\n"
           "2\n"
           "3\n"
           "4\n"
           "5\n"
           "6<>\n")
          (mistty-test-content :trim nil :show cursor)))))))

(mistty-deftest mistty-alacritty-vt-set-cursor (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil)))
    ;; fill the screen
    (mistty-alacritty-vt-process-bytes term "\r0" #'ignore)
    (dotimes (i 9)
      (mistty-alacritty-vt-process-bytes term (format "\r\n%d" (1+ i)) #'ignore))
    (goto-char (point-min))
    (ert-with-test-buffer ()
      (let ((cursor (make-marker)))
        (mistty-alacritty-vt-render term cursor 0)
        (should
         (equal
          (concat
           "0\n"
           "1\n"
           "2\n"
           "3\n"
           "4\n"
           "5\n"
           "6\n"
           "7\n"
           "8\n"
           "9<>\n")
          (mistty-test-content :trim nil :show cursor)))

        ;; move cursor 3 lines up, 2 columns right
        (mistty-alacritty-vt-process-bytes term "\e[3A\e[2C" #'ignore)
        (goto-char (point-min))
        (mistty-alacritty-vt-render term cursor 0)
        (should
         (equal
          (concat
           "0\n"
           "1\n"
           "2\n"
           "3\n"
           "4\n"
           "5\n"
           "6  <>\n"
           "7\n"
           "8\n"
           "9\n")
          (mistty-test-content
           :trim nil
           :show cursor)))))))

(mistty-deftest mistty-alacritty-vt-all-fg-color
    (:turtles t :shell none :features mistty-alacritty-vt)
  (ert-with-test-buffer ()
    (let ((term (mistty-alacritty-vt-make-vterm 80 20 nil))
          (colors '((30 40 ansi-color-black)
                    (31 41 ansi-color-red)
                    (32 42 ansi-color-green)
                    (33 43 ansi-color-yellow)
                    (34 44 ansi-color-blue)
                    (35 45 ansi-color-magenta)
                    (36 46 ansi-color-cyan)
                    (37 47 ansi-color-white)
                    (90 100 ansi-color-bright-black)
                    (91 101 ansi-color-bright-red)
                    (92 102 ansi-color-bright-green)
                    (93 103 ansi-color-bright-yellow)
                    (94 104 ansi-color-bright-blue)
                    (95 105 ansi-color-bright-magenta)
                    (96 106 ansi-color-bright-cyan)
                    (97 107 ansi-color-bright-white))))

      (dolist (entry colors)
        (mistty-alacritty-vt-process-bytes
         term (format "\e[%dmfg\e[0m  \e[%dmbg\e[0m %s\r\n"
                      (nth 0 entry)
                      (nth 1 entry)
                      (symbol-name (nth 2 entry))) #'ignore))
      (mistty-alacritty-vt-render term (make-marker) 0)
      (turtles-with-grab-buffer ()
        (goto-char (point-min))
        (dolist (entry colors)
          (should (equal (mistty-colors-at-point)
                         (mistty-face-colors (nth 2 entry) 'default)))
          (goto-char (+ 4 (point)))
          (should (equal (mistty-colors-at-point)
                         (mistty-face-colors 'default (nth 2 entry))))
          (forward-line))))))

(mistty-deftest mistty-alacritty-vt-set-all-color
    (:turtles t :shell none :features mistty-alacritty-vt)
 (ert-with-test-buffer ()
   (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil)))
    (mistty-alacritty-vt-process-bytes term "\e[31mred\e[0m, \e[37m\e[42mgreen\e[0m, \e[34mblue\e[0m." #'ignore)
    (mistty-alacritty-vt-render term (make-marker) 0)
    (turtles-with-grab-buffer ()
      (goto-char (point-min))
      (should
       (equal
        "red, green, blue."
        (buffer-substring-no-properties (pos-bol) (pos-eol))))

      (mistty-test-goto "red")
      (should
       (equal (mistty-colors-at-point)
              (mistty-face-colors 'ansi-color-red 'default)))

      (mistty-test-goto ",")
      (should
       (equal (mistty-colors-at-point)
              (mistty-face-colors 'default)))

      (mistty-test-goto "green")
      (should
       (equal (mistty-colors-at-point)
              (mistty-face-colors 'ansi-color-white 'ansi-color-green)))

      (mistty-test-goto "blue")
      (should
       (equal (mistty-colors-at-point)
              (mistty-face-colors 'ansi-color-blue 'default)))))))

(mistty-deftest mistty-alacritty-vt-set-24bit-color
    (:turtles t :shell none :features mistty-alacritty-vt)
 (ert-with-test-buffer ()
   (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil)))
    (mistty-alacritty-vt-process-bytes
     term "\e[38;2;237;237;216m\e[48;2;97;35;196mcolorful\e[0m!" #'ignore)
    (goto-char (point-min))
    (mistty-alacritty-vt-render term (make-marker) 0)
    (turtles-with-grab-buffer ()
      (goto-char (point-min))
      (should
       (equal
        "colorful!"
        (buffer-substring-no-properties (pos-bol) (pos-eol))))

      (mistty-test-goto "colorful")
      (should
       (equal (mistty-colors-at-point)
              '("#ededd8" "#6123c4")))))))


(mistty-deftest mistty-alacritty-vt-set-face (:features mistty-alacritty-vt :shell none)
 (ert-with-test-buffer ()
   (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil)))
    (mistty-alacritty-vt-process-bytes term "\e[1mbold, \e[3mitalic\e[0m,\r\n\e[4munderline\e[0m,\r\n\e[7minverse\e[0m." #'ignore)
    (mistty-alacritty-vt-render term (make-marker) 0)

    (goto-char (point-min))
    (should
     (equal
      "bold, italic,\nunderline,\ninverse."
      (mistty-test-content)))

    (mistty-test-goto "bold")
    (should (equal 'ansi-color-bold (get-text-property (point) 'face)))

    (mistty-test-goto "italic")
    (should (equal (sort (list 'ansi-color-bold 'ansi-color-italic) #'value<)
                   (sort (get-text-property (point) 'face) #'value<)))

    (mistty-test-goto "underline")
    (should (equal 'ansi-color-underline (get-text-property (point) 'face)))

    (mistty-test-goto "inverse")
    (should (equal '(ansi-color-inverse (:extend t))
                   (get-text-property (point) 'face))))))

(mistty-deftest mistty-alacritty-vt-render-line-background
                (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil)))
    (mistty-alacritty-vt-process-bytes
     term
     (concat "\e[45mline1---------------\r\n"
             "\e[0mline2---------------\r\n"
             "\e[7mline3---------------\r\n"
             "\e[0mline4---------------\r\n") #'ignore)
    (ert-with-test-buffer ()
      (let ((cursor (make-marker)))
        (mistty-alacritty-vt-render term cursor 0)
          (should
           (equal (concat "line1---------------\n"
                          "line2---------------\n"
                          "line3---------------\n"
                          "line4---------------"
                          )
                  (mistty-test-content)))

          ;; make sure that the different background and colors end
          ;; properly at the end of the lines.

          ;; line 1: magenta background
          (goto-char (point-min))
          (search-forward-regexp "line1-*\n")
          (should (equal `(:background ,(face-background 'ansi-color-magenta) :extend t)
                         (get-text-property (match-beginning 0) 'face)))
          (should-not (text-property-not-all
                       (match-beginning 0)
                       (match-end 0)
                       'face
                       (get-text-property (match-beginning 0) 'face)))

          ;; line 2: default
          (search-forward-regexp "line2-*\n")
          (should-not (text-property-not-all
                       (match-beginning 0)
                       (match-end 0)
                       'face
                       nil))

          ;; line 3: reverse video
          (search-forward-regexp "line3-*\n")
          (should (equal '(ansi-color-inverse (:extend t))
                         (get-text-property (match-beginning 0) 'face)))
          (should-not (text-property-not-all
                       (match-beginning 0)
                       (match-end 0)
                       'face
                       (get-text-property (match-beginning 0) 'face)))

          ;; line 4: default
          (search-forward-regexp "line4-*\n")
          (should-not (text-property-not-all
                       (match-beginning 0)
                       (match-end 0)
                       'face
                       nil))))))

(mistty-deftest mistty-alacritty-vt-render-move-cursor (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil)))
    ;; fill the screen
    (mistty-alacritty-vt-process-bytes term "\r0" #'ignore)
    (dotimes (i 9)
      (mistty-alacritty-vt-process-bytes term (format "\r\n%d" (1+ i)) #'ignore))
    (goto-char (point-min))
    (ert-with-test-buffer ()
      (let ((cursor (make-marker)))
        (mistty-alacritty-vt-render term cursor 0)
        (should
         (equal
          (concat
           "0\n"
           "1\n"
           "2\n"
           "3\n"
           "4\n"
           "5\n"
           "6\n"
           "7\n"
           "8\n"
           "9<>")
          (mistty-test-content :show cursor)))

        ;; move cursor 3 lines up, 2 columns right
        (mistty-alacritty-vt-process-bytes term "\r\e[3A\e[2Cmodified\r\e[2A\e[2C" #'ignore)
        (goto-char (point-min))
        (mistty-alacritty-vt-render term cursor 0)
        (should
         (equal
          (concat
           "0\n"
           "1\n"
           "2\n"
           "3\n"
           "4 <>\n"        ; not modified, but the cursor moved there
           "5\n"
           "6 modified\n"  ; modified
           "7\n"
           "8\n"
           "9")            ; not modified, but the cursor moved from there
          (mistty-test-content :show cursor)))))))

(mistty-deftest mistty-alacritty-vt-pty-write (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil)))
    ;; \e[6n queries the cursor position. ]
    (should (null (mistty-test-process-bytes term "foo\r\n")))
    (should (equal '("\33[2;4R")
                   (mistty-test-process-bytes term "bar\e[6n\r\n")))))

(mistty-deftest mistty-alacritty-vt-render-unicode-wide-characters (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil)))
    (mistty-alacritty-vt-process-bytes term "\e[1ma\e[0m\xF0\x9F\x9F\xA7\e[4msquare\e[0m!\r\n" #'ignore)
    (ert-with-test-buffer ()
      (let ((cursor (make-marker)))
        (mistty-alacritty-vt-render term cursor 0)
        ;; Alacritty puts fake columns around wide chars to keep the column aligned. Make
        ;; sure these don't appear in the Emacs text.
        (should
         (equal
           "a\U0001F7E7square!"
          (mistty-test-content)))

        ;; The following makes sure that the text properties are
        ;; applied to the right portion of the text, despite the
        ;; calculations being possibly thrown off by the fake columns.
        (should
         (equal
           "[a]\U0001F7E7square!"
          (mistty-test-content :show-property '(face ansi-color-bold))))
        (should
         (equal
           "a\U0001F7E7[square]!"
          (mistty-test-content :show-property '(face ansi-color-underline))))))))

(mistty-deftest mistty-alacritty-vt-render-right-wide-character-background
                (:features mistty-alacritty-vt :shell none :turtles t)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil)))
    (mistty-alacritty-vt-process-bytes
     term (concat "\e[45mline1             "
                  (encode-coding-string "\U0001F7E7" 'utf-8)
                  "\e[0m\r\nline 2") #'ignore)
    (ert-with-test-buffer ()
      (let ((cursor (make-marker)))
        (mistty-alacritty-vt-render term cursor 0)
        (turtles-with-grab-buffer ()
          (should
           (equal "line1             \U0001F7E7\nline 2"
                  (buffer-string)))

          (goto-char (point-min))
          (let ((line1-end (pos-eol 1))
                (line2-end (pos-eol 2)))
            (while (progn
                     (should (equal (mistty-colors-at-point)
                                    (mistty-face-colors 'default 'ansi-color-magenta)))
                     (goto-char (1+ (point)))
                     (< (point) line1-end)))
            (goto-char (1+ line1-end))
            (while (progn
                     (should (equal (mistty-colors-at-point)
                                    (mistty-face-colors 'default 'default)))
                     (goto-char (1+ (point)))
                     (< (point) line2-end)))))))))

(mistty-deftest mistty-alacritty-vt-render-right-wide-combining-character-background
                (:features mistty-alacritty-vt :shell none :turtles t)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil)))
    (mistty-alacritty-vt-process-bytes
     term (concat "\e[45mline1             "
                  (encode-coding-string "\u26a0\ufe0f" 'utf-8)
                  "\e[0m\r\nline 2") #'ignore)
    (ert-with-test-buffer ()
      (let ((cursor (make-marker)))
        (mistty-alacritty-vt-render term cursor 0)
        (turtles-with-grab-buffer ()
          (should
           (equal "line1             \u26a0\ufe0f\nline 2"
                  (buffer-string)))

          (goto-char (point-min))
          (let ((line1-end (pos-eol 1))
                (line2-end (pos-eol 2)))
            (while (progn
                     (should (equal (mistty-colors-at-point)
                                    (mistty-face-colors 'default 'ansi-color-magenta)))
                     (goto-char (1+ (point)))
                     (< (point) line1-end)))
            (goto-char (1+ line1-end))
            (while (progn
                     (should (equal (mistty-colors-at-point)
                                    (mistty-face-colors 'default 'default)))
                     (goto-char (1+ (point)))
                     (< (point) line2-end)))))))))


(mistty-deftest mistty-alacritty-vt-render-right-align-wide-characters
                (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil)))
    (mistty-alacritty-vt-process-bytes
     term (concat "line1             "
                  (encode-coding-string "\U0001F7E7..." 'utf-8)
                  "\r\nline 2") #'ignore)
    (ert-with-test-buffer ()
      (let ((cursor (make-marker)))
        (mistty-alacritty-vt-render term cursor 0)
        ;; This test makes sure that the line is wrapped at the right
        ;; place, exactly after the unicode character, which takes 2
        ;; columns.
        (should
         (equal "line1             \U0001F7E7\n...\nline 2"
                (mistty-test-content)))))))

(mistty-deftest mistty-alacritty-vt-render-align-wide-combining-character
                (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 80 24 nil)))
    (mistty-alacritty-vt-process-bytes
     term (concat "A " (encode-coding-string "\u26a0\ufe0f" 'utf-8) "! Something is wrong.\r\n") #'ignore)
    (ert-with-test-buffer ()
      (let ((cursor (make-marker)))
        (mistty-alacritty-vt-render term cursor 0)

        (should (equal "A \u26a0\ufe0f! Something is wrong." (mistty-test-content)))
        (mistty-test-goto " Something")
        (should (equal '(space :align-to 5) (get-text-property (point) 'display)))))))

(mistty-deftest mistty-alacritty-vt-render-tabs
                (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil)))
    (mistty-alacritty-vt-process-bytes term "<\t> !\r\n" #'ignore)
    (ert-with-test-buffer ()
      (let ((cursor (make-marker)))
        (mistty-alacritty-vt-render term cursor 0)
        (should (equal "<       > !" (mistty-test-content)))))))

(mistty-deftest mistty-alacritty-vt-render-unicode-combining-characters (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil)))
    (mistty-alacritty-vt-process-bytes term "\e[1mc'e\xcc\x81tait\e[0m \e[4ml'e\xcc\x81te\xcc\x81\e[0m!\r\n" #'ignore)
    (ert-with-test-buffer ()
      (let ((cursor (make-marker)))
        (mistty-alacritty-vt-render term cursor 0)
        ;; The following makes sure that the text properties are
        ;; applied to the right portion of the text, despite the
        ;; calculations being possibly thrown off by and é (e\u0301)
        ;; counting as two characters in the emacs buffer, even though
        ;; it's displayed in a single column.
        (should
         (equal
           "[c'e\u0301tait] l'e\u0301te\u0301!"
          (mistty-test-content :show-property '(face ansi-color-bold))))
        (should
         (equal
           "c'e\u0301tait [l'e\u0301te\u0301]!"
          (mistty-test-content :show-property '(face ansi-color-underline))))))))

(mistty-deftest mistty-alacritty-vt-render-unicode-zerowidth-characters (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 80 10 nil)))
    (mistty-alacritty-vt-process-bytes
     term "https://example.com/\xe2\x80\x8b\e[1mvery\e[0m/\xe2\x80\x8blong/\xe2\x80\x8b\e[1mpath\e[0m.\r\n" #'ignore)
    (ert-with-test-buffer ()
      (let ((cursor (make-marker)))
        (mistty-alacritty-vt-render term cursor 0)
        ;; The zerowidth chars must be there. They must not have
        ;; thrown off the text property computations.
        (should
         (equal
           "https://example.com/\u200b[very]/\u200blong/\u200b[path]."
          (mistty-test-content :show-property '(face ansi-color-bold))))
        ))))

(mistty-deftest mistty-alacritty-vt-render-unicode-joiner (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil)))
    (mistty-alacritty-vt-process-bytes
     term
     ;; 👨 (Man) + [ZWJ] + 👩 (Woman) + [ZWJ] + 👧 (Girl)
     "\e[1m\xF0\x9F\x91\xA8\xE2\x80\x8D\xF0\x9F\x91\xA9\xE2\x80\x8D\xF0\x9F\x91\xA7\e[0m.\r\n" #'ignore)
    (ert-with-test-buffer ()
      (let ((cursor (make-marker)))
        (mistty-alacritty-vt-render term cursor 0)
        ;; The joiner must not have thrown off the text property
        ;; computations (no matter how alacritty decided to render
        ;; it.)
        (should
         (equal
          "[👨\u200d👩\u200d👧]."
          (mistty-test-content :show-property '(face ansi-color-bold))))
        ))))

(mistty-deftest mistty-alacritty-vt-scrollback-enabled (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 20 10 nil)))
    (mistty-alacritty-vt-enable-scrollback vterm)

    ;; fill the screen
    (mistty-alacritty-vt-process-bytes vterm "\r0" #'ignore)
    (dotimes (i 9)
      (mistty-alacritty-vt-process-bytes vterm (format "\r\n%d" (1+ i)) #'ignore))

    (ert-with-test-buffer ()
      (let ((cursor (make-marker))
            (screen-top (copy-marker (point-min))))
        (pcase-let ((`(,new-top . ,scrollines)
                     (mistty-alacritty-vt-render vterm cursor 0)))
          (should (equal 0 scrollines))
          (should (equal (point-min) new-top)))
        (mistty-alacritty-vt-flush-scrollback vterm)
        (should
         (equal
          (concat
           "0\n"
           "1\n"
           "2\n"
           "3\n"
           "4\n"
           "5\n"
           "6\n"
           "7\n"
           "8\n"
           "9\n")
          (mistty-test-content :trim nil)))

        (mistty-alacritty-vt-process-bytes vterm "\r\n10" #'ignore)
        (mistty-alacritty-vt-process-bytes vterm "\r\n11" #'ignore)

        ;; the scrollback lines are written before the start
        ;; of the buffer
        (goto-char screen-top)
        (pcase-let ((`(,new-top . ,scrollines)
                     (mistty-alacritty-vt-render vterm cursor 0)))
          (should (equal 2 scrollines))
          (should (> new-top screen-top))
          (set-marker screen-top new-top))
        (mistty-alacritty-vt-flush-scrollback vterm)
        (should
         (equal
          (concat
           "0\n"
           "1\n"
           "<>2\n"
           "3\n"
           "4\n"
           "5\n"
           "6\n"
           "7\n"
           "8\n"
           "9\n"
           "10\n"
           "11\n")
          (mistty-test-content :show screen-top
                               :trim nil)))

        (mistty-alacritty-vt-process-bytes vterm "\r\n12" #'ignore)
        (mistty-alacritty-vt-process-bytes vterm "\r\n13" #'ignore)
        (mistty-alacritty-vt-process-bytes vterm "\r\n14" #'ignore)

        ;; next time, 3 additional scrollback lines
        ;; are written, so 5 scrollines.
        (goto-char screen-top)
        (pcase-let ((`(,new-top . ,scrollines)
                     (mistty-alacritty-vt-render vterm cursor 0)))
          (should (equal 5 scrollines))
          (should (> new-top screen-top))
          (set-marker screen-top new-top))
        (mistty-alacritty-vt-flush-scrollback vterm)
        (should
         (equal
          (concat
           "0\n"
           "1\n"
           "2\n"
           "3\n"
           "4\n"
           "<>5\n"
           "6\n"
           "7\n"
           "8\n"
           "9\n"
           "10\n"
           "11\n"
           "12\n"
           "13\n"
           "14\n")
          (mistty-test-content :show screen-top
                               :trim nil)))))))

(mistty-deftest mistty-alacritty-vt-scrollback-trim-right (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 20 10 nil)))
    (mistty-alacritty-vt-enable-scrollback vterm)

    ;; When writing scrollback data, spaces that were not actually
    ;; written at the end of the line should be skipped, but spaces
    ;; not written in the middle or in the beginning should be
    ;; written.
    (mistty-alacritty-vt-process-bytes vterm "\e[2Cfoo\e[2Cbar   " #'ignore)

    ;; fill the screen
    (dotimes (i 10)
      (mistty-alacritty-vt-process-bytes vterm (format "\r\n%d" i) #'ignore))

    (ert-with-test-buffer ()
      (let ((screen-top (car (mistty-alacritty-vt-render vterm (make-marker) 0))))
        (should (equal "  foo  bar   \n"
                       (buffer-substring-no-properties (point-min) screen-top)))))))

(mistty-deftest mistty-alacritty-vt-scrollback-disabled (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 20 10 nil)))
    ;; unnecessary, as scrollback is disabled by default
    ;; (mistty-alacritty-vt-disable-scrollback vterm)

    ;; fill the screen
    (mistty-alacritty-vt-process-bytes vterm "\r0" #'ignore)
    (dotimes (i 9)
      (mistty-alacritty-vt-process-bytes vterm (format "\r\n%d" (1+ i)) #'ignore))

    (ert-with-test-buffer ()
      (let ((cursor (make-marker)))
        (mistty-alacritty-vt-render vterm cursor 0)
        (mistty-alacritty-vt-flush-scrollback vterm)
        (should
         (equal
          (concat
           "0\n"
           "1\n"
           "2\n"
           "3\n"
           "4\n"
           "5\n"
           "6\n"
           "7\n"
           "8\n"
           "9\n")
          (mistty-test-content :trim nil)))

        (mistty-alacritty-vt-process-bytes vterm "\r\n10" #'ignore)
        (mistty-alacritty-vt-process-bytes vterm "\r\n11" #'ignore)


        (goto-char (point-min))
        (pcase-let ((`(,new-top . ,scollines)
                     (mistty-alacritty-vt-render vterm cursor 0)))
          ;; There's no scrollback to write
          (should (equal 0 scollines))
          (should (equal (point-min) new-top)))
        (should
         (equal
          (concat
           "2\n"
           "3\n"
           "4\n"
           "5\n"
           "6\n"
           "7\n"
           "8\n"
           "9\n"
           "10\n"
           "11\n")
          (mistty-test-content :trim nil)))

        ))))

(mistty-deftest mistty-alacritty-vt-wrapped-lines (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 10 20 nil))
        (cursor (make-marker)))

    ;; The first line cannot fit into 10 columns, it'll be split by
    ;; the terminal.
    (mistty-alacritty-vt-process-bytes
     vterm "\rBaa, baa, black sheep have you any wool?" #'ignore)
    (mistty-alacritty-vt-process-bytes vterm " Yes sir, yes, sir three bags full!" #'ignore)
    (mistty-alacritty-vt-process-bytes vterm "\r\nOne for the Master" #'ignore)
    (mistty-alacritty-vt-process-bytes vterm "\r\nand one for the Dame" #'ignore)

    (ert-with-test-buffer ()
      (mistty-alacritty-vt-render vterm cursor 0)
      (should (equal
       (concat
        "Baa, baa, [\n]black shee[\n]p have you[\n] any wool?[\n] Yes sir, [\n]yes, sir t[\n]hree bags [\n]full!\n"
        "One for th[\n]e Master\n"
        "and one fo[\n]r the Dame")
       (mistty-test-content :show-property '(term-line-wrap t))))

      ;; an empty yank handler should be set for fake newlines but not
      ;; for real ones.
      (goto-char (point-min))
      (should (equal '(nil "" nil nil)
                     (get-text-property
                      (search-forward "shee") 'yank-handler)))
      (should (equal '(nil "" nil nil)
                     (get-text-property
                      (search-forward "have you") 'yank-handler)))
      (should (eq nil (get-text-property
                       (search-forward "full!") 'yank-handler))))))

(mistty-deftest mistty-alacritty-vt-scrollback-not-wrapped (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 20 10 nil)))
    (mistty-alacritty-vt-enable-scrollback vterm)

    ;; The first line cannot fit into 10 columns, it'll be split by
    ;; the terminal.
    (mistty-alacritty-vt-process-bytes
     vterm "\rBaa, baa, black sheep have you any wool?" #'ignore)
    (mistty-alacritty-vt-process-bytes vterm " Yes sir, yes, sir three bags full!" #'ignore)
    (mistty-alacritty-vt-process-bytes vterm "\r\nOne for the Master" #'ignore)
    (mistty-alacritty-vt-process-bytes vterm "\r\nand one for the Dame" #'ignore)

    ;; fill the screen, moving the wrapped line into scrollback
    (dotimes (i 10)
      (mistty-alacritty-vt-process-bytes vterm (format "\r\n%d" i) #'ignore))

    (ert-with-test-buffer ()
      (goto-char (point-min))
      (pcase-let ((`(,new-top . ,scollines)
                   (mistty-alacritty-vt-render vterm (make-marker) 0)))
        (should (equal 3 scollines))
        (should (equal
                 (concat
                  "Baa, baa, black sheep have you any wool? Yes sir, yes, sir three bags full!\n"
                  "One for the Master\n"
                  "and one for the Dame")
                 (mistty-test-content :end new-top)))))))

(mistty-deftest mistty-alacritty-vt-flush-scrollback (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil)))
    (mistty-alacritty-vt-enable-scrollback term)

    ;; fill the screen
    (mistty-alacritty-vt-process-bytes term "\r0" #'ignore)
    (dotimes (i 9)
      (mistty-alacritty-vt-process-bytes term (format "\r\n%d" (1+ i)) #'ignore))

    (should (equal 0 (mistty-alacritty-vt-scrollback-line-count term)))
    (mistty-alacritty-vt-process-bytes term "\r\n10" #'ignore)
    (mistty-alacritty-vt-process-bytes term "\r\n11" #'ignore)
    (mistty-alacritty-vt-process-bytes term "\r\n12" #'ignore)
    (should (equal 3 (mistty-alacritty-vt-scrollback-line-count term)))
    (mistty-alacritty-vt-flush-scrollback term)
    (should (equal 0 (mistty-alacritty-vt-scrollback-line-count term)))))

(mistty-deftest mistty-alacritty-vt-cursor (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil)))
    (should (equal '(0 . 0) (mistty-alacritty-vt-cursor term)))
    (mistty-alacritty-vt-process-bytes term "test" #'ignore)
    (should (equal '(0 . 4) (mistty-alacritty-vt-cursor term)))
    (mistty-alacritty-vt-process-bytes term "\e[2D" #'ignore)
    (should (equal '(0 . 2) (mistty-alacritty-vt-cursor term)))
    (mistty-alacritty-vt-process-bytes term "\e[3B\e[5C" #'ignore)
    (should (equal '(3 . 7) (mistty-alacritty-vt-cursor term)))))

(mistty-deftest mistty-alacritty-vt-scrollback-wrapped-lines (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 20 10 nil)))
    (mistty-alacritty-vt-process-bytes
     vterm "\rBaa, baa, black sheep have you any wool?" #'ignore)
    (mistty-alacritty-vt-process-bytes vterm " Yes sir, yes, sir three bags full!" #'ignore)
    (mistty-alacritty-vt-process-bytes vterm "\r\nOne for the Master" #'ignore)
    (mistty-alacritty-vt-process-bytes vterm "\r\nand one for the Dame" #'ignore)

    (mistty-alacritty-vt-enable-scrollback vterm)
    (ert-with-test-buffer ()
      (let ((cursor (copy-marker (point-min)))
            (screen-top (copy-marker (point-min))))
        (goto-char screen-top)
        (pcase-let ((`(,new-top . ,scollines)
                     (mistty-alacritty-vt-render vterm cursor 0)))
          (should (equal 0 scollines))
          (set-marker screen-top new-top))
        (mistty-alacritty-vt-flush-scrollback vterm)

        (dotimes (i 4)
          (mistty-alacritty-vt-process-bytes vterm (format "\r\n%d" i) #'ignore)
          (goto-char screen-top)
          (set-marker
           screen-top (car (mistty-alacritty-vt-render vterm cursor 0)))
          (mistty-alacritty-vt-flush-scrollback vterm))
        (should
         (equal
          (concat
           "<>Baa, baa, black shee[\n]"
           "p have you any wool?[\n]"
           " Yes sir, yes, sir t[\n]"
           "hree bags full!\n"
           "One for the Master\n"
           "and one for the Dame\n"
           "0\n"
           "1\n"
           "2\n"
           "3")
          (mistty-test-content
           :show screen-top :show-property '(term-line-wrap t))))

        (should (equal 0 (mistty-alacritty-vt-scrollback-line-count vterm)))

        ;; The wrapped line starts moving into scrollback ("Baa, baa, black shee").
        ;; Because it is wrapped and not finished, it is not written to scrollback,
        ;; but retained in scrollback and rendered by render() as part of the terminal.
        (mistty-alacritty-vt-process-bytes vterm "\r\n4" #'ignore)
        (goto-char screen-top)
        (pcase-let ((`(,new-top . ,scrollines)
                     (mistty-alacritty-vt-render vterm cursor 0)))
          (should (equal 0 scrollines))
          (set-marker screen-top new-top))
        (mistty-alacritty-vt-flush-scrollback vterm)
        (should (equal 1 (mistty-alacritty-vt-scrollback-line-count vterm)))
        (should
         (equal
          (concat
           "<>Baa, baa, black shee[\n]"
           "p have you any wool?[\n]"
           " Yes sir, yes, sir t[\n]"
           "hree bags full!\n"
           "One for the Master\n"
           "and one for the Dame\n"
           "0\n"
           "1\n"
           "2\n"
           "3\n"
           "4")
          (mistty-test-content
           :show screen-top :show-property '(term-line-wrap t))))

        ;; Second line of wrapped line moves into scrollback.
        (mistty-alacritty-vt-process-bytes vterm "\r\n5" #'ignore)
        (goto-char screen-top)
        (pcase-let ((`(,new-top . ,scrollines)
                     (mistty-alacritty-vt-render vterm cursor 0)))
          (should (equal 0 scrollines))
          (set-marker screen-top new-top))
        (mistty-alacritty-vt-flush-scrollback vterm)
        (should (equal 2 (mistty-alacritty-vt-scrollback-line-count vterm)))
        (should
         (equal
          (concat
           "<>Baa, baa, black shee[\n]"
           "p have you any wool?[\n]"
           " Yes sir, yes, sir t[\n]"
           "hree bags full!\n"
           "One for the Master\n"
           "and one for the Dame\n"
           "0\n"
           "1\n"
           "2\n"
           "3\n"
           "4\n"
           "5")
          (mistty-test-content
           :show screen-top :show-property '(term-line-wrap t))))

        ;; Third line of wrapped line moves into scrollback.
        (mistty-alacritty-vt-process-bytes vterm "\r\n6" #'ignore)
        (goto-char screen-top)
        (pcase-let ((`(,new-top . ,scrollines)
                     (mistty-alacritty-vt-render vterm cursor 0)))
          (should (equal 0 scrollines))
          (set-marker screen-top new-top))
        (mistty-alacritty-vt-flush-scrollback vterm)
        (should (equal 3 (mistty-alacritty-vt-scrollback-line-count vterm)))
        (should
         (equal
          (concat
           "<>Baa, baa, black shee[\n]"
           "p have you any wool?[\n]"
           " Yes sir, yes, sir t[\n]"
           "hree bags full!\n"
           "One for the Master\n"
           "and one for the Dame\n"
           "0\n"
           "1\n"
           "2\n"
           "3\n"
           "4\n"
           "5\n"
           "6")
          (mistty-test-content
           :show screen-top :show-property '(term-line-wrap t))))

        ;; Fourth (and last) line of wrapped line moves into scrollback ("hree bags full!").
        ;; Now the wrapped line is complete, so all parts are written to scrollback by
        ;; write_scrollback as a single unwrapped line, and screen-top moves past it.
        (mistty-alacritty-vt-process-bytes vterm "\r\n7" #'ignore)
        (goto-char screen-top)
        (pcase-let ((`(,new-top . ,scrollines)
                     (mistty-alacritty-vt-render vterm cursor 0)))
          (should (equal 1 scrollines))
          (set-marker screen-top new-top))
        (mistty-alacritty-vt-flush-scrollback vterm)
        (should (equal 0 (mistty-alacritty-vt-scrollback-line-count vterm)))
        (should
         (equal
          (concat
           "Baa, baa, black sheep have you any wool? Yes sir, yes, sir three bags full!\n"
           "<>One for the Master\n"
           "and one for the Dame\n"
           "0\n"
           "1\n"
           "2\n"
           "3\n"
           "4\n"
           "5\n"
           "6\n"
           "7")
          (mistty-test-content
           :show screen-top :show-property '(term-line-wrap t))))

        ;; Next regular line moves into scrollback.
        (mistty-alacritty-vt-process-bytes vterm "\r\n8" #'ignore)
        (goto-char screen-top)
        (pcase-let ((`(,new-top . ,scrollines)
                     (mistty-alacritty-vt-render vterm cursor 0)))
          (should (equal 2 scrollines))
          (set-marker screen-top new-top))
        (mistty-alacritty-vt-flush-scrollback vterm)
        (should (equal 0 (mistty-alacritty-vt-scrollback-line-count vterm)))
        (should
         (equal
          (concat
           "Baa, baa, black sheep have you any wool? Yes sir, yes, sir three bags full!\n"
           "One for the Master\n"
           "<>and one for the Dame\n"
           "0\n"
           "1\n"
           "2\n"
           "3\n"
           "4\n"
           "5\n"
           "6\n"
           "7\n"
           "8")
          (mistty-test-content
           :show screen-top :show-property '(term-line-wrap t))))))))

(mistty-deftest mistty-alacritty-vt-render-wrapped-rerender (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 20 10 nil))
        (cursor (make-marker)))
    (mistty-alacritty-vt-enable-scrollback vterm)
    (mistty-alacritty-vt-process-bytes vterm "\r12345678901234567890wrapped line" #'ignore)
    (dotimes (i 9)
      (mistty-alacritty-vt-process-bytes vterm (format "\r\nline %d" i) #'ignore))
    (ert-with-test-buffer ()
      (let ((screen-top (copy-marker (point-min))))
        (goto-char screen-top)
        (pcase-let ((`(,new-top . ,scrollines)
                     (mistty-alacritty-vt-render vterm cursor 0)))
          (should (equal 0 scrollines))
          (set-marker screen-top new-top))
        (let ((expected (concat
                         "<>12345678901234567890[\n]"
                         "wrapped line\n"
                         "line 0\n"
                         "line 1\n"
                         "line 2\n"
                         "line 3\n"
                         "line 4\n"
                         "line 5\n"
                         "line 6\n"
                         "line 7\n"
                         "line 8")))
          (should (equal expected (mistty-test-content :show screen-top :show-property '(term-line-wrap t))))
          (should (equal 1 (mistty-alacritty-vt-scrollback-line-count vterm)))

          ;; Re-render without byte changes: the unfinished line must still be present and identical
          (goto-char screen-top)
          (pcase-let ((`(,new-top . ,scrollines)
                       (mistty-alacritty-vt-render vterm cursor 0)))
            (should (equal 0 scrollines))
            (set-marker screen-top new-top))
          (should (equal expected (mistty-test-content :show screen-top :show-property '(term-line-wrap t))))
          (should (equal 1 (mistty-alacritty-vt-scrollback-line-count vterm)))

          ;; Re-render again
          (goto-char screen-top)
          (pcase-let ((`(,new-top . ,scrollines)
                       (mistty-alacritty-vt-render vterm cursor 0)))
            (should (equal 0 scrollines))
            (set-marker screen-top new-top))
          (should (equal expected (mistty-test-content :show screen-top :show-property '(term-line-wrap t))))
          (should (equal 1 (mistty-alacritty-vt-scrollback-line-count vterm))))))))

(mistty-deftest mistty-alacritty-vt-render-tag-switch-render-screen (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 20 10 nil))
        (cursor (make-marker)))
    (mistty-alacritty-vt-enable-scrollback vterm)
    (mistty-alacritty-vt-process-bytes vterm "\r12345678901234567890wrapped line" #'ignore)
    (dotimes (i 9)
      (mistty-alacritty-vt-process-bytes vterm (format "\r\nline %d" i) #'ignore))
    (ert-with-test-buffer ()
      (let ((screen-top (copy-marker (point-min))))
        (goto-char screen-top)
        ;; 1. render with unfinished line spanning scrollback (Line -1) and terminal
        (pcase-let ((`(,new-top . ,scrollines)
                     (mistty-alacritty-vt-render vterm cursor 0)))
          (should (equal 0 scrollines))
          (set-marker screen-top new-top))
        (should (equal (concat
                        "<>12345678901234567890[\n]"
                        "wrapped line\n"
                        "line 0\n"
                        "line 1\n"
                        "line 2\n"
                        "line 3\n"
                        "line 4\n"
                        "line 5\n"
                        "line 6\n"
                        "line 7\n"
                        "line 8")
                       (mistty-test-content :show screen-top :show-property '(term-line-wrap t))))

        ;; 2. Switch to alt screen (render-screen). Scrollines above
        ;; the main screen cursor are written as scrollback, and a
        ;; full render of the alt screen is performed at the new
        ;; screen-top.
        (mistty-alacritty-vt-process-bytes vterm "\e[?1049h\e[HAlt screen" #'ignore)
        (goto-char screen-top)
        (pcase-let ((`(,new-top . ,scrollines)
                     (mistty-alacritty-vt-render vterm cursor 0)))
          (should (equal 9 scrollines))
          (set-marker screen-top new-top))
        (should (equal (concat
                        "12345678901234567890wrapped line\n"
                        "line 0\n"
                        "line 1\n"
                        "line 2\n"
                        "line 3\n"
                        "line 4\n"
                        "line 5\n"
                        "line 6\n"
                        "line 7\n"
                        "<>Alt screen\n"
                        "\n\n\n\n\n\n\n\n\n")
                       (mistty-test-content :trim nil :show screen-top :show-property '(term-line-wrap t))))

        ;; 3. Switch back to primary screen. A full render of the screen
        ;; from the current scrolline is required again.
        (mistty-alacritty-vt-process-bytes vterm "\e[?1049l" #'ignore)
        (goto-char screen-top)
        (pcase-let ((`(,new-top . ,scrollines)
                     (mistty-alacritty-vt-render vterm cursor 9)))
          (should (equal 9 scrollines))
          (set-marker screen-top new-top))
        (should (equal (concat
                        "12345678901234567890wrapped line\n"
                        "line 0\n"
                        "line 1\n"
                        "line 2\n"
                        "line 3\n"
                        "line 4\n"
                        "line 5\n"
                        "line 6\n"
                        "line 7\n"
                        "<>line 8")
                       (mistty-test-content :show screen-top :show-property '(term-line-wrap t))))))))

(mistty-deftest mistty-alacritty-vt-render-wrapped-partial-damage (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 20 10 nil))
        (cursor (make-marker)))
    (mistty-alacritty-vt-enable-scrollback vterm)
    (mistty-alacritty-vt-process-bytes vterm "\r12345678901234567890wrapped line" #'ignore)
    (dotimes (i 9)
      (mistty-alacritty-vt-process-bytes vterm (format "\r\nline %d" i) #'ignore))
    (ert-with-test-buffer ()
      (let ((screen-top (copy-marker (point-min))))
        (goto-char screen-top)
        (pcase-let ((`(,new-top . ,scrollines)
                     (mistty-alacritty-vt-render vterm cursor 0)))
          (should (equal 0 scrollines))
          (set-marker screen-top new-top))

        (put-text-property (point-min) (point-max) 'existing t)

        ;; modify line 8
        (mistty-alacritty-vt-process-bytes vterm " mod" #'ignore)
        (goto-char screen-top)
        (pcase-let ((`(,new-top . ,scrollines)
                     (mistty-alacritty-vt-render vterm cursor 0)))
          (should (equal 0 scrollines))
          (set-marker screen-top new-top))

        (should (equal (concat
                        "[12345678901234567890\n"
                        "wrapped line\n"
                        "line 0\n"
                        "line 1\n"
                        "line 2\n"
                        "line 3\n"
                        "line 4\n"
                        "line 5\n"
                        "line 6\n"
                        "line 7\n]"
                        ;; only line 8 was re-rendered
                        "line 8 mod\n")
                       (mistty-test-content :show-property '(existing t) :trim nil)))))))

(mistty-deftest mistty-alacritty-vt-render-not-dim (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil))
        (cursor (make-marker)))
    (ert-with-test-buffer ()
      ;; Since the DIM flag is used internally to track clear terminal
      ;; columns, DIM-related commands must be ignored. Notably \e[0m
      ;; and \e[22m must not clear DIM (but they must clear BOLD).
      (mistty-alacritty-vt-process-bytes
       term "\e[1mf\e[0moo\r\n\e[1mb\e[22mar\r\n\e[2mnot dim\e[0m\r\n" #'ignore)
      (mistty-alacritty-vt-render term cursor 0)

      (should (equal
               (concat "[f]oo\n"
                       "[b]ar\n"
                       "not dim")
               (mistty-test-content :show-property '(face ansi-color-bold)))))))

(mistty-deftest mistty-alacritty-vt-resize (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil))
        (cursor (make-marker)))
    (ert-with-test-buffer ()
      (mistty-alacritty-vt-process-bytes term "Baa, baa, black sheep have you any wool?\r\n" #'ignore)
      (mistty-alacritty-vt-render term cursor 0)
      (should (equal
               (concat "Baa, baa, black shee\n"
                       "p have you any wool?\n"
                       "\n")
               (mistty-test-content :trim nil)))

      (mistty-alacritty-vt-resize term 30 8)
      (goto-char (point-min))
      (mistty-alacritty-vt-render term cursor 0)
      (should (equal
               (concat "Baa, baa, black sheep have you\n"
                       " any wool?\n"
                       "\n")
               (mistty-test-content :trim nil))))))

(mistty-deftest mistty-alacritty-vt-resize-wrapped-in-scrollback
    (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil))
        (cursor (make-marker))
        screen-top)
    (mistty-alacritty-vt-enable-scrollback term)
    (ert-with-test-buffer ()
      (mistty-alacritty-vt-process-bytes
       term "\rBaa, baa, black sheep have you any wool?" #'ignore)
      (mistty-alacritty-vt-process-bytes term " Yes sir, yes, sir three bags full!" #'ignore)
      (mistty-alacritty-vt-process-bytes term "\r\nOne for the Master" #'ignore)
      (mistty-alacritty-vt-process-bytes term "\r\nand one for the Dame" #'ignore)
      (dotimes (i 4)
        (mistty-alacritty-vt-process-bytes term (format "\r\n%d" i) #'ignore))
      (mistty-alacritty-vt-process-bytes term "\r\n4" #'ignore)
      (setq screen-top (car (mistty-alacritty-vt-render term cursor 0)))
      (should (equal 1 (mistty-alacritty-vt-scrollback-line-count term)))
      (should
       (equal
        (concat
         "<>Baa, baa, black shee[\n]"
         "p have you any wool?[\n]"
         " Yes sir, yes, sir t[\n]"
         "hree bags full!\n"
         "One for the Master\n"
         "and one for the Dame\n"
         "0\n"
         "1\n"
         "2\n"
         "3\n"
         "4")
        (mistty-test-content :show screen-top
                             :show-property '(term-line-wrap t))))

      (mistty-alacritty-vt-resize term 30 10)
      (goto-char (point-min))
      (setq screen-top (car (mistty-alacritty-vt-render term cursor 0)))
      (should (equal 0 (mistty-alacritty-vt-scrollback-line-count term)))
      (should
       (equal
        (concat
         "<>Baa, baa, black sheep have you[\n]"
         " any wool? Yes sir, yes, sir t[\n]"
         "hree bags full!\n"
         "One for the Master\n"
         "and one for the Dame\n"
         "0\n"
         "1\n"
         "2\n"
         "3\n"
         "4")
        (mistty-test-content :show screen-top
                             :show-property '(term-line-wrap t))))

      (mistty-alacritty-vt-resize term 15 10)
      (goto-char (point-min))
      (setq screen-top (car (mistty-alacritty-vt-render term cursor 0)))
      (should (equal 4 (mistty-alacritty-vt-scrollback-line-count term)))
      (should
       (equal
        (concat
         "<>Baa, baa, black[\n]"
         " sheep have you[\n]"
         " any wool? Yes [\n]"
         "sir, yes, sir t[\n]"
         "hree bags full!\n"
         "One for the Mas[\n]"
         "ter\n"
         "and one for the[\n]"
         " Dame\n"
         "0\n"
         "1\n"
         "2\n"
         "3\n"
         "4")
        (mistty-test-content :show screen-top
                             :show-property '(term-line-wrap t))))

      ;; Make the first scrolline scroll out completely at the same
      ;; time as the screen is resized. This tests what happens when
      ;; there is scrollback to discard as well as scrollback to keep.
      (mistty-alacritty-vt-process-bytes term "\r\n5\r\n6\r\n7" #'ignore)
      (mistty-alacritty-vt-resize term 10 10)

      (goto-char (point-min))
      (setq screen-top (car (mistty-alacritty-vt-render term cursor 0)))
      (should
       (equal
        (concat
         "Baa, baa, black sheep have you any wool? Yes sir, yes, sir three bags full!\n"
         "One for the Master\n"
         "<>and one fo[\n]"
         "r the Dame\n"
         "0\n"
         "1\n"
         "2\n"
         "3\n"
         "4\n"
         "5\n"
         "6\n"
         "7")
        (mistty-test-content :show screen-top
                             :show-property '(term-line-wrap t)))))))

(mistty-deftest mistty-alacritty-vt-mark-indent (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil))
        (cursor (make-marker)))
    (ert-with-test-buffer ()
      (mistty-alacritty-vt-process-bytes
       term
       "\e]133;A\a$ \e]133;B\afor i in a b c\r\n\e[3Cecho\e[2C$i\r\n\e[3C" #'ignore)
      (mistty-alacritty-vt-render term cursor 0)
      (should
       (equal
        (concat
         "$ for i in a b c\n"
         "[   ]echo  $i\n"
         "[   ]<>\n")
        (mistty-test-content
         :trim nil :show cursor :show-property '(mistty-skip indent))))

      (mistty-alacritty-vt-process-bytes
       term
       "call\e[2C$i\r\ndone" #'ignore)
      (goto-char (point-min))
      (mistty-alacritty-vt-render term cursor 0)
      (should
       (equal
        (concat
         "$ for i in a b c\n"
         "[   ]echo  $i\n"
         "[   ]call  $i\n"
         "done\n")
        (mistty-test-content :trim nil :show-property '(mistty-skip indent))))
      )))

(mistty-deftest mistty-alacritty-vt-mark-right-prompt (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 30 10 nil))
        (cursor (make-marker)))
    (mistty-alacritty-vt-process-bytes
     term
     (concat "\e]133;A\a$ \e]133;B\aecho foo\e[10Cbar\r\n"
             "\e]133;A\a\e[24G> right\e[1G$ \e]133;B\aecho foo\r\n"
             "\e]133;A\a\e[23G> right\e[1G$ \e]133;B\aecho foo\r\n"
             "\e]133;A\a\e[22G> right\e[1G$ \e]133;B\aecho foo\r\n"
             "\e]133;A\a\e[21G> right\e[1G$ \e]133;B\aecho foo\r\n"
             "\e]133;A\a\e[24G> right\e[1G") #'ignore)
    (ert-with-test-buffer ()
        (mistty-alacritty-vt-render term cursor 0)
        (should
         (equal
          (concat
           ;; not a right prompt; bar is too much to the left
           "$ echo foo          bar\n"

           ;; a right prompt, > right is at the end
           "$ echo foo[             > right]\n"

           ;; a right prompt, > right is almost at the end (1col)
           "$ echo foo[            > right]\n"

           ;; a right prompt, > right is almost at the end (2col)
           "$ echo foo[           > right]\n"

           ;; not a right prompt; >right is too far from end
           "$ echo foo          > right\n"

           ;; a right prompt, even though there is nothing to the left
           "[                       > right]\n")
          (mistty-test-content
           :trim nil :show-property '(mistty-skip right-prompt))))

        ;; the last line shouldn't have an indent, because
        ;; right-prompt takes precedence.
        (should
         (equal
           "                       > right\n"
          (mistty-test-content
           :trim nil :start (mistty--bol (point-max) 0)
           :show-property '(mistty-skip indent)))))))

(mistty-deftest mistty-alacritty-vt-mark-right-prompt-after-blanks
    (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 30 10 nil))
        (cursor (make-marker)))
    ;; Place > right far enough from the right edge so heuristic detection
    ;; does not trigger, ensuring OSC 133 P is what marks it.
    (mistty-alacritty-vt-process-bytes
     term
     "\e]133;A\a$ \e]133;B\aecho foo\e[18G\e]133;P;k=r\a> right"
     #'ignore)
    (ert-with-test-buffer ()
      (mistty-alacritty-vt-render term cursor 0)
      (should
       (equal
        "$ echo foo[       > right]\n"
        (mistty-test-content
         :trim nil :show-property '(mistty-skip right-prompt)))))))

(mistty-deftest mistty-alacritty-vt-mark-right-prompt-no-blank
    (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 30 10 nil))
        (cursor (make-marker)))
    (mistty-alacritty-vt-process-bytes
     term
     "\e]133;A\a$ \e]133;B\aecho foo\e]133;P;k=r\a> right"
     #'ignore)
    (ert-with-test-buffer ()
      (mistty-alacritty-vt-render term cursor 0)
      (should
       (equal
        "$ echo foo[> right]\n"
        (mistty-test-content
         :trim nil :show-property '(mistty-skip right-prompt)))))))

(mistty-deftest mistty-alacritty-vt-mark-right-prompt-only-blank
    (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 30 10 nil))
        (cursor (make-marker)))
    (mistty-alacritty-vt-process-bytes
     term
     "\e]133;A\a\e[18G\e]133;P;k=r\a> right\e[1G"
     #'ignore)
    (ert-with-test-buffer ()
      (mistty-alacritty-vt-render term cursor 0)
      (should
       (equal
        "[                 > right]\n"
        (mistty-test-content
         :trim nil :show-property '(mistty-skip right-prompt))))
      ;; Should not have an indent, because right-prompt takes precedence.
      (should
       (equal
        "                 > right\n"
        (mistty-test-content
         :trim nil :show-property '(mistty-skip indent)))))))

(mistty-deftest mistty-alacritty-vt-mark-right-prompt-before-left-prompt
    (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 30 10 nil))
        (cursor (make-marker)))
    (mistty-alacritty-vt-process-bytes
     term
     "\e]133;A\a\e[18G\e]133;P;k=r\a> right\r$ \e]133;B\aecho foo"
     #'ignore)
    (ert-with-test-buffer ()
      (mistty-alacritty-vt-render term cursor 0)
      (should
       (equal
        "$ echo foo[       > right]\n"
        (mistty-test-content
         :trim nil :show-property '(mistty-skip right-prompt)))))))

(mistty-deftest mistty-alacritty-vt-mark-right-prompt-after-literal-spaces
    (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 30 10 nil))
        (cursor (make-marker)))
    (mistty-alacritty-vt-process-bytes
     term
     "\e]133;A\a$ \e]133;B\aecho foo  \e[18G\e]133;P;k=r\a> right"
     #'ignore)
    (ert-with-test-buffer ()
      (mistty-alacritty-vt-render term cursor 0)
      (should
       (equal
        "$ echo foo  [     > right]\n"
        (mistty-test-content
         :trim nil :show-property '(mistty-skip right-prompt)))))))

(mistty-deftest mistty-alacritty-vt-mark-right-prompt-before-blanks
    (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 30 10 nil))
        (cursor (make-marker)))
    (mistty-alacritty-vt-process-bytes
     term
     "\e]133;A\a$ \e]133;B\aecho foo\e]133;P;k=r\a\e[18G> right"
     #'ignore)
    (ert-with-test-buffer ()
      (mistty-alacritty-vt-render term cursor 0)
      (should
       (equal
        "$ echo foo[       > right]\n"
        (mistty-test-content
         :trim nil :show-property '(mistty-skip right-prompt)))))))

(mistty-deftest mistty-alacritty-vt-mark-right-prompt-osc133-p-multiline
    (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 30 10 nil))
        (cursor (make-marker)))
    (mistty-alacritty-vt-process-bytes
     term
     "\e]133;A\a~/dir\e[18G\e]133;P;k=r\a(main)\r\n$ \e]133;B\aecho foo"
     #'ignore)
    (ert-with-test-buffer ()
      (mistty-alacritty-vt-render term cursor 0)
      (should
       (equal
        "~/dir[            (main)]\n$ echo foo\n"
        (mistty-test-content
         :trim nil :show-property '(mistty-skip right-prompt)))))))

(mistty-deftest mistty-alacritty-vt-mark-continue-prompt-secondary
    (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 30 10 nil))
        (cursor (make-marker)))
    (mistty-alacritty-vt-process-bytes
     term
     (concat "\e]133;A\a$ \e]133;B\afor i in a b c\r\n"
             "\e]133;A;k=s\a> \e]133;B\aecho $i")
     #'ignore)
    ;; Secondary prompt stays part of the initial prompt and does not
    ;; overwrite :user-input-start.
    (should (equal '((start-prompt 1 osc133 0 nil)
                     (update-prompt :user-input-start (0 . 2)))
                   (mistty-alacritty-vt-collect-changes term)))
    (ert-with-test-buffer ()
      (mistty-alacritty-vt-render term cursor 0)
      (should
       (equal
        (concat
         "$ for i in a b c\n"
         "[> ]echo $i\n")
        (mistty-test-content
         :trim nil :show-property '(mistty-skip continue-prompt))))
      (goto-char (point-min))
      (forward-line 1)
      (should (equal '(nil "" nil nil)
                     (get-text-property (point) 'yank-handler))))))

(mistty-deftest mistty-alacritty-vt-mark-continue-prompt-continuation
    (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 30 10 nil))
        (cursor (make-marker)))
    (mistty-alacritty-vt-process-bytes
     term
     (concat "\e]133;A\aIn [1]: \e]133;B\afor i in (1, 2):\r\n"
             "\e]133;A;k=c\a   ...: \e]133;B\aprint(i)")
     #'ignore)
    (ert-with-test-buffer ()
      (mistty-alacritty-vt-render term cursor 0)
      (should
       (equal
        (concat
         "In [1]: for i in (1, 2):\n"
         "[   ...: ]print(i)\n")
        (mistty-test-content
         :trim nil :show-property '(mistty-skip continue-prompt)))))))

(mistty-deftest mistty-alacritty-vt-mark-continue-prompt-multiple
    (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 30 10 nil))
        (cursor (make-marker)))
    (ert-with-test-buffer ()
      (mistty-alacritty-vt-process-bytes
       term
       (concat "\e]133;A\a$ \e]133;B\afor i in a b c\r\n"
               "\e]133;A;k=s\a> \e]133;B\ado\r\n")
       #'ignore)
      (mistty-alacritty-vt-render term cursor 0)

      (mistty-alacritty-vt-process-bytes
       term
       (concat "\e]133;A;k=c\a>> \e]133;B\aecho $i\r\n"
               "\e]133;A;k=s\a> \e]133;B\adone")
       #'ignore)
      (goto-char (point-min))
      (mistty-alacritty-vt-render term cursor 0)
      (should
       (equal
        (concat
         "$ for i in a b c\n"
         "[> ]do\n"
         "[>> ]echo $i\n"
         "[> ]done\n")
        (mistty-test-content
         :trim nil :show-property '(mistty-skip continue-prompt)))))))

(mistty-deftest mistty-alacritty-vt-mark-continue-prompt-unclosed
    (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 30 10 nil))
        (cursor (make-marker)))
    (mistty-alacritty-vt-process-bytes
     term
     (concat "\e]133;A\a$ \e]133;B\afor i in a b c\r\n"
             "\e]133;A;k=c\a\e]133;B\aempty\r\n"
             "\e]133;A;k=s\a> unclosed")
     #'ignore)
    (ert-with-test-buffer ()
      (mistty-alacritty-vt-render term cursor 0)
      (should
       (equal
        (concat
         "$ for i in a b c\n"
         "empty\n"
         "> unclosed\n")
        (mistty-test-content
         :trim nil :show-property '(mistty-skip continue-prompt)))))))

(mistty-deftest mistty-alacritty-vt-link (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil))
        (cursor (make-marker)))
    (ert-with-test-buffer ()
      (mistty-alacritty-vt-process-bytes
       term
       "hello \e]8;;http://www.example.com/world\e\\world\e]8;;\e\\ !" #'ignore)
      (mistty-alacritty-vt-render term cursor 0)
      (goto-char (point-min))
      (search-forward "world")
      (let* ((hello-beg (match-beginning 0))
             (hello-end (match-end 0))
             (button (button-at hello-beg)))
        (should-not (null button))
        (should (button-at (1- hello-end)))
        (should-not (button-at (1- hello-beg)))
        (should-not (button-at (1+ hello-end)))
        (should (eq 'ansi-osc-hyperlink (button-get button 'type)))
        (should (equal "http://www.example.com/world" (button-get button 'browse-url-data)))))))

(mistty-deftest mistty-alacritty-vt-consecutive-links (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil))
        (cursor (make-marker)))
    (ert-with-test-buffer ()
      (mistty-alacritty-vt-process-bytes
       term
       (concat "\e]8;;http://www.example.com/hello\e\\hello \e]8;;\e\\"
               "\e]8;;http://www.example.com/world\e\\world\e]8;;\e\\ !") #'ignore)
      (mistty-alacritty-vt-render term cursor 0)
      (goto-char (point-min))
      (search-forward "hello")
      (should (equal "http://www.example.com/hello" (button-get (button-at (match-beginning 0)) 'browse-url-data)))
      (should (equal "http://www.example.com/hello" (button-get (button-at (1- (match-end 0))) 'browse-url-data)))
      (search-forward "world")
      (should (equal "http://www.example.com/world" (button-get (button-at (match-beginning 0)) 'browse-url-data)))
      (should (equal "http://www.example.com/world" (button-get (button-at (1- (match-end 0))) 'browse-url-data))))))

(mistty-deftest mistty-alacritty-vt-set-title (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil))
        (cursor (make-marker)))
    (should (null (mistty-alacritty-vt-process-bytes
                   term "foo\e]0;window-title\e\\bar" #'ignore)))
    (should (equal
             '((title . "window-title"))
             (mistty-alacritty-vt-collect-changes term)))
    (ert-with-test-buffer ()
       (mistty-alacritty-vt-render term cursor 0)
       (should (equal "foobar" (mistty-test-content))))))

(mistty-deftest mistty-alacritty-vt-osc52-update-kill-ring (:features mistty-alacritty-vt :shell none)
  (let* ((term (mistty-alacritty-vt-make-vterm 80 10 '(:osc52 only-copy))))
    (kill-new "initial")
    (mistty-alacritty-vt-process-bytes
     term (format "\e]52;c;%s\a" (base64-encode-string "baa1")) #'ignore)
    (mistty-alacritty-vt-process-bytes
     term (format "\e]52;c;%s\a" (base64-encode-string "baa2")) #'ignore)

    (should (equal "baa2" (nth 0 kill-ring)))
    (should (equal "baa1" (nth 1 kill-ring)))
    (should (equal "initial" (nth 2 kill-ring)))))

(mistty-deftest mistty-alacritty-vt-osc52-clear (:features mistty-alacritty-vt :shell none)
  (let* ((term (mistty-alacritty-vt-make-vterm 80 10 '(:osc52 only-copy))))
    (kill-new "initial")
    (mistty-alacritty-vt-process-bytes
     term (format "\e]52;c;%s\a" (base64-encode-string "baa1")) #'ignore)
    (should (equal "baa1" (nth 0 kill-ring)))

    ;; TODO: This is a "clear" operation. It doesn't fit well into
    ;; Emacs kill-ring concept. Should clear actually remove the
    ;; value? should it be ignored?
    (mistty-alacritty-vt-process-bytes term "\e]52;c;\a" #'ignore)
    (should (equal "" (nth 0 kill-ring)))
    (should (equal "baa1" (nth 1 kill-ring)))))

(mistty-deftest mistty-alacritty-vt-osc52-disabled (:features mistty-alacritty-vt :shell none)
  (let* ((term (mistty-alacritty-vt-make-vterm 80 10 '(:osc52 nil))))
    (kill-new "initial")
    (should
     (equal nil
            (mistty-test-process-bytes
             term
             (format "\e]52;c;%s\a" (base64-encode-string "foo, bar")))))

    ;; copy did not work
    (should (equal "initial" (current-kill 0)))

    ;; paste did not work
    (should (equal nil (mistty-alacritty-vt-process-bytes
                        term "\e]52;c;?\a" #'ignore)))))

(mistty-deftest mistty-alacritty-vt-osc52-only-copy (:features mistty-alacritty-vt :shell none)
  (let* ((term (mistty-alacritty-vt-make-vterm 80 10 '(:osc52 only-copy))))
    (kill-new "initial")
    (should
     (equal nil
            (mistty-test-process-bytes
             term
             (format "\e]52;c;%s\a" (base64-encode-string "foo, bar")))))

    (should (equal "foo, bar" (current-kill 0)))

    ;; paste did not work
    (should (equal nil (mistty-alacritty-vt-process-bytes
                        term "\e]52;c;?\a" #'ignore)))))

(mistty-deftest mistty-alacritty-vt-osc52-only-paste (:features mistty-alacritty-vt :shell none)
  (let* ((term (mistty-alacritty-vt-make-vterm 80 10 '(:osc52 only-paste))))
    (kill-new "initial")
    (should
     (equal nil
            (mistty-test-process-bytes
             term (format "value\e]52;c;%s\a is " (base64-encode-string "foo, bar")))))
    ;; copying didn't work
    (should (equal "initial" (current-kill 0)))

    (should (equal (list (format "\e]52;c;%s\a"
                           (base64-encode-string "initial")))
                   (mistty-test-process-bytes term "\e]52;c;?\a.")))))

(mistty-deftest mistty-alacritty-vt-osc52-copy-paste (:features mistty-alacritty-vt :shell none)
  (let* ((term (mistty-alacritty-vt-make-vterm 80 10 '(:osc52 copy-paste))))
    (kill-new "initial")
    (should
     (equal nil
            (mistty-test-process-bytes
             term (format "value\e]52;c;%s\a is " (base64-encode-string "foo, bar")))))
    (should (equal "foo, bar" (current-kill 0)))

    (kill-new "new value")
    (should (equal (list (format "\e]52;c;%s\a"
                           (base64-encode-string "new value")))
                   (mistty-test-process-bytes term "\e]52;c;?\a.")))))

(mistty-deftest mistty-alacritty-vt-render-partial (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 80 24 nil)))
    (mistty-alacritty-vt-process-bytes term "baa, baa\r\nblack sheep\r\nhave you any wool?\r\n" #'ignore)
    (ert-with-test-buffer ()
      (let ((cursor (make-marker)))
        (mistty-alacritty-vt-render term cursor 0)
        (should
         (equal
          (concat
           "baa, baa\n"
           "black sheep\n"
           "have you any wool?\n\n")
          (mistty-test-content :trim nil)))

        ;; append; partial rendering OK
        (mistty-alacritty-vt-process-bytes term "yes, sir!" #'ignore)
        (put-text-property (point-min) (point-max) 'existing 1)
        (goto-char (point-min))
        (mistty-alacritty-vt-render term cursor 0)
        (should
         (equal
          (concat
           "[baa, baa\n"
           "black sheep\n"
           "have you any wool?\n]"
           "yes, sir!\n")
          (mistty-test-content :trim nil :show-property '(existing 1))))

        ;; edit line; partial rendering OK
        (mistty-alacritty-vt-process-bytes term "\r\e[2A\e[6Ctiger" #'ignore)
        (put-text-property (point-min) (point-max) 'existing 2)
        (goto-char (point-min))
        (mistty-alacritty-vt-render term cursor 0)
        (should
         (equal
          (concat
           "[baa, baa\n"
           "]black tiger\n"
           "[have you any wool?\n"
           "]yes, sir!\n") ;; modified because the cursor used to be there
          (mistty-test-content :trim nil :show-property '(existing 2))))))))


(mistty-deftest mistty-alacritty-vt-render-partial-detect-issues (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 80 24 nil)))
    (mistty-alacritty-vt-process-bytes term "baa, baa\r\nblack sheep\r\nhave you any wool?\r\n" #'ignore)
    (ert-with-test-buffer ()
      (let ((bufa (current-buffer)))
        (ert-with-test-buffer ()
          (let ((bufb (current-buffer))
                (cursor (make-marker)))
            (with-current-buffer bufa
              (goto-char (point-min))
              (mistty-alacritty-vt-render term cursor 0)
              (should
               (equal
                (concat
                 "baa, baa\n"
                 "black sheep\n"
                 "have you any wool?\n\n")
                (mistty-test-content :trim nil)))
              (put-text-property (point-min) (point-max) 'existing t))

            ;; append; full rendering is required since it's on the
            ;; wrong buffer.
            (with-current-buffer bufb
              (mistty-alacritty-vt-process-bytes term "yes, sir!\r\n" #'ignore)
              (goto-char (point-min))
              (mistty-alacritty-vt-render term cursor 0)
              (should
               (equal
                (concat
                 "baa, baa\n"
                 "black sheep\n"
                 "have you any wool?\n"
                 "yes, sir!\n\n")
                (mistty-test-content :trim nil :show-property '(existing t))))
              (put-text-property (point-min) (point-max) 'existing t))

            ;; append; partial rendering OK, since it's on the same buffer.
            (with-current-buffer bufb
              (mistty-alacritty-vt-process-bytes term "yes, sir!\r\n" #'ignore)
              (goto-char (point-min))
              (mistty-alacritty-vt-render term cursor 0)
              (should
               (equal
                (concat
                 "[baa, baa\n"
                 "black sheep\n"
                 "have you any wool?\n"
                 "yes, sir!\n]"
                 "yes, sir!\n\n")
                (mistty-test-content :trim nil :show-property '(existing t)))))

            ;; append; full rendering is required since the buffer changed, even
            ;; though some data exist from the first rendering.
            (with-current-buffer bufa
              (mistty-alacritty-vt-process-bytes term "three bags full!\r\n" #'ignore)
              (goto-char (point-min))
              (mistty-alacritty-vt-render term cursor 0)
              (should
               (equal
                (concat
                 "baa, baa\n"
                 "black sheep\n"
                 "have you any wool?\n"
                 "yes, sir!\n"
                 "yes, sir!\n"
                 "three bags full!\n\n")
                (mistty-test-content :trim nil :show-property '(existing t)))))))))))

(mistty-deftest mistty-alacritty-vt-render-screen (:features mistty-alacritty-vt :shell none)
  (let ((term (mistty-alacritty-vt-make-vterm 20 10 nil))
        (cursor (make-marker)))
    ;; even mostly empty, the whole screen is drawn in alt screen mode
    (mistty-alacritty-vt-process-bytes term "\e[?1049h\r0" #'ignore)
    (ert-with-test-buffer ()
      (mistty-alacritty-vt-render term cursor 0)
      (should
       (equal
        (concat
         "0<>\n"
         "\n"
         "\n"
         "\n"
         "\n"
         "\n"
         "\n"
         "\n"
         "\n"
         "\n")
        (mistty-test-content :trim nil :show cursor)))

      ;; fill the screen and add some lines to scrollback
      (dotimes (i 15)
        (mistty-alacritty-vt-process-bytes term (format "\r\n%d" (1+ i)) #'ignore))
      (goto-char (point-min))
      (mistty-alacritty-vt-render term cursor 0)
      (should
       (equal
        (concat
         "6\n"
         "7\n"
         "8\n"
         "9\n"
         "10\n"
         "11\n"
         "12\n"
         "13\n"
         "14\n"
         "15<>\n")
        (mistty-test-content :trim nil :show cursor)))

      (mistty-alacritty-vt-process-bytes term "... and more" #'ignore)
      (goto-char (point-min))
      (mistty-alacritty-vt-render term cursor 0)
      (should
       (equal
        (concat
         "6\n"
         "7\n"
         "8\n"
         "9\n"
         "10\n"
         "11\n"
         "12\n"
         "13\n"
         "14\n"
         "15... and more<>\n")
        (mistty-test-content :trim nil :show cursor)))


      (mistty-alacritty-vt-process-bytes term "\r\n16\r\n17" #'ignore)
      (goto-char (point-min))
      (mistty-alacritty-vt-render term cursor 0)
      (should
       (equal
        (concat
         "8\n"
         "9\n"
         "10\n"
         "11\n"
         "12\n"
         "13\n"
         "14\n"
         "15... and more\n"
         "16\n"
         "17<>\n")
        (mistty-test-content :trim nil :show cursor))))))

(mistty-deftest mistty-alacritty-vt-render-scrollback-after-reset
    (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 80 24 nil))
        (cursor (make-marker)))
    (mistty-alacritty-vt-enable-scrollback vterm)

    (mistty-alacritty-vt-process-bytes vterm "Baa, baa, black sheep\r\n" #'ignore)
    (mistty-alacritty-vt-process-bytes vterm "have you any wool?\ecreset." #'ignore)
    (should (equal '((clear-scrollback . 0) (reset))
                   (mistty-alacritty-vt-collect-changes vterm)))

    (ert-with-test-buffer ()
      (goto-char (point-min))
      (let ((screen-top (car (mistty-alacritty-vt-render vterm cursor 0))))
        (should (equal
                 "<>reset."
                 (mistty-test-content :show screen-top)))))))

(mistty-deftest mistty-alacritty-vt-render-scrollback-after-reset-with-prompt
    (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 80 24 nil))
        (cursor (make-marker)))
    (mistty-alacritty-vt-enable-scrollback vterm)

    (mistty-alacritty-vt-process-bytes vterm "Baa, baa, black sheep\r\n" #'ignore)
    (mistty-alacritty-vt-process-bytes vterm "\e]133;A\a$ \e]133;B\acmd\r\n\e]133;C\a" #'ignore)
    (mistty-alacritty-vt-process-bytes vterm "have you any wool?\ecreset." #'ignore)
    (should (equal '((start-prompt 1 osc133 1 nil)
                     (update-prompt :user-input-start (1 . 2))
                     (end-prompt 2)
                     (clear-scrollback . 2)
                     (reset))
                   (mistty-alacritty-vt-collect-changes vterm)))

    (ert-with-test-buffer ()
      (goto-char (point-min))
      (let ((screen-top (car (mistty-alacritty-vt-render vterm cursor 0))))
        (should (equal
                 (concat
                  "Baa, baa, black sheep\n"
                  "$ cmd\n"
                  "<>reset.")
                 (mistty-test-content :show screen-top)))))))

(mistty-deftest mistty-alacritty-vt-report-toggle-kkp
                (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 80 24 nil)))
    ;; turn on the kitty keyboard protocol
    (mistty-alacritty-vt-process-bytes vterm "\e[>1u" #'ignore)
    (should (equal '((kkp . t)) (mistty-alacritty-vt-collect-changes vterm)))
    ;; push some flag
    (mistty-alacritty-vt-process-bytes vterm "\e[>8u" #'ignore)
    (should (equal nil (mistty-alacritty-vt-collect-changes vterm)))
    (mistty-alacritty-vt-process-bytes vterm "foobar" #'ignore)
    (should (equal nil (mistty-alacritty-vt-collect-changes vterm)))
    ;; pop the previous flag (8)
    (mistty-alacritty-vt-process-bytes vterm "\e[<u" #'ignore)
    (should (equal nil (mistty-alacritty-vt-collect-changes vterm)))
    ;; turn off the kitty keyboard protocol
    (mistty-alacritty-vt-process-bytes vterm "\e[<u" #'ignore)
    (should (equal '((kkp . nil)) (mistty-alacritty-vt-collect-changes vterm)))))

(mistty-deftest mistty-alacritty-vt-kitty-key-seq
    (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 80 24 nil)))
    ;; turn on the kitty keyboard protocol
    (mistty-alacritty-vt-process-bytes vterm "\e[>1u" #'ignore)
    (should (equal '((kkp . t)) (mistty-alacritty-vt-collect-changes vterm)))

    (pcase-dolist
        (`(,expected ,key)
         `(("\e[97;5u" "C-a")
           ("\e[97;3u" "M-a")
           ("\e[97;2u" "S-a")
           ("\e[97;6u" "S-C-a")
           ("\e[97;4u" "S-M-a")
           ("\e[97;7u" "C-M-a")
           ("\e[97;9u" "s-a")
           ("\e[97;10u" "S-s-a")
           ("\e[13;5u" "C-<return>")
           ("\e[109;5u" "C-m")
           ("\e[106;5u" "C-j")
           ("\e[46;5u" "C-.")
           ("\e[47;5u" "C-/")
           ("\e[64;5u" "C-@")
           ("\e[105;5u" "C-i") ;; not tab
           ("\e[9;2u" "S-<tab>")
           ("\e[32;2u" "S-SPC")
           ("\e[32;5u" "C-SPC")

           ;; make sure characters are let through as-is, including
           ;; non-ascii, uppercase, lowercase and accents.
           ("h" "h")
           ("hello" "hello")
           ("T" "T")
           ("TERM" "TERM")
           ("Ο Ορφανός του Κος" "Ο SPC Ορφανός SPC του SPC Κος")
           ("ゴースの遺子" "ゴースの遺子")

           ;; exceptions: these keys produce the legacy output even
           ;; when kitty is enabled, at least in the base conversion
           ;; level we use in this test.
           ("\15" "<return>")
           ("\C-?" "<backspace>")
           ("\t" "<tab>")
           (" " "SPC")))
      (should
       (equal
        expected
        (mapconcat
         (lambda (key)
           (mistty-alacritty-vt-kitty-key-seq
            vterm
            key
            (vconcat (event-modifiers key))
            (event-basic-type key)))
         (kbd key) ""))))))

(mistty-deftest mistty-alacritty-vt-kkp-progressive-enhancements
    (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 80 24 nil)))
    ;; turn on all flags of the kitty keyboard protocol
    (mistty-alacritty-vt-process-bytes vterm "\e[>29u" #'ignore)
    (should (equal '((kkp . t))
                   (mistty-alacritty-vt-collect-changes vterm)))

    ;; but only one flag was actually enabled
    (should (equal '("\e[?1u") (mistty-test-process-bytes vterm "\e[?u")))))

(mistty-deftest mistty-alacritty-vt-report-mouse
    (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 80 24 nil)))
    ;; turn on mouse reporting
    (mistty-alacritty-vt-process-bytes vterm "\e[?1000h" #'ignore)
    (should (equal '((mouse . click))
                   (mistty-alacritty-vt-collect-changes vterm)))
    ;; ask also for button events
    (mistty-alacritty-vt-process-bytes vterm "\e[?1002h" #'ignore)
    (should (equal '((mouse . drag))
                   (mistty-alacritty-vt-collect-changes vterm)))
    ;; ask for all events
    (mistty-alacritty-vt-process-bytes vterm "\e[?1003h" #'ignore)
    (should (equal '((mouse . motion))
                   (mistty-alacritty-vt-collect-changes vterm)))

    ;; deactivate
    (mistty-alacritty-vt-process-bytes vterm "\e[?1000l" #'ignore)
    (should (null (mistty-alacritty-vt-collect-changes vterm)))))

(mistty-deftest mistty-alacritty-vt-report-show-cursor
    (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 80 24 nil)))
    (mistty-alacritty-vt-process-bytes vterm "\e[?25h" #'ignore)
    (should (null (mistty-alacritty-vt-collect-changes vterm)))

    (mistty-alacritty-vt-process-bytes vterm "\e[?25l" #'ignore)
    (should (equal '((cursor . nil))
                   (mistty-alacritty-vt-collect-changes vterm)))
    (should (null (mistty-alacritty-vt-collect-changes vterm)))

    (mistty-alacritty-vt-process-bytes vterm "\e[?25h" #'ignore)
    (should (equal '((cursor . t))
                   (mistty-alacritty-vt-collect-changes vterm)))
    (should (null (mistty-alacritty-vt-collect-changes vterm)))))

(mistty-deftest mistty-alacritty-vt-report-app-keypad
    (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 80 24 nil)))
    (mistty-alacritty-vt-process-bytes vterm "\e>" #'ignore)
    (should (null (mistty-alacritty-vt-collect-changes vterm)))

    (mistty-alacritty-vt-process-bytes vterm "\e=" #'ignore)
    (should (equal '((app-keypad . t))
                   (mistty-alacritty-vt-collect-changes vterm)))
    (should (null (mistty-alacritty-vt-collect-changes vterm)))

    (mistty-alacritty-vt-process-bytes vterm "\e>" #'ignore)
    (should (equal '((app-keypad . nil))
                   (mistty-alacritty-vt-collect-changes vterm)))
    (should (null (mistty-alacritty-vt-collect-changes vterm)))))

(mistty-deftest mistty-alacritty-vt-mouse-seq-disabled
    (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 80 24 nil)))
    (should (null (mistty-alacritty-vt-mouse-seq vterm 'press 1 [] 0 0)))))

(mistty-deftest mistty-alacritty-vt-mouse-seq-click-events
    (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 80 24 nil)))
    (should (null (mistty-alacritty-vt-mouse-seq vterm 'press 1 [] 0 0)))
    (mistty-alacritty-vt-process-bytes vterm "\e]133;A;click_events=1\a$ \e]133;B\a" #'ignore)

    ;; OSC 133 prompt with click_events is reported as prompt option.
    (let ((changes (mistty-alacritty-vt-collect-changes vterm)))
      (should-not (alist-get 'mouse changes))
      (should (equal '(:movement-type click) (alist-get 'update-prompt changes))))

    ;; mouse_seq can encode clicks in SGR format
    (should (equal "\e[<0;1;1M" (mistty-alacritty-vt-mouse-seq vterm 'press 1 [] 0 0)))
    (should (equal "\e[<0;1;1m" (mistty-alacritty-vt-mouse-seq vterm 'release 1 [] 0 0)))

    ;; Mouse mode can be enabled and disabled independently.
    (mistty-alacritty-vt-process-bytes vterm "\e[?1002h" #'ignore)
    (should (equal '((mouse . drag)) (mistty-alacritty-vt-collect-changes vterm)))

    (mistty-alacritty-vt-process-bytes vterm "\e[?1002l" #'ignore)
    (should (equal '((mouse . nil)) (mistty-alacritty-vt-collect-changes vterm)))

    ;; mouse_seq can *still* encode clicks
    (should (equal "\e[<0;1;1M" (mistty-alacritty-vt-mouse-seq vterm 'press 1 [] 0 0)))

    (mistty-alacritty-vt-process-bytes vterm "\e]133;C\aecho ok\r\n\e]133;D\a" #'ignore)

    ;; mouse_seq cannot encode clicks after prompt end
    (should (null (mistty-alacritty-vt-mouse-seq vterm 'press 1 [] 0 0)))))

(mistty-deftest mistty-alacritty-vt-osc133-movement-type
    (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 80 24 nil)))
    (mistty-alacritty-vt-process-bytes vterm "\e]133;A;special_key=1\a$ " #'ignore)
    (let ((changes (mistty-alacritty-vt-collect-changes vterm)))
      (should (equal '(:movement-type multiline :left-key "\e[1;1u" :right-key "\e[1u")
                     (alist-get 'update-prompt changes))))

    (mistty-alacritty-vt-process-bytes vterm "\r\n\e]133;A;cl=line\a$ " #'ignore)
    (let ((changes (mistty-alacritty-vt-collect-changes vterm)))
      (should (equal '(:movement-type line)
                     (alist-get 'update-prompt changes))))

    (mistty-alacritty-vt-process-bytes vterm "\r\n\e]133;A;cl=m\a$ " #'ignore)
    (let ((changes (mistty-alacritty-vt-collect-changes vterm)))
      (should (equal '(:movement-type multiline)
                     (alist-get 'update-prompt changes))))

    (mistty-alacritty-vt-process-bytes vterm "\r\n\e]133;A;cl=v\a$ " #'ignore)
    (let ((changes (mistty-alacritty-vt-collect-changes vterm)))
      (should (equal '(:movement-type vertical)
                     (alist-get 'update-prompt changes))))

    (mistty-alacritty-vt-process-bytes vterm "\r\n\e]133;A;cl=w\a$ " #'ignore)
    (let ((changes (mistty-alacritty-vt-collect-changes vterm)))
      (should (equal '(:movement-type vertical)
                     (alist-get 'update-prompt changes))))))

(mistty-deftest mistty-alacritty-vt-osc133-user-input-start
    (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 80 24 nil))
        (cursor (make-marker)))
    ;; user-input-start should report scrolline and char count, not
    ;; scrolline and column. While this is usually the same, there may
    ;; be a difference when the prompt contains zero-width chars,
    ;; combining chars or wide chars.

    ;; zero-width chars
    (mistty-alacritty-vt-process-bytes
     vterm
     (concat "\e]133;A\a" (encode-coding-string "a\u200b$ " 'utf-8) "\e]133;B\aone")
     #'ignore)
    (should (equal '((start-prompt 1 osc133 0 nil)
                     (update-prompt :user-input-start (0 . 4)))
                   (mistty-alacritty-vt-collect-changes vterm)))

    ;; Combining character
    (mistty-alacritty-vt-process-bytes
     vterm
     (concat "\r\n\e]133;A\a" (encode-coding-string "e\u0301$ " 'utf-8) "\e]133;B\atwo")
     #'ignore)
    (should (equal '((end-prompt 1)
                     (start-prompt 2 osc133 1 nil)
                     (update-prompt :user-input-start (1 . 4)))
                   (mistty-alacritty-vt-collect-changes vterm)))

    ;; Wide character
    (mistty-alacritty-vt-process-bytes
     vterm
     (concat "\r\n\e]133;A\a" (encode-coding-string "\U0001F7E7$ " 'utf-8) "\e]133;B\athree")
     #'ignore)
    (should (equal '((end-prompt 2)
                     (start-prompt 3 osc133 2 nil)
                     (update-prompt :user-input-start (2 . 3)))
                   (mistty-alacritty-vt-collect-changes vterm)))

    ;; Check also the corresponding prompt ranges.
    (ert-with-test-buffer ()
      (mistty-alacritty-vt-render vterm cursor 0)
      (should
       (equal
        (concat "[a\u200b$ ]one\n"
                "[e\u0301$ ]two\n"
                "[\U0001F7E7$ ]three\n")
        (mistty-test-content
         :trim nil :show-property '(category mistty--category-prompt)))))))


(mistty-deftest mistty-alacritty-vt-mouse-seq-x10
    (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 80 24 nil)))
    ;; Send clicks and drag
    (mistty-alacritty-vt-process-bytes vterm "\e[?1002h" #'ignore)
    (should (equal '((mouse . drag))
                   (mistty-alacritty-vt-collect-changes vterm)))

    (pcase-dolist
        (`(,expected ,action ,button ,mods ,line ,col)
         `(("\e[M !!" press 1 [] 0 0)
           ("\e[M!!!" press 2 [] 0 0)
           ("\e[M\"!!" press 3 [] 0 0)
           ("\e[M#!!" release 1 [] 0 0)
           ("\e[M#!!" release 2 [] 0 0)
           ("\e[M#!!" release 3 [] 0 0)

           ;; coordinates
           ("\e[M &+" press 1 [] 5 10)

           ;; motion (drag), including out-of-bound ones
           ("\33[M@$*" motion 1 [] 3 9)
           ("\33[M@p!" motion 1 [] 90 -10)
           ("\33[M@!8" motion 1 [] -10 25)

           ;; modifiers
           ("\e[M$!!" press 1 [shift] 0 0)
           ("\e[M0!!" press 1 [control] 0 0)
           ("\e[M(!!" press 1 [meta] 0 0)
           ("\e[M(!!" press 1 [alt] 0 0)
           ("\e[M4!!" press 1 [control shift] 0 0)

           ;; out of bounds
           ("\33[M !!" press 1 [] 0 -1)
           ("\33[M !8" press 1 [] 0 24)
           ("\33[M p!" press 1 [] 80 0)

           ;; unsupported action or button
           (nil invalid 1 [] 0 0)
           (nil press 99 [] 0 0)

           ;; motion without button is ignored in drag mode
           (nil motion nil [] 3 9)))
      (should
       (equal
        expected
        (mistty-alacritty-vt-mouse-seq vterm action button mods line col))))))

(mistty-deftest mistty-alacritty-vt-mouse-seq-sgr (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 80 24 nil)))

    ;; Send clicks and drag
    (mistty-alacritty-vt-process-bytes vterm "\e[?1002h" #'ignore)
    (should (equal '((mouse . drag))
                   (mistty-alacritty-vt-collect-changes vterm)))

    ;; Select SGR format
    (mistty-alacritty-vt-process-bytes vterm "\e[?1006h" #'ignore)

    (pcase-dolist
        (`(,expected ,action ,button ,mods ,line ,col)
         `(("\e[<0;1;1M" press 1 [] 0 0)
           ("\e[<1;1;1M" press 2 [] 0 0)
           ("\e[<2;1;1M" press 3 [] 0 0)
           ("\e[<64;1;1M" press 4 [] 0 0) ;; wheel down
           ("\e[<65;1;1M" press 5 [] 0 0) ;; wheel up
           ("\e[<0;1;1m" release 1 [] 0 0)
           ("\e[<1;1;1m" release 2 [] 0 0)
           ("\e[<2;1;1m" release 3 [] 0 0)

           ;; coordinates
           ("\e[<0;3;5M" press 1 [] 2 4)

           ;; motion (drag), including out-of-bound ones
           ("\33[<32;4;10M" motion 1 [] 3 9)
           ("\33[<32;80;1M" motion 1 [] 90 -10)
           ("\33[<32;1;24M" motion 1 [] -10 25)
           ("\33[<33;4;10M" motion 2 [] 3 9)
           (nil motion 3 [] 3 9)
           (nil motion 4 [] 3 9)
           (nil motion 5 [] 3 9)

           ;; modifiers
           ("\e[<4;1;1M" press 1 [shift] 0 0)
           ("\e[<16;1;1M" press 1 [control] 0 0)
           ("\e[<8;1;1M" press 1 [meta] 0 0)
           ("\e[<20;1;1M" press 1 [control shift] 0 0)
           ("\e[<28;1;1M" press 1 [control meta shift] 0 0)

           ;; motion without button is ignored in drag mode
           (nil motion nil [] 3 9)))
      (should
       (equal
        expected
        (mistty-alacritty-vt-mouse-seq vterm action button mods line col))))))

(mistty-deftest mistty-alacritty-vt-mouse-seq-motion-x10
    (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 80 24 nil)))
    (mistty-alacritty-vt-process-bytes vterm "\e[?1003h" #'ignore) ;; motion

    ;; format defaults to X10
    (pcase-dolist
        (`(,expected ,action ,button ,mods ,x ,y)
         `(;; motion without button
           ("\e[MC$*" motion nil [] 3 9)
           ;; repeated motion in the same cell is deduplicated
           (nil motion nil [] 3 9)
           ;; motion to a different cell
           ("\e[MC%*" motion nil [] 4 9)
           ;; modifiers with no button
           ("\e[MG&*" motion nil [shift] 5 9)
           ;; out-of-bounds motion without button is ignored
           (nil motion nil [] -1 0)
           (nil motion nil [] 80 0)
           (nil motion nil [] 0 -1)
           (nil motion nil [] 0 24)
           ;; out-of-bounds motion with button (drag) is clamped and reported
           ("\e[M@p!" motion 1 [] 90 -10)))
      (should
       (equal
        expected
        (mistty-alacritty-vt-mouse-seq vterm action button mods x y))))))

(mistty-deftest mistty-alacritty-vt-mouse-seq-motion-sgr
    (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 80 24 nil)))
    (mistty-alacritty-vt-process-bytes vterm "\e[?1003h" #'ignore) ; motion
    (mistty-alacritty-vt-process-bytes vterm "\e[?1006h" #'ignore) ; SGR

    (pcase-dolist
        (`(,expected ,action ,button ,mods ,x ,y)
         `(;; motion without button
           ("\e[<35;4;10M" motion nil [] 3 9)
           ;; repeated motion in the same cell is deduplicated
           (nil motion nil [] 3 9)
           ;; motion to a different cell
           ("\e[<35;5;10M" motion nil [] 4 9)
           ;; modifiers with no button
           ("\e[<39;6;10M" motion nil [shift] 5 9)
           ("\e[<51;7;10M" motion nil [control] 6 9)
           ("\e[<43;8;10M" motion nil [meta] 7 9)
           ;; out-of-bounds motion without button is ignored
           (nil motion nil [] -1 0)
           (nil motion nil [] 80 0)
           (nil motion nil [] 0 -1)
           (nil motion nil [] 0 24)
           ;; out-of-bounds motion with button (drag) is clamped and reported
           ("\e[<32;80;1M" motion 1 [] 90 -10)
           ("\e[<32;1;24M" motion 1 [] -10 25)))
      (should
       (equal
        expected
        (mistty-alacritty-vt-mouse-seq vterm action button mods x y))))))

(mistty-deftest mistty-alacritty-vt-disallow-clearing-scrollback-no-prompt
    (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 20 10 '(:allow-clearing-scrollback nil))))
    (mistty-alacritty-vt-enable-scrollback vterm)

    ;; fill the screen and scrollback
    (mistty-alacritty-vt-process-bytes vterm "\r0" #'ignore)
    (dotimes (i 20)
      (mistty-alacritty-vt-process-bytes vterm (format "\r\n%d" (1+ i)) #'ignore))

    (should (equal 11 (mistty-alacritty-vt-scrollback-line-count vterm)))

    ;; without any prompt, clear scrollback clears from scrolline 0
    (should (equal nil (mistty-alacritty-vt-process-bytes vterm "\e[3J" #'ignore)))
    (should (equal 0 (mistty-alacritty-vt-scrollback-line-count vterm)))
    (should (equal '((clear-scrollback . 0))
                   (mistty-alacritty-vt-collect-changes vterm)))))

(mistty-deftest mistty-alacritty-vt-disallow-clearing-scrollback-active-prompt
    (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 20 10 '(:allow-clearing-scrollback nil))))
    (mistty-alacritty-vt-enable-scrollback vterm)

    ;; 3 lines before active prompt at scrolline 3
    (mistty-alacritty-vt-process-bytes vterm "0\r\n1\r\n2\r\n\e]133;A\a$ \e]133;B\a" #'ignore)
    (dotimes (i 15)
      (mistty-alacritty-vt-process-bytes vterm (format "\r\n%d" i) #'ignore))
    (mistty-alacritty-vt-collect-changes vterm)

    (should (equal 9 (mistty-alacritty-vt-scrollback-line-count vterm)))
    (mistty-alacritty-vt-process-bytes vterm "\e[3J" #'ignore)
    (should (equal 3 (mistty-alacritty-vt-scrollback-line-count vterm)))
    (should (equal '((clear-scrollback . 3))
                   (mistty-alacritty-vt-collect-changes vterm)))))

(mistty-deftest mistty-alacritty-vt-disallow-clearing-scrollback-ended-prompt
    (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 20 10 '(:allow-clearing-scrollback nil))))
    (mistty-alacritty-vt-enable-scrollback vterm)

    ;; 2 lines before prompt, prompt at scrolline 2, ended at scrolline 3
    (mistty-alacritty-vt-process-bytes vterm "0\r\n1\r\n\e]133;A\a$ \e]133;B\acmd\r\n\e]133;C\a" #'ignore)
    (dotimes (i 15)
      (mistty-alacritty-vt-process-bytes vterm (format "out %d\r\n" i) #'ignore))
    (mistty-alacritty-vt-collect-changes vterm)

    (should (equal 9 (mistty-alacritty-vt-scrollback-line-count vterm)))
    (mistty-alacritty-vt-process-bytes vterm "\e[3J" #'ignore)
    (should (equal 3 (mistty-alacritty-vt-scrollback-line-count vterm)))
    (should (equal '((clear-scrollback . 3))
                   (mistty-alacritty-vt-collect-changes vterm)))))

(mistty-deftest mistty-alacritty-vt-allow-clearing-scrollback
    (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 20 10 '(:allow-clearing-scrollback t))))
    (mistty-alacritty-vt-enable-scrollback vterm)

    ;; fill the screen and scrollback (including a prompt)
    (mistty-alacritty-vt-process-bytes vterm "\r0\r\n\e]133;A\a$ \e]133;B\acmd\r\n\e]133;C\a" #'ignore)
    (dotimes (i 19)
      (mistty-alacritty-vt-process-bytes vterm (format "%d\r\n" (+ i 2)) #'ignore))
    (mistty-alacritty-vt-collect-changes vterm)

    (should (equal 12 (mistty-alacritty-vt-scrollback-line-count vterm)))

    ;; clear scrollback clears everything from 0 because option is set
    (mistty-alacritty-vt-process-bytes vterm "\e[3J" #'ignore)
    (should (equal 0 (mistty-alacritty-vt-scrollback-line-count vterm)))
    (should (equal '((clear-scrollback . 0))
                   (mistty-alacritty-vt-collect-changes vterm)))

    (ert-with-test-buffer ()
      (let ((cursor (make-marker)))
        (mistty-alacritty-vt-render vterm cursor 0)
        (should
         (equal "12\n13\n14\n15\n16\n17\n18\n19\n20\n\n"
                (mistty-test-content :trim nil)))))))

(mistty-deftest mistty-alacritty-vt-mode-alist
    (:features mistty-alacritty-vt :shell none)
    (let ((vterm (mistty-alacritty-vt-make-vterm 20 10 nil)))
      (should (equal '((cursor . t)) (mistty-alacritty-vt-mode-alist vterm)))

      (mistty-alacritty-vt-process-bytes vterm "\e[?2004h" #'ignore) ; bracketed paste
      (mistty-alacritty-vt-process-bytes vterm "\e[?1049h" #'ignore) ; fullscreen
      (mistty-alacritty-vt-process-bytes vterm "\e[?1000h" #'ignore) ; mouse click
      (mistty-alacritty-vt-process-bytes vterm "\e[?25l" #'ignore)   ; hide cursor
      (mistty-alacritty-vt-process-bytes vterm "\e[?1004h" #'ignore) ; report focus

      (let ((mode-alist (mistty-alacritty-vt-mode-alist vterm)))
        (should (alist-get 'bracketed-paste mode-alist))
        (should (alist-get 'fullscreen mode-alist))
        (should (equal 'click (alist-get 'mouse mode-alist)))
        (should-not (alist-get 'cursor mode-alist))
        (should (alist-get 'report-focus mode-alist)))))

(mistty-deftest mistty-alacritty-vt-screen-is-empty
    (:features mistty-alacritty-vt :shell none)
  (let ((vterm (mistty-alacritty-vt-make-vterm 20 4 nil)))
    (mistty-alacritty-vt-enable-scrollback vterm)

    ;; Initial screen is empty
    (should (mistty-alacritty-vt-screen-is-empty vterm))

    ;; Whitespace and tabs are ignored
    (mistty-alacritty-vt-process-bytes vterm "   \t\r\n  \t \r\n" #'ignore)
    (should (mistty-alacritty-vt-screen-is-empty vterm))

    ;; Non-whitespace makes screen non-empty
    (mistty-alacritty-vt-process-bytes vterm "hello" #'ignore)
    (should-not (mistty-alacritty-vt-screen-is-empty vterm))

    ;; Clearing the screen makes it empty again
    (mistty-alacritty-vt-process-bytes vterm "\e[2J" #'ignore)
    (should (mistty-alacritty-vt-screen-is-empty vterm))

    ;; Scrollback is ignored when checking if screen is empty
    (mistty-alacritty-vt-process-bytes vterm "\e[H0\r\n1\r\n2\r\n3" #'ignore)
    (should-not (mistty-alacritty-vt-screen-is-empty vterm))
    (mistty-alacritty-vt-process-bytes vterm "\r\n\r\n\r\n\r\n" #'ignore)
    (should (> (mistty-alacritty-vt-scrollback-line-count vterm) 0))
    (should (mistty-alacritty-vt-screen-is-empty vterm))

    ;; Alt screen is checked independently of main screen
    (mistty-alacritty-vt-process-bytes vterm "main" #'ignore)
    (should-not (mistty-alacritty-vt-screen-is-empty vterm))
    (mistty-alacritty-vt-process-bytes vterm "\e[?1049h" #'ignore)
    (should (mistty-alacritty-vt-screen-is-empty vterm))
    (mistty-alacritty-vt-process-bytes vterm "alt" #'ignore)
    (should-not (mistty-alacritty-vt-screen-is-empty vterm))
    (mistty-alacritty-vt-process-bytes vterm "\e[?1049l" #'ignore)
    (should-not (mistty-alacritty-vt-screen-is-empty vterm))))
