;;; Tests mistty-prompt.el -*- lexical-binding: t -*-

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

(require 'mistty-prompt)
(require 'ert)
(require 'ert-x)

(ert-deftest mistty-prompt-contains-open-ended ()
  (let ((p (mistty--make-prompt :start 10)))
    (should (mistty--prompt-contains p 10))
    (should-not (mistty--prompt-contains p 9))
    (should-not (mistty--prompt-contains p 1))
    (should (mistty--prompt-contains p 11))
    (should (mistty--prompt-contains p 100))))

(ert-deftest mistty-prompt-contains-closed ()
  (let ((p (mistty--make-prompt :start 10 :end 12)))
    (should (mistty--prompt-contains p 10))
    (should (mistty--prompt-contains p 11))
    (should-not (mistty--prompt-contains p 9))
    (should-not (mistty--prompt-contains p 12))
    (should-not (mistty--prompt-contains p 1))
    (should-not (mistty--prompt-contains p 100))))

(ert-deftest mistty-prompt-overlaps ()
  (pcase-dolist (`(,start-a ,end-a ,start-b ,end-b ,overlaps)
                 '((10 12 9 11 t)
                   (10 12 9 nil t)
                   (10 nil 9 11 t)
                   (10 nil 9 10 nil)
                   (10 12 9 10 nil)
                   (10 12 8 9 nil)
                   (10 nil 8 9)))
    (should (equal
             overlaps
             (mistty--prompt-overlaps
              (mistty--make-prompt :start start-a :end end-a)
              (mistty--make-prompt :start start-b :end end-b))))
    (should (equal
             overlaps
             (mistty--prompt-overlaps
              (mistty--make-prompt :start start-b :end end-b)
              (mistty--make-prompt :start start-a :end end-a))))))

(defun mistty-test-make-prompt-cell (prompts)
  "Create a `mistty--prompt-cell' populated with PROMPTS.

PROMPTS is a list of (START END) pairs or nil, passed to
`mistty--set-prompt' in order (oldest to most recent)."
  (let ((cell (mistty--make-prompt-cell)))
    (dolist (spec prompts)
      (mistty--set-prompt
       cell
       (when spec
         (mistty--make-prompt :start (car spec) :end (cadr spec)))))
    cell))

(defun mistty-test-prompt-ranges (prompts)
  "Return a list of (START END) pairs for PROMPTS."
  (mapcar (lambda (p) (list (mistty--prompt-start p) (mistty--prompt-end p)))
          prompts))

(ert-deftest mistty-all-prompts-empty ()
  (should-not (mistty--all-prompts (mistty--make-prompt-cell))))

(ert-deftest mistty-all-prompts-ordered ()
  (let ((cell (mistty-test-make-prompt-cell
               '((0 1) (2 3) (4 5) (5 6) (7 nil)))))
    (should (equal '((0 1) (2 3) (4 5) (5 6) (7 nil))
                   (mistty-test-prompt-ranges (mistty--all-prompts cell)))))
  ;; Current prompt is nil, only archived prompts exist.
  (let ((cell (mistty-test-make-prompt-cell
               '((0 1) (2 3) (4 5) nil))))
    (should (equal '((0 1) (2 3) (4 5))
                   (mistty-test-prompt-ranges (mistty--all-prompts cell))))))

(ert-deftest mistty-all-prompts-overlapping ()
  ;; Exact same range: keeps the most recent one.
  (let* ((cell (mistty--make-prompt-cell))
         (p1 (mistty--make-prompt :start 5 :end 6 :text "old"))
         (p2 (mistty--make-prompt :start 5 :end 6 :text "new")))
    (mistty--set-prompt cell p1)
    (mistty--set-prompt cell p2)
    (should (equal (list p2) (mistty--all-prompts cell))))

  ;; Various overlap and out-of-order patterns.
  (pcase-dolist (`(,input ,expected)
                 '(;; Partial overlap from above
                   (((4 6) (5 7)) ((5 7)))
                   ;; Partial overlap from below
                   (((6 8) (5 7)) ((5 7)))
                   ;; Older prompt encloses newer
                   (((4 8) (5 7)) ((5 7)))
                   ;; Newer prompt encloses older
                   (((5 7) (4 8)) ((4 8)))
                   ;; Open-ended archived prompt overlapped by newer
                   (((5 nil) (10 11)) ((10 11)))
                   ;; Open-ended current prompt overlapping older
                   (((10 12) (10 nil)) ((10 nil)))
                   ;; Out-of-order older prompt below newer
                   (((15 16) (10 11)) ((10 11)))
                   ;; Skip middle overlapping prompt, keep earlier non-overlapping
                   (((0 1) (5 6) (8 11) (10 12)) ((0 1) (5 6) (10 12)))
                   ;; Skipped prompt overlaps an earlier prompt that doesn't overlap kept one
                   (((7 10) (8 11) (10 12)) ((7 10) (10 12)))
                   ;; Overlapping prompts in archive with nil current
                   (((2 3) (8 9) (8 10) (9 11) (10 12) nil)
                    ((2 3) (8 10) (10 12)))))
    (let ((cell (mistty-test-make-prompt-cell input)))
      (should (equal expected
                     (mistty-test-prompt-ranges (mistty--all-prompts cell)))))))
