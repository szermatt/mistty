;;; Tests mistty-queue.el -*- lexical-binding: t -*-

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

(require 'mistty-queue)
(require 'test/mistty-testing)

(mistty-deftest mistty-error-in-interaction ( :type all)
  (let ((debug-on-error nil))
    (mistty--enqueue
     mistty--queue
     (mistty--interact test (interact)
       (mistty-log "foo-f")
       (mistty--interact-send interact "foo")
       (mistty--interact-wait-for-output-then
        (lambda (val)
          (mistty-log "error-f %s" val)
          (error "fake")))))
    ;; mistty-queue.el should discard the failed interaction and move
    ;; on to the next one.
    (mistty--enqueue-str mistty--queue "bar")
    (mistty-wait-for-output :str "foobar" :start (point-min))))

(mistty-deftest mistty-test-stuck-interaction ( :type all)
  (mistty--enqueue mistty--queue (mistty--stuck-interaction "ok."))
  (mistty--enqueue-str mistty--queue "done")
  (should (not (mistty--queue-empty-p mistty--queue)))
  (mistty--send-string mistty-proc "ok.")
  (mistty-wait-for-output :str "ok.done" :start (point-min))
  (should (mistty--queue-empty-p mistty--queue)))
