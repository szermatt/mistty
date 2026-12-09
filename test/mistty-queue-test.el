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
(require 'cl-lib)

(require 'mistty-queue)
(require 'test/mistty-testing)

(ert-deftest mistty-queue-simple-interaction ()
  (let* ((has-run nil)
         returned-interact)
    (setq returned-interact
          (mistty--interact sample (interact)
            (should (eq returned-interact interact))
            (setq has-run t)
            (mistty--interact-done)))
    (should (mistty--interact-p returned-interact))
    (should (eq 'sample (mistty--interact-type returned-interact)))
    (should (eq 'done (mistty--interact-next returned-interact)))
    (should has-run)))

(ert-deftest mistty-queue-multi-step-interaction ()
  (let* ((seen nil)
         (interact (mistty--make-interact 'multi-step)))
    (cl-labels
        ((start (val)
           (push `(start ,val) seen)
           (throw 'mistty--interact-return #'step1))
         (step1 (val)
           (push `(step1 ,val) seen)
           (throw 'mistty--interact-return #'step2))
         (step2 (val)
           (push `(step2 ,val) seen)
           (throw 'mistty--interact-return 'done)))
      (setf (mistty--interact-cb interact) #'start))

    ;; First call to interact sets the value nil and calls start
    (let ((cb (mistty--interact-next interact nil)))
      (should (functionp cb))
      (setf (mistty--interact-cb interact) cb))
    (should (equal '((start nil)) (reverse seen)))

    ;; Second call to interact reports intermediate results to
    ;; step1, which returns step2.
    (let ((cb (mistty--interact-next interact 'intermediate)))
      (should (functionp cb))
      (setf (mistty--interact-cb interact) cb))
    (should (equal '((start nil) (step1 intermediate)) (reverse seen)))

    ;; Third call to interact reports stable results, and ends the
    ;; interaction.
    (should (eq 'done (mistty--interact-next interact 'stable)))
    (should (equal '((start nil) (step1 intermediate) (step2 stable))
                   (reverse seen)))))

(ert-deftest mistty-queue-close-interact ()
  ;; Cleanup is called when the interact is closed.
  (let* ((cleanup-count 0)
         (interact (mistty--make-interact 'close-interact)))
    (setf (mistty--interact-cb interact)
           (lambda (_)
             (mistty--interact-done)))
    (setf (mistty--interact-cleanup interact)
          (lambda ()
            (cl-incf cleanup-count)))
    (mistty--interact-close interact)
    (should (= 1 cleanup-count))

    ;; no-op.
    (mistty--interact-close interact)
    (should (= 1 cleanup-count))

    ;; once closed, an interact cannot be called anymore
    (should-error (mistty--interact-next interact) :type 'error)))

(ert-deftest mistty-queue-interact-callback-must-throw ()
  ;; Interact callbacks must end with a throw
  ;; 'mistty--interact-return, usually hidden inside
  ;; (mistty--interact-done) otherwise it's too likely that the
  ;; callback end was unintended.
  (let ((interact (mistty--interact bad-return (i)
                    'not-thrown)))
    (should-error (mistty--interact-next interact) :type 'error)))

(ert-deftest mistty-queue-interact-tracks-buffer ()
  ;; An interaction has its own current buffer, independent from the
  ;; buffer from which mistty--interact-next is called.
  (ert-with-test-buffer (:name "starting-buf")
    (let ((starting-buf (current-buffer)))
      (ert-with-test-buffer (:name "buf-switched-to")
        (let ((buf-switched-to (current-buffer)))
            (let* ((seen nil)
                   (interact (with-current-buffer starting-buf
                               (mistty--make-interact 'tracks-buffer))))
              (cl-labels
                  ((start (_)
                     ;; current buffer must be the buffer current when
                     ;; the interact was created, not the buffer
                     ;; current when it was called.
                     (push `(start ,(current-buffer)) seen)
                     (throw 'mistty--interact-return #'step1))
                   (step1 (_)
                     (push `(step1 ,(current-buffer)) seen)

                     ;; Changing the buffer inside the interaction
                     ;; means that the next callbacks will have this
                     ;; new buffer set.
                     (set-buffer buf-switched-to)
                     (throw 'mistty--interact-return #'step2))
                   (step2 (_)
                     (push `(step2 ,(current-buffer)) seen)
                     (throw 'mistty--interact-return 'done))
                   (cleanup ()
                     ;; Cleanup is always called from the buffer
                     ;; current when the interact was called.
                     (push `(cleanup ,(current-buffer)) seen)))
                (setf (mistty--interact-cb interact) #'start)
                (setf (mistty--interact-cleanup interact) #'cleanup))

              (ert-with-test-buffer (:name "calling-buf")
                (let ((calling-buf (current-buffer)))
                  (cl-block 'loop
                    (while-let ((ret (mistty--interact-next interact nil)))
                      ;; buffer remains calling-buf outside of the interaction
                      (should (eq calling-buf (current-buffer)))

                      (when (eq ret 'done)
                        (cl-return-from 'loop))
                      (should (functionp ret))
                      (setf (mistty--interact-cb interact) ret)))
                  (mistty--interact-close interact)))

              (should (equal `((start ,starting-buf)
                               (step1 ,starting-buf)
                               (step2 ,buf-switched-to)
                               (cleanup ,starting-buf))
                             (nreverse seen)))))))))

(ert-deftest mistty-queue-callable-interact ()
  ;; Interact may define a function for mistty--call-interact.
  (let ((interact (mistty--make-interact 'maybe-callable)))
    (setf (mistty--interact-cb interact)
          (lambda (_)
            (mistty--interact-done)))
    (should-not (mistty--interact-callable-p interact))
    (should-error
     (mistty--call-interact interact 'maybe-callable 1 2)
     :type 'error)

    (setf (mistty--interact-call interact)
          (lambda (a b) (+ a b)))
    (should (mistty--interact-callable-p interact))
    (should (= 3 (mistty--call-interact interact 'maybe-callable 1 2)))

    ;; The type must match
    (should-error
     (mistty--call-interact interact 'other-type 1 2)
     :type 'error)))

(ert-deftest mistty-queue-wait-for-output-bad-argument ()
  (let ((interact (mistty--interact bad-then (i)
                    (mistty--interact-wait-for-output-then 'not-a-fn))))
    (should-error (mistty--interact-next interact) :type 'error)))

(ert-deftest mistty-queue-wait-for-output-without-predicate-expected ()
  (dolist (event '(intermediate stable)) ;; timeout tested separately
    (let* ((issues nil)
           (mistty--report-issue-function (lambda (issue)
                                            (push issue issues)))
           (called nil)
           (interact (mistty--interact wait-ok (i)
                       (mistty--interact-wait-for-output-then
                        (lambda ()
                          (setq called t)
                          (mistty--interact-done))))))
      (setf (mistty--interact-cb interact) (mistty--interact-next interact))
      (should (eq 'done (mistty--interact-next interact event)))
      (should called)
      (should (null issues)))))

(ert-deftest mistty-queue-wait-for-output-unexpected-states ()
  (let ((interact (mistty--interact bad-arg (i)
                    (mistty--interact-wait-for-output-then
                     #'mistty--interact-done
                     :pred (lambda () nil)))))
    (setf (mistty--interact-cb interact) (mistty--interact-next interact))
    (should-error (mistty--interact-next interact 'unexpected) :type 'error)))

(ert-deftest mistty-queue-wait-for-output-without-predicate-timeout ()
  (let* ((issues nil)
         (mistty--report-issue-function (lambda (issue)
                                          (push issue issues)))
         (called nil)
         (interact (mistty--interact wait-timeout (i)
                     (mistty--interact-wait-for-output-then
                      (lambda ()
                        (setq called 'then)
                        (mistty--interact-done))))))
    (setf (mistty--interact-cb interact) (mistty--interact-next interact))
    (should (eq 'done (mistty--interact-next interact 'timeout)))
    (should (eq 'then called))
    (should (equal '(hard-timeout) issues))))

(ert-deftest mistty-queue-wait-for-output-on-timeout ()
  (let* ((issues nil)
         (mistty--report-issue-function (lambda (issue) (push issue issues)))
         (called nil)
         (interact (mistty--interact wait-on-timeout (i)
                     (mistty--interact-wait-for-output-then
                      (lambda ()
                        (setq called 'then)
                        (mistty--interact-done))
                      :on-timeout
                      (lambda ()
                        (setq called 'timeout)
                        (mistty--interact-done))))))
    (setf (mistty--interact-cb interact) (mistty--interact-next interact))
    (should (eq 'done (mistty--interact-next interact 'timeout)))
    (should (eq 'timeout called))
    (should (equal '(hard-timeout) issues))))

(ert-deftest mistty-queue-wait-for-output-already-matching ()
  (dolist (case `((:pred ,(lambda () t) :event intermediate)
                  (:stable-pred ,(lambda () t) :event stable)
                  (:pred ,(lambda () t) :stable-pred ,(lambda () t) :event intermediate)
                  (:pred ,(lambda () nil) :stable-pred ,(lambda () t) :event stable)))
    (let* ((issues nil)
           (mistty--report-issue-function (lambda (issue) (push issue issues)))
           (interact (mistty--interact already (i)
                       (mistty--interact-wait-for-output-then
                        #'mistty--interact-done
                        ;; Predicates must not immediately match,
                        ;; otherwise why bother waiting? This is usually
                        ;; the sign that the predicate was not written
                        ;; properly.
                        :pred (plist-get case :pred)
                        :stable-pred (plist-get case :stable-pred)))))
      (setf (mistty--interact-cb interact) (mistty--interact-next interact))
      (should (equal '(already-matching) issues))
      (should (eq 'done (mistty--interact-next interact (plist-get case :event)))))))

(ert-deftest mistty-queue-wait-for-output-until-pred-matches ()
  (let* ((issues nil)
         (mistty--report-issue-function (lambda (issue) (push issue issues)))
         (mistty-max-try-count 2)
         (ready nil)
         (called nil)
         (interact (mistty--interact pred-ok (i)
                     (mistty--interact-wait-for-output-then
                      (lambda ()
                        (setq called 'then)
                        (mistty--interact-done))
                      :pred (lambda () ready)
                      :on-timeout (lambda ()
                                    (setq called 'timeout)
                                    (mistty--interact-done))))))
    ;; wait-for-output waits through 'intermediate and retries 'stable up to
    ;; mistty-max-try-count, then succeeds when pred becomes true.

    (setf (mistty--interact-cb interact) (mistty--interact-next interact))

    ;; Intermediate while pred is nil keeps waiting.
    (let ((cb (mistty--interact-next interact 'intermediate)))
      (should (functionp cb))
      (setf (mistty--interact-cb interact) cb))

    ;; First and second 'stable retries keep waiting.
    (dotimes (_ mistty-max-try-count)
      (let ((cb (mistty--interact-next interact 'stable)))
        (should (functionp cb))
        (setf (mistty--interact-cb interact) cb)))

    ;; Now pred becomes true before next check. This is a success.
    (setq ready t)
    (should (eq 'done (mistty--interact-next interact 'stable)))
    (should (eq 'then called))
    (should (null issues))))

 (ert-deftest mistty-queue-wait-for-output-soft-timeout ()
  ;; Exceeding mistty-max-try-count on 'stable reports 'soft-timeout.
  (let* ((issues nil)
         (mistty--report-issue-function (lambda (issue) (push issue issues)))
         (mistty-max-try-count 1)
         (called nil)
         (interact (mistty--interact soft-to (i)
                     (mistty--interact-wait-for-output-then
                      (lambda ()
                        (setq called 'then)
                        (mistty--interact-done))
                      :pred (lambda () nil)
                      :on-timeout (lambda ()
                                    (setq called 'timeout)
                                    (mistty--interact-done))))))
    (setf (mistty--interact-cb interact) (mistty--interact-next interact))

    ;; still waiting...
    (dotimes (_ mistty-max-try-count)
      (let ((cb (mistty--interact-next interact 'stable)))
        (should (functionp cb))
        (setf (mistty--interact-cb interact) cb)))

    ;; soft-timeout.
    (should (eq 'done (mistty--interact-next interact 'stable)))
    (should (eq 'timeout called))
    (should (equal '(soft-timeout) issues))))

(ert-deftest mistty-queue-wait-for-output-stable-pred ()
  (let* ((issues nil)
         (mistty--report-issue-function (lambda (issue) (push issue issues)))
         (mistty-max-try-count 1)
         (ready nil)
         (stable-pred-calls 0)
         (called nil)
         (interact (mistty--interact stable-only (i)
                     (mistty--interact-wait-for-output-then
                      (lambda ()
                        (setq called 'then)
                        (mistty--interact-done))
                      :stable-pred (lambda ()
                                     (cl-incf stable-pred-calls)
                                     ready)
                      :on-timeout (lambda ()
                                    (setq called 'timeout)
                                    (mistty--interact-done))))))
    (setf (mistty--interact-cb interact) (mistty--interact-next interact))
    ;; Called once for the already-matching check.
    (should (= 1 stable-pred-calls))
    (should (null issues))

    ;; Intermediate output never invokes stable-pred and keeps waiting,
    ;; even if ready is true.
    (setq ready t)
    (let ((cb (mistty--interact-next interact 'intermediate)))
      (should (functionp cb))
      (setf (mistty--interact-cb interact) cb))
    (should (= 1 stable-pred-calls))

    ;; Stable output invokes stable-pred; when nil it retries.
    (setq ready nil)
    (let ((cb (mistty--interact-next interact 'stable)))
      (should (functionp cb))
      (setf (mistty--interact-cb interact) cb))
    (should (= 2 stable-pred-calls))

    ;; Once ready on stable, calls then without reporting any issues.
    (setq ready t)
    (should (eq 'done (mistty--interact-next interact 'stable)))
    (should (= 3 stable-pred-calls))
    (should (eq 'then called))
    (should (null issues))))

(ert-deftest mistty-queue-wait-for-output-pred-and-stable-pred ()
  (let* ((issues nil)
         (mistty--report-issue-function (lambda (issue) (push issue issues)))
         (pred-ready nil)
         (stable-ready nil)
         (pred-calls 0)
         (stable-calls 0)
         (called nil)
         (interact (mistty--interact both-intermediate (i)
                     (mistty--interact-wait-for-output-then
                      (lambda ()
                        (setq called 'then)
                        (mistty--interact-done))
                      :pred (lambda ()
                              (cl-incf pred-calls)
                              pred-ready)
                      :stable-pred (lambda ()
                                     (cl-incf stable-calls)
                                     stable-ready)
                      :on-timeout (lambda ()
                                    (setq called 'timeout)
                                    (mistty--interact-done))))))
    (setf (mistty--interact-cb interact) (mistty--interact-next interact))
    ;; Both predicates checked once for already-matching.
    (should (= 1 pred-calls))
    (should (= 1 stable-calls))
    (should (null issues))

    ;; Intermediate checks only pred, not stable-pred.
    (setq stable-ready t)
    (let ((cb (mistty--interact-next interact 'intermediate)))
      (should (functionp cb))
      (setf (mistty--interact-cb interact) cb))
    (should (= 2 pred-calls))
    (should (= 1 stable-calls))

    ;; When pred matches on intermediate, succeeds immediately.
    (setq pred-ready t
          stable-ready nil)
    (should (eq 'done (mistty--interact-next interact 'intermediate)))
    (should (= 3 pred-calls))
    (should (= 1 stable-calls))
    (should (eq 'then called))
    (should (null issues))))

(ert-deftest mistty-queue-dequeue-run-order ()
  (mistty-with-test-process (proc)
    (let ((queue (mistty--make-queue proc))
          (events nil))
      (unwind-protect
          (let ((i1 (mistty--interact first (i)
                      (push 'first-start events)
                      (mistty--interact-wait-for-output-then
                       (lambda ()
                         (push 'first-done events)
                         (mistty--interact-done)))))
                (i2 (mistty--interact second (i)
                      (push 'second events)
                      (mistty--interact-done)))
                (i3 (mistty--interact third (i)
                      (push 'third events)
                      (mistty--interact-done)))
                (i-prepended (mistty--interact prepended (i)
                               (push 'prepended events)
                               (mistty--interact-done))))
            ;; Start i1
            (mistty--enqueue queue i1)
            (should-not (mistty--queue-empty-p queue))
            (should (eq 'first (mistty--queue-interact-type queue)))
            (should (eq i1 (mistty--queue-last-interact queue)))

            ;; While i1 is running, add more interacts
            (mistty--enqueue queue i2)
            (should (eq i2 (mistty--queue-last-interact queue)))

            (mistty--enqueue queue i3)
            (should (eq i3 (mistty--queue-last-interact queue)))

            (mistty--enqueue queue i-prepended 'prepend)
            (should (eq i3 (mistty--queue-last-interact queue)))

            ;; Finish i1, next interacts run in order.
            (mistty--dequeue queue 'intermediate)
            (should (mistty--queue-empty-p queue))
            (should (equal '(first-start first-done prepended second third)
                           (nreverse events))))
        (mistty--cancel-queue queue)))))

(ert-deftest mistty-queue-prepend-from-within-interact ()
  (mistty-with-test-process (proc)
    (let ((queue (mistty--make-queue proc))
          (events nil))
      (unwind-protect
          (progn
            (mistty--enqueue
             queue
             (mistty--interact outer (i)
               (push 'outer events)
               (mistty--enqueue
                queue
                (mistty--interact injected (i)
                  (push 'injected events)
                  (mistty--interact-done))
                'prepend)
               (mistty--interact-done)))
            (mistty--enqueue
             queue
             (mistty--interact trailing (i)
               (push 'trailing events)
               (mistty--interact-done)))

            (mistty--dequeue queue nil)

            (should (mistty--queue-empty-p queue))
            (should (equal '(outer injected trailing)
                           (nreverse events))))
        (mistty--cancel-queue queue)))))

(ert-deftest mistty-queue-issue-57 ()
  (mistty-with-test-process (proc)
    (let ((queue (mistty--make-queue proc))
          (sent nil)
          (reentered nil))
      (unwind-protect
          (cl-letf (((symbol-function 'process-send-string)
                     (lambda (_p str)
                       (push str sent)
                       ;; Simulate re-entrant filter firing during process-send-string
                       ;; (see issue #57).
                       (when (equal str "b")
                         (setq reentered t)
                         (mistty--dequeue queue 'intermediate)))))
            (mistty--enqueue
             queue
             (mistty--interact first (i)
               (mistty--interact-send i "a")
               (mistty--interact-send i "b")
               (mistty--interact-wait-for-output-then
                (lambda ()
                  (mistty--interact-send i "c")
                  (mistty--interact-done)))))
            (should reentered)
            (should (mistty--queue-empty-p queue))
            (should (equal '("a" "b" "c") (nreverse sent))))
        (mistty--cancel-queue queue)))))

(ert-deftest mistty-queue-enqueue-str ()
  (mistty-with-test-process (proc)
    (let ((queue (mistty--make-queue proc))
          (sent nil))
      (unwind-protect
          (cl-letf (((symbol-function 'process-send-string)
                     (lambda (_p str) (push str sent))))
            ;; does nothing
            (mistty--enqueue-str queue nil)
            (mistty--enqueue-str queue "")
            (should (mistty--queue-empty-p queue))
            (should (null sent))

            ;; finish immediately
            (mistty--enqueue-str queue "ff" 'fire-and-forget)
            (should (mistty--queue-empty-p queue))
            (should (equal '("ff") sent))

            ;; wait for some output ('intermediate)
            (mistty--enqueue-str queue "wait")
            (should-not (mistty--queue-empty-p queue))
            (should (eq 'send-str (mistty--queue-interact-type queue)))
            (should (equal '("wait" "ff") sent))
            (mistty--dequeue queue 'intermediate)
            (should (mistty--queue-empty-p queue)))
        (mistty--cancel-queue queue)))))

(ert-deftest mistty-queue-send-string ()
  (mistty-with-test-process (proc)
    (mistty--send-string proc "hello")
    (while (accept-process-output proc 0.1))
    (should (equal "hello" (mistty-test-proc-buffer-string proc)))))

(ert-deftest mistty-queue-send-string-ignore-dead-process ()
  (mistty-with-test-process (proc)
    (delete-process proc)
    (mistty--send-string proc "ignored")))

(ert-deftest mistty-queue-send-string-no-op ()
  (mistty-with-test-process (proc)
    ;; does nothing
    (mistty--send-string proc nil)
    (mistty--send-string proc "")

    ;; send hello
    (mistty--send-string proc "hello")
    (while (accept-process-output proc 0.1))
    (should (equal "hello" (mistty-test-proc-buffer-string proc)))
    ;; Dead process is ignored without error.
    (delete-process proc)
    (mistty--send-string proc "ignored")))

(ert-deftest mistty-queue-cancel-queue ()
  (mistty-with-test-process (proc)
    (let ((queue (mistty--make-queue proc))
          (first (mistty--make-interact 'first))
          (second (mistty--make-interact 'second))
          (cleaned nil))
      (unwind-protect
          (progn
            (setf (mistty--interact-cb first)
                  (lambda (_)
                    (mistty--interact-wait-for-output-then #'mistty--interact-done)))
            (setf (mistty--interact-cleanup first)
                  (lambda ()
                    (push 'first cleaned)))

            (setf (mistty--interact-cb second)
                  (lambda (_)
                    (mistty--interact-done)))
            (setf (mistty--interact-cleanup second)
                  (lambda ()
                    (push 'second cleaned)))

            (mistty--enqueue queue first)
            (mistty--enqueue queue second)
            (mistty--dequeue-with-timer queue 'stable)
            (should (timerp (mistty--queue-timer queue)))

            (mistty--cancel-queue queue)
            (should (mistty--queue-empty-p queue))
            (should (null (mistty--queue-more-interacts queue)))
            (should (null (mistty--queue-timer queue)))
            (should (null (mistty--queue-timeout queue)))
            (should (equal '(first second) (nreverse cleaned)))

            ;; Queue remains usable after cancellation.
            (let ((ran nil))
              (mistty--enqueue queue
                               (mistty--interact after (i)
                                 (setq ran t)
                                 (mistty--interact-done)))
              (should ran)
              (should (mistty--queue-empty-p queue))))
        (mistty--cancel-queue queue)))))

(ert-deftest mistty-queue-handles-error ()
  (mistty-with-test-process (proc)
    (let ((queue (mistty--make-queue proc))
          (debug-on-error nil)
          (sent nil)
          (cleaned nil)
          (next-ran nil))
      (unwind-protect
          (cl-letf (((symbol-function 'process-send-string)
                     (lambda (_p str) (push str sent))))
            ;; Error in initial step discards pending output from the failed
            ;; step, runs cleanup, and moves on to the next interact.
            (mistty--enqueue
             queue
             (mistty--interact failing (i)
               (setf (mistty--interact-cleanup i)
                     (lambda () (setq cleaned t)))
               (mistty--interact-send i "should-not-be-sent")
               (error "boom")))
            (should cleaned)
            (should (null sent))
            (should (mistty--queue-empty-p queue))

            ;; Error in continuation step runs cleanup and proceeds to queued interact.
            (setq cleaned nil)
            (mistty--enqueue
             queue
             (mistty--interact failing-later (i)
               (setf (mistty--interact-cleanup i)
                     (lambda () (setq cleaned t)))
               (mistty--interact-send i "ok")
               (mistty--interact-wait-for-output-then
                (lambda ()
                  (mistty--interact-send i "dropped")
                  (error "boom-later")))))
            (mistty--enqueue
             queue
             (mistty--interact after (i)
               (setq next-ran t)
               (mistty--interact-send i "after")
               (mistty--interact-done)))
            (mistty--dequeue queue 'intermediate)
            (should cleaned)
            (should next-ran)
            (should (mistty--queue-empty-p queue))
            (should (equal '("ok" "after") (nreverse sent))))
        (mistty--cancel-queue queue)))))

(ert-deftest mistty-queue-stable-timer ()
  (mistty-with-test-process (proc)
    (let ((queue (mistty--make-queue proc))
          (mistty-stable-delay-s 60.0) ;; triggered manually
          (mistty-timeout-s 120.0) ;; not triggered
          (received nil))
      (unwind-protect
          (progn
            ;; Empty queue does not schedule a timer.
            (mistty--dequeue-with-timer queue 'stable)
            (should (null (mistty--queue-timer queue)))

            (mistty--enqueue
             queue
             (mistty--interact waiter (i)
               (throw 'mistty--interact-return
                      (lambda (val)
                        (push val received)
                        (mistty--interact-done)))))
            (should (timerp (mistty--queue-timeout queue)))

            ;; Scheduling timer cancels timeout and sets timer.
            (mistty--dequeue-with-timer queue 'stable)
            (should (null (mistty--queue-timeout queue)))
            (let ((first-timer (mistty--queue-timer queue)))
              (should (timerp first-timer))
              ;; Calling again replaces the timer.
              (mistty--dequeue-with-timer queue 'stable)
              (should (timerp (mistty--queue-timer queue)))
              (should-not (eq first-timer (mistty--queue-timer queue))))

            ;; The timer fires, so the content of the queue is processed.
            (timer-event-handler (mistty--queue-timer queue))
            (should (mistty--queue-empty-p queue))
            (should (null (mistty--queue-timer queue)))
            (should (equal '(stable) received)))
        (mistty--cancel-queue queue)))))

(ert-deftest mistty-queue-timeout-timer ()
  (mistty-with-test-process (proc)
    (let ((queue (mistty--make-queue proc))
          (mistty-timeout-s 60.0) ;; triggered manually
          (received nil))
      (unwind-protect
          (progn
            (mistty--enqueue
             queue
             (mistty--interact waiter (i)
               (throw 'mistty--interact-return
                      (lambda (val)
                        (push val received)
                        (mistty--interact-done)))))
            (should (timerp (mistty--queue-timeout queue)))

            ;; timer fires
            (timer-event-handler (mistty--queue-timeout queue))
            (should (mistty--queue-empty-p queue))
            (should (equal '(timeout) received)))
        (mistty--cancel-queue queue)))))

(ert-deftest mistty-queue-timer-called-on-a-dead-buffer ()
  (mistty-with-test-process (proc)
    (let ((queue (mistty--make-queue proc))
          (called nil)
          (dead-buf (generate-new-buffer
                     " *dead-queue-test*" 'inhibit-buffer-hooks)))
      (unwind-protect
          (progn
            (mistty--enqueue
             queue
             (mistty--interact waiter (i)
               (throw 'mistty--interact-return
                      (lambda (_val)
                        (setq called t)
                        (mistty--interact-done)))))
            (kill-buffer dead-buf)

            ;; This is a safe no-op
            (mistty--timeout-handler dead-buf queue)
            (mistty--queue-timer-handler dead-buf queue 'stable)
            (should-not called)
            (should-not (mistty--queue-empty-p queue)))
        (mistty--cancel-queue queue)))))

(ert-deftest mistty-queue-interact-type ()
  ;; mistty--queue-interact-type returns the type of the currently running
  ;; interact. When the queue is empty or *while cleaning up an
  ;; interact*, it returns nil.
  (mistty-with-test-process (proc)
    (let ((queue (mistty--make-queue proc)))
      (unwind-protect
          (let ((queries nil)
                (interact1 (mistty--make-interact 'interact1))
                (interact2 (mistty--make-interact 'interact2)))

            (setf (mistty--interact-cb interact1)
                  (lambda (_)
                    (push `(interact1 ,(mistty--queue-interact-type queue)) queries)
                    (mistty--interact-wait-for-output-then
                     (lambda ()
                       (push `(interact1-followup ,(mistty--queue-interact-type queue)) queries)
                       (mistty--interact-done)))))
            (setf (mistty--interact-cleanup interact1)
                  (lambda ()
                    (push `(interact1-cleanup ,(mistty--queue-interact-type queue)) queries)))

            (setf (mistty--interact-cb interact2)
                  (lambda (_)
                    (push `(interact2 ,(mistty--queue-interact-type queue)) queries)
                    (mistty--interact-wait-for-output-then #'mistty--interact-done)))
            (setf (mistty--interact-cleanup interact2)
                  (lambda ()
                    (push `(interact2-cleanup ,(mistty--queue-interact-type queue)) queries)))

            (should (equal nil (mistty--queue-interact-type queue)))

            ;; interact1 starts and waits for output; interact2 is queued behind it.
            (mistty--enqueue queue interact1)
            (mistty--enqueue queue interact2)
            (should (equal 'interact1 (mistty--queue-interact-type queue)))

            ;; interact1 runs to completion, is cleaned up, then interact2 starts.
            (mistty--dequeue queue 'stable)

            (should (equal '((interact1 interact1)
                             (interact1-followup interact1)
                             (interact1-cleanup nil)
                             (interact2 interact2))
                           (nreverse queries)))
            (setq queries nil)
            (should (equal 'interact2 (mistty--queue-interact-type queue)))

            ;; interact2 is cleaned up as the queue is cancelled.
            (mistty--cancel-queue queue)
            (should (equal nil (mistty--queue-interact-type queue)))

            (should (equal '((interact2-cleanup nil))
                           (nreverse queries))))

        ;; teardown
        (mistty--cancel-queue queue)))))

(mistty-deftest mistty-error-in-interaction (:type all)
  (let ((debug-on-error nil))
    (mistty--enqueue
     mistty--queue
     (mistty--interact test (interact)
       (mistty-log "foo-f")
       (mistty--interact-send interact "foo")
       (mistty--interact-wait-for-output-then
        (lambda ()
          (mistty-log "error-f")
          (error "fake")))))
    ;; mistty-queue.el should discard the failed interaction and move
    ;; on to the next one.
    (mistty--enqueue-str mistty--queue "bar")
    (mistty-wait-for-output :str "foobar" :start (point-min))))

(mistty-deftest mistty-test-stuck-interaction (:type all)
  (mistty--enqueue mistty--queue (mistty--stuck-interaction "ok."))
  (mistty--enqueue-str mistty--queue "done")
  (should (not (mistty--queue-empty-p mistty--queue)))
  (mistty--send-string mistty-proc "ok.")
  (mistty-wait-for-output :str "ok.done" :start (point-min))
  (should (mistty--queue-empty-p mistty--queue)))
