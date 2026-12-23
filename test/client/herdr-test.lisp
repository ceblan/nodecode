;;;; herdr-test.lisp --- what the shell tells herdr.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; What is proved here: nothing is sent outside a herdr pane, a state is
;;;; sent once however often it is restated, the argv names the pane and the
;;;; state, a quit releases instead of reporting, and the sequence only rises.

(in-package #:nodecode.test)

(defvar *herdr-launches* (sb-concurrency:make-queue)
  "Argv lists the stubbed NLE::HERDR-LAUNCH received, oldest first.")

(defun herdr-launches ()
  (sb-concurrency:list-queue-contents *herdr-launches*))

(defmacro with-herdr ((&key (pane "w1:p1")) &body body)
  "Run BODY as a shell in herdr pane PANE (NIL: outside herdr) with
NLE::HERDR-LAUNCH recording its argv instead of spawning."
  `(with-saved-globals ((nle::*herdr-state* nil)
                        (nle::*herdr-sequence* 0)
                        (*herdr-launches* (sb-concurrency:make-queue)))
     (with-stubbed-fdefinitions ((nle::herdr-pane ()
                                   (and ,pane (values "/bin/herdr" ,pane)))
                                 (nle::herdr-launch (argv)
                                   (sb-concurrency:enqueue argv *herdr-launches*)
                                   nil))
       ,@body)))

(deftest herdr-is-silent-outside-herdr ()
  (with-herdr (:pane nil)
    (is (null (nle::herdr-report :idle)))
    (is (null (nle::herdr-report :working)))
    (is (null (herdr-launches)))))

(deftest herdr-reports-a-change-once ()
  (with-herdr ()
    (is (nle::herdr-report :idle))
    (is (null (nle::herdr-report :idle)) "a repeat is free")
    (is (nle::herdr-report :working))
    (is (nle::herdr-report :idle))
    (is (equal '("idle" "working" "idle")
               (mapcar (lambda (argv) (nth (1+ (position "--state" argv :test #'equal)) argv))
                       (herdr-launches))))
    (is (equal '("/bin/herdr" "pane" "report-agent" "w1:p1" "--source" "nodecode"
                 "--agent" "nodecode" "--state" "idle")
               (butlast (first (herdr-launches)) 2)))))

(deftest herdr-quit-releases-the-pane ()
  (with-herdr ()
    (nle::herdr-report :working)
    (nle::herdr-report :released)
    (is (equal '("/bin/herdr" "pane" "release-agent" "w1:p1" "--source" "nodecode"
                 "--agent" "nodecode")
               (butlast (second (herdr-launches)) 2)))
    (is (null (member "--state" (second (herdr-launches)) :test #'equal)))))

(deftest herdr-state-does-not-outlive-its-process ()
  ;; The release build folds a turn before it dumps: a state left in the image
  ;; made every launch's first `idle' a repeat, never sent.
  (is (assoc 'nle::*herdr-state* nlk::*startup-parameters*) "an image start forgets it"))

(deftest herdr-sequence-only-rises ()
  (with-herdr ()
    (nle::herdr-report :idle)
    (nle::herdr-report :working)
    (nle::herdr-report :released)
    (let ((seqs (mapcar (lambda (argv) (parse-integer (car (last argv))))
                        (herdr-launches))))
      (is (apply #'< seqs) seqs))))
