;;;; herdr.lisp --- tell herdr what this shell is doing. Evolved package.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; herdr (a terminal workspace manager for coding agents) lists the agents
;;;; running in its panes and shows each one's state. It detects a few agents
;;;; natively; any other agent reports itself through its CLI, which every
;;;; process inside a herdr pane finds in the environment:
;;;;   HERDR_ENV=1  HERDR_PANE_ID  HERDR_BIN_PATH
;;;; This is that report, from the shell -- the process that owns the pane and
;;;; the only one that knows its operator's turn is in flight: the gateway
;;;; image has no terminal and, with several shells attached, no one pane.
;;;;
;;;; Three words: `working' while this shell's turn runs, `idle' otherwise
;;;; (from the moment the shell is up), and a release when it quits. Only a
;;;; change is sent, each as one detached `herdr pane report-agent' that is
;;;; never waited on, never handed stdio and never able to fail the shell: outside
;;;; herdr the report does nothing at all. Reports carry a rising millisecond
;;;; sequence, so herdr drops one that lands behind a newer.

(in-package #:nodecode.evolved)

;; A startup parameter: a dump that folded a turn would carry its state, and
;; the first report of every launch would read as a repeat.
(nlk::define-startup-parameter *herdr-state* nil
  "The last state reported for this shell -- :WORKING, :IDLE or :RELEASED --
or NIL before the first: what makes a repeat free.")

(defvar *herdr-sequence* 0
  "The sequence number of the last report: every one is higher.")

(defun herdr-pane ()
  "=> (values BIN PANE) when this process runs inside a herdr pane, else NIL."
  (let ((bin (uiop:getenv "HERDR_BIN_PATH"))
        (pane (uiop:getenv "HERDR_PANE_ID")))
    (when (and (equal "1" (uiop:getenv "HERDR_ENV"))
               (plusp (length bin)) (plusp (length pane)))
      (values bin pane))))

(defun herdr-sequence ()
  "The next report's sequence number: the clock in milliseconds, or one past
the last when the clock has not moved."
  (nth-value 0 (setf *herdr-sequence*
                     (max (1+ *herdr-sequence*)
                          (multiple-value-bind (seconds microseconds) (sb-ext:get-time-of-day)
                            (+ (* seconds 1000) (floor microseconds 1000)))))))

(defun herdr-launch (argv)
  "Spawn ARGV with no stdio and never wait on it: a thread of its own reaps it."
  ;; The one process spawn here, so a test stubs this name.
  (nlk:bind (((pid _ _ process)
              (nlk:spawn-program argv :output nil :error-output nil)))
    (nlk:spawn "herdr-reap" (nlk:wait-for-child pid process))))

(defun herdr-report (state)
  "Tell herdr this shell is now STATE (:WORKING, :IDLE or :RELEASED) when it
differs from the last report and the shell runs in a herdr pane."
  ;; => T when a report went out. A herdr that is gone, or a spawn that fails,
  ;; is the report's loss, never the shell's.
  (nlk:bind (((bin pane) (herdr-pane)))
    (when (and bin (not (eq state *herdr-state*)))
      (setf *herdr-state* state)
      (nlk:with-handlers ((error () nil))
        (herdr-launch
         (append (list bin "pane" (if (eq state :released) "release-agent" "report-agent")
                       pane "--source" "nodecode" "--agent" "nodecode")
                 (unless (eq state :released)
                   (list "--state" (string-downcase (symbol-name state))))
                 (list "--seq" (princ-to-string (herdr-sequence)))))
        t))))
