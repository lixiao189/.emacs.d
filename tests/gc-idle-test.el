;;; gc-idle-test.el --- Adaptive idle garbage collection tests -*- lexical-binding: t; -*-

;; Focused tests for the adaptive idle garbage collection in `init-core.el'.
;; A collection cannot be interrupted once it starts, so its measured duration
;; is a sound lower bound for the pause it caused, and that measurement drives
;; the next idle delay.  The timer is re-armed from its own callback with
;; `timer-set-idle-time' plus `timer-activate-when-idle' because
;; `run-with-idle-timer' with REPEAT only fires once per idle period and
;; therefore cannot follow a delay that changes after every collection.
;;
;; Batch Emacs is never idle (`current-idle-time' returns nil and idle timers
;; never fire), so these tests call the callback directly and inspect the timer
;; object instead of waiting for it.
;;
;; Run standalone:
;;   emacs -Q --batch -l tests/gc-idle-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'package)

(defconst my/gc-idle-test-root
  (file-name-directory
   (directory-file-name (file-name-directory load-file-name))))

(setq package-user-dir (expand-file-name "elpa" my/gc-idle-test-root)
      package-quickstart nil)
(package-initialize)
(add-to-list 'load-path (expand-file-name "lisp" my/gc-idle-test-root))
(require 'use-package)
(setq use-package-always-defer t)
(require 'init-core)

(defmacro my/gc-idle-test--with-duration (seconds &rest body)
  "Run BODY with `my--gc-last-duration' bound to SECONDS."
  (declare (indent 1) (debug t))
  `(let ((my--gc-last-duration ,seconds)) ,@body))

(defmacro my/gc-idle-test--without-minibuffer (&rest body)
  "Run BODY with no active minibuffer session.
`active-minibuffer-window' is a function, not a variable."
  (declare (indent 0) (debug t))
  `(cl-letf (((symbol-function 'active-minibuffer-window) #'ignore)) ,@body))

(defun my/gc-idle-test--timer-delay (timer)
  "Return TIMER's idle delay in seconds as a float."
  (float-time (timer--time timer)))

(ert-deftest my/gc-idle-delay-follows-measured-duration ()
  "The idle delay is the factor times the last collection duration."
  (my/gc-idle-test--with-duration 0.2
    (should (= (my/gc-idle-delay) 20.0)))
  (my/gc-idle-test--with-duration 0.5
    (should (= (my/gc-idle-delay) 50.0))))

(ert-deftest my/gc-idle-delay-factor-is-inverse-cpu-budget ()
  "Outside the clamps, collection uses 1/factor of the idle CPU."
  (my/gc-idle-test--with-duration 0.3
    (should (= (/ my--gc-last-duration (my/gc-idle-delay))
               (/ 1.0 my/gc-idle-delay-factor)))))

(ert-deftest my/gc-idle-delay-is-clamped ()
  "Very short and very long collections stay inside the configured bounds."
  (my/gc-idle-test--with-duration 0.0
    (should (= (my/gc-idle-delay) my/gc-idle-delay-min)))
  (my/gc-idle-test--with-duration 1e-4
    (should (= (my/gc-idle-delay) my/gc-idle-delay-min)))
  (my/gc-idle-test--with-duration 60.0
    (should (= (my/gc-idle-delay) my/gc-idle-delay-max))))

(ert-deftest my/gc-idle-delay-customizable ()
  "Both the factor and the bounds are honoured."
  (let ((my/gc-idle-delay-factor 5)
        (my/gc-idle-delay-min 0.1)
        (my/gc-idle-delay-max 10.0))
    (my/gc-idle-test--with-duration 0.4
      (should (= (my/gc-idle-delay) 2.0)))
    ;; 5 x 4.0 = 20, clamped to `my/gc-idle-delay-max'.
    (my/gc-idle-test--with-duration 4.0
      (should (= (my/gc-idle-delay) 10.0)))))

(ert-deftest my/collect-garbage-records-duration ()
  "An idle collection updates the measurement used by `my/gc-idle-delay'."
  (let ((my--gc-last-duration nil))
    (my/gc-idle-test--without-minibuffer
      (my/collect-garbage))
    (should (numberp my--gc-last-duration))
    (should (>= my--gc-last-duration 0))))

(ert-deftest my/collect-garbage-skips-active-minibuffer ()
  "An active minibuffer session neither collects nor overwrites the timing."
  (let ((my--gc-last-duration 0.25)
        (collected nil))
    (cl-letf (((symbol-function 'active-minibuffer-window)
               (lambda () (selected-window)))
              ((symbol-function 'garbage-collect)
               (lambda (&rest _) (setq collected t))))
      (my/collect-garbage))
    (should-not collected)
    (should (= my--gc-last-duration 0.25))))

(ert-deftest my/schedule-gc-idle-timer-rearms-same-object ()
  "The callback keeps one timer object and applies the new delay to it.
`timer-event-handler' removes the timer from `timer-idle-list' before
calling the function, so the callback is tested the same way."
  (let ((my--gc-last-duration 0.1)
        (gc-cons-threshold most-positive-fixnum))
    (my/gc-idle-test--without-minibuffer
      (setq my--gc-idle-timer
            (run-with-idle-timer (my/gc-idle-delay) nil #'my/schedule-gc-idle-timer))
      (let ((timer my--gc-idle-timer))
        ;; Stub the collection itself: this test covers the re-arm, and the
        ;; callback overwrites the measurement with the real elapsed time.
        (cl-letf (((symbol-function 'my/collect-garbage)
                   (lambda () (setq my--gc-last-duration 0.4))))
          (cancel-timer timer)
          (my/schedule-gc-idle-timer))
        (should (eq my--gc-idle-timer timer))
        (should (= (my/gc-idle-test--timer-delay timer) 40.0))
        (should (memq timer timer-idle-list))
        ;; Armed but waiting for the next idle period: a re-arm from the
        ;; callback must not fire again inside the current one.
        (should (timer--triggered timer))
        (cancel-timer timer)))
    (setq my--gc-idle-timer nil)))

(ert-deftest my/schedule-gc-idle-timer-survives-missing-timer ()
  "The callback collects even when the timer object is gone."
  (let ((my--gc-idle-timer nil)
        (my--gc-last-duration 0.1)
        (collected nil))
    (my/gc-idle-test--without-minibuffer
      (cl-letf (((symbol-function 'garbage-collect)
                 (lambda (&rest _) (setq collected t))))
        (my/schedule-gc-idle-timer)))
    (should collected)))

(ert-deftest my/setup-startup-gc-arms-one-shot-idle-timer ()
  "Startup installs a single non-repeating idle timer."
  (let ((my--gc-idle-timer nil)
        (my/gc-idle-delay-factor 20))
    (unwind-protect
        (progn
          (my/setup-startup-gc)
          (should (timerp my--gc-idle-timer))
          ;; REPEAT nil: the callback re-arms it, so the timer must not be
          ;; marked repeating.
          (should-not (timer--repeat-delay my--gc-idle-timer))
          (should (memq my--gc-idle-timer timer-idle-list))
          (should (= gc-cons-threshold (* 96 1024 1024)))
          (should (= gc-cons-percentage 0.1))
          (should (memq #'my/schedule-gc-idle-timer
                        (mapcar (lambda (timer) (timer--function timer))
                                timer-idle-list))))
      (when (timerp my--gc-idle-timer)
        (cancel-timer my--gc-idle-timer))
      (setq my--gc-idle-timer nil)
      (remove-function after-focus-change-function #'my/collect-garbage-on-focus-loss)
      (remove-hook 'minibuffer-setup-hook #'my/raise-minibuffer-gc-threshold)
      (remove-hook 'minibuffer-exit-hook #'my/restore-minibuffer-gc-threshold))))

(ert-deftest my/gc-idle-timer-does-not-cons-per-command ()
  "Armed idle collection installs no `post-command-hook' entry.
The Garbage Collector Magic Hack rebuilds its timer from
`post-command-hook', which allocates on every keystroke.  Re-arming the
existing timer object avoids that."
  (let ((my--gc-idle-timer nil))
    (unwind-protect
        (progn
          (my/setup-startup-gc)
          (should-not (memq #'my/schedule-gc-idle-timer post-command-hook))
          (should-not (memq #'my/collect-garbage post-command-hook)))
      (when (timerp my--gc-idle-timer)
        (cancel-timer my--gc-idle-timer))
      (setq my--gc-idle-timer nil)
      (remove-function after-focus-change-function #'my/collect-garbage-on-focus-loss)
      (remove-hook 'minibuffer-setup-hook #'my/raise-minibuffer-gc-threshold)
      (remove-hook 'minibuffer-exit-hook #'my/restore-minibuffer-gc-threshold))))

(ert-deftest my/arm-gc-idle-timer-is-idempotent ()
  "Arming twice keeps the armed timer and does not signal."
  (let ((my--gc-idle-timer nil))
    (unwind-protect
        (let ((first (my/arm-gc-idle-timer)))
          (should (timerp first))
          (should (eq (my/arm-gc-idle-timer) first))
          (should (memq first timer-idle-list)))
      (when (timerp my--gc-idle-timer)
        (cancel-timer my--gc-idle-timer))
      (setq my--gc-idle-timer nil))))

(ert-deftest my/arm-gc-idle-timer-revives-a-fired-timer ()
  "A timer that already fired is re-armed instead of being ignored.
This is what `M-x my/reload-init' relies on."
  (let ((my--gc-idle-timer nil)
        (my/gc-idle-delay-factor 50))
    (unwind-protect
        (let ((timer (my/arm-gc-idle-timer)))
          (cancel-timer timer)
          (should-not (memq timer timer-idle-list))
          (should (eq (my/arm-gc-idle-timer) timer))
          (should (memq timer timer-idle-list)))
      (when (timerp my--gc-idle-timer)
        (cancel-timer my--gc-idle-timer))
      (setq my--gc-idle-timer nil))))

(ert-deftest my/schedule-gc-idle-timer-waits-for-next-idle-period ()
  "Re-arming from the callback does not re-trigger within the same idle period.
`timer-activate-when-idle' with DONT-WAIT non-nil activates immediately
when Emacs has already been idle longer than the delay, so passing t from
the callback would collect in a loop while the session stays idle."
  (let ((my--gc-last-duration 0.1)
        (gc-cons-threshold most-positive-fixnum))
    (my/gc-idle-test--without-minibuffer
      (let ((timer (my/arm-gc-idle-timer)))
        ;; Drive the callback the way `timer-event-handler' does: the timer is
        ;; removed from `timer-idle-list' before the function runs.
        (cancel-timer timer)
        (my/schedule-gc-idle-timer)
        (should (memq timer timer-idle-list))
        ;; `timer--triggered' non-nil means armed but not eligible yet, which
        ;; is the state that waits for the next idle period.
        (should (timer--triggered timer))
        (cancel-timer timer)))
    (setq my--gc-idle-timer nil)))

(ert-deftest my/arm-gc-idle-timer-outside-idle-fires-promptly ()
  "Arming from `after-init-hook' or a reload does not wait for a new idle period."
  (let ((my--gc-idle-timer nil))
    (unwind-protect
        (let ((timer (my/arm-gc-idle-timer)))
          (should (memq timer timer-idle-list))
          (should-not (timer--triggered timer)))
      (when (timerp my--gc-idle-timer)
        (cancel-timer my--gc-idle-timer))
      (setq my--gc-idle-timer nil))))

(provide 'gc-idle-test)
;;; gc-idle-test.el ends here
