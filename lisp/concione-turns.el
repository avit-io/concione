;;; concione-turns.el --- Lisp that stops where it asks, and goes on with the answer  -*- lexical-binding: t; -*-

;;; Commentary:
;; A plan says what is done and does nothing; what follows an answer is a function of it.  To
;; write that by hand is to put each step in the one before, and then nothing composes.
;;
;; Here Emacs runs a function in a thread of its own.  At `concione-turns-do' it stops, and the
;; plan goes on; when the answer comes it is the value of the call, and the function goes on.
;; So a step may stand wherever a form is evaluated.  The functions that a message calls
;; (`concione-lang') and the verbs (`concione-steps') are both run so.

;;; Code:

(defvar concione-turns--do nil
  "How what runs in this thread has its steps done; nil where nothing waits.")

(defun concione-turns-p ()
  "Whether this is run by `concione-turns', and can wait for an answer."
  (and concione-turns--do t))

(defun concione-turns-do (steps)
  "The value of STEPS, a function from what follows to a plan: it is waited here."
  (funcall concione-turns--do steps))

(defun concione-turns-end (end)
  "End what `concione-turns' runs, from any depth, with END."
  (throw 'concione-turns--end end))

(defun concione-turns (function k)
  "The plan that runs FUNCTION, of nothing, and goes on with K of how it ended.
That is (done VALUE), (error CONDITION), or what `concione-turns-end' was given.
The thread and the plan take turns: what it says is in SAID, what it is answered
in ANSWER, a list of the value.
shortcut: if its steps end the plan, the thread waits until Emacs exits; end it
when the gateway lives in an Emacs that stays open."
  (let* ((mutex (make-mutex)) (turn (make-condition-variable mutex))
         (said nil) (answer nil) (next nil)
         (ask (lambda (steps)
                (with-mutex mutex
                  (setq answer nil said (list 'do steps))
                  (condition-notify turn t)
                  (while (null answer) (condition-wait turn))
                  (car answer)))))
    (setq next
          (lambda ()
            (with-mutex mutex (while (null said) (condition-wait turn)))
            (pcase (prog1 said (setq said nil))
              (`(do ,steps)
               (funcall steps (lambda (value)
                                (with-mutex mutex (setq answer (list value)) (condition-notify turn t))
                                (funcall next))))
              (end (funcall k end)))))
    (make-thread (lambda ()
                   (let* ((concione-turns--do ask)
                          (end (condition-case why
                                   (catch 'concione-turns--end (list 'done (funcall function)))
                                 (error (list 'error why)))))
                     (with-mutex mutex (setq said end) (condition-notify turn t)))))
    (funcall next)))

(provide 'concione-turns)
;;; concione-turns.el ends here
