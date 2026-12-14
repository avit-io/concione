;;; concione-tree.el --- The tree of a call, as it is evaluated  -*- lexical-binding: t; -*-

;;; Commentary:
;; What is seen of a call: the tree of its evaluation.  A composition is a node, opened when it
;; is called and closed with its value; a step (pin, send, wait) is a leaf, with what it
;; answered.  These functions only make the lines: the gateway says them, on the standard
;; error, as the call goes.  A tree is a cell with the depth of the node that is open: the
;; lines come in the order the call is done, and each is made when its turn comes.
;;
;;   ship (service . "shop")
;;   ├─ pin "shop" "main" → "0123456789abcdef…"
;;   ├─ check (service . "shop")
;;   │  ├─ shop/version (env . "staging") @0123456 → "1.0"
;;   │  └─ done "1.0"
;;   ├─ shop/build (version . "1.0") @0123456 → "shop:1.0"
;;   └─ done "shop:1.0"

;;; Code:

(require 'seq)
(require 'subr-x)

(defun concione-tree ()
  "A new tree, with no node open."
  (list 0))

(defconst concione-tree--width 60
  "How much of a value is shown: the rest is in the steps, on the standard output.")

(defun concione-tree--show (value)
  "VALUE, as Lisp, cut at `concione-tree--width'.
A secret shows its name, as it does everywhere."
  (truncate-string-to-width (format "%S" value) concione-tree--width nil nil "…"))

(defun concione-tree--prefix (depth last)
  "What comes before a line at DEPTH: the last of its node if LAST."
  (if (zerop depth) ""
    (concat (string-join (make-list (1- depth) "│  ")) (if last "└─ " "├─ "))))

(defun concione-tree--message (message)
  "MESSAGE without its outer parentheses: (pin \"a\" \"b\") is pin \"a\" \"b\"."
  (let ((text (format "%S" message)))
    (substring text 1 -1)))

(defun concione-tree-leaf (tree message rev how value)
  "The line of a step of TREE: MESSAGE, at the commit REV or nil, and VALUE.
HOW is answered, predicted or unpredictable."
  (format "%s%s%s → %s\n"
          (concione-tree--prefix (car tree) nil)
          (concione-tree--message message)
          (if rev (format " @%s" (substring rev 0 (min 7 (length rev)))) "")
          (pcase how
            ('answered (concione-tree--show value))
            ('predicted (format "%s (predicted)" (concione-tree--show value)))
            (_ "? (unpredictable)"))))

(defun concione-tree-open (tree name pairs)
  "The line that opens, in TREE, the node of composition NAME called with PAIRS."
  (prog1 (format "%s%s\n" (concione-tree--prefix (car tree) nil)
                 (concione-tree--message (cons name pairs)))
    (setcar tree (1+ (car tree)))))

(defun concione-tree-close (tree value)
  "The line that closes the open node of TREE, whose value is VALUE."
  (prog1 (format "%sdone %s\n" (concione-tree--prefix (car tree) t) (concione-tree--show value))
    (setcar tree (1- (car tree)))))

(provide 'concione-tree)
;;; concione-tree.el ends here
