;;;; Same-Fringe with Cooperative Fibers
;;;;
;;;; Run with: miser examples/same-fringe.lisp
;;;;
;;;; Two trees have the "same fringe" when they contain the same leaves in
;;;; left-to-right order, regardless of how the internal nodes are shaped.
;;;; For example, ((1 . 2) . (3 . 4)) and (1 (2 (3 . 4))) have the same
;;;; fringe: 1, 2, 3, 4.
;;;;
;;;; Why this is interesting:
;;;; Without coroutines or fibers, comparing two trees forces an awkward
;;;; tradeoff. You can flatten both trees into lists first, which costs O(N)
;;;; space and does all the work up front even if the very first leaves
;;;; differ; or you can invert the recursive traversal by hand into an
;;;; explicit stack or zipper state machine.
;;;;
;;;; With MISER-FIBER, the tree traversal stays a plain six-line recursive
;;;; function that calls YIELD-FIBER on each leaf. Two fibers walk their
;;;; trees in lockstep in O(depth) space, and the moment two leaves disagree
;;;; WITH-FIBER exits and releases both fibers immediately without visiting
;;;; the rest of either tree.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require "miser-fiber"))

(defun walk-fringe (tree)
  "Yield each non-NIL atom (leaf) of TREE in left-to-right order as
(VALUES LEAF T)."
  (cond ((null tree) nil)
        ((consp tree)
         (walk-fringe (car tree))
         (walk-fringe (cdr tree)))
        (t
         (miser-fiber:yield-fiber tree t))))

(defun fringe-mismatch (tree-a tree-b &key (test #'eql))
  "Return (VALUES INDEX LEAF-A LEAF-B) for the first position where the
fringes of TREE-A and TREE-B diverge, or NIL if both trees have the same
fringe. A shorter tree reports :END for its missing leaf. Stops at the
first mismatch without traversing either tree further."
  (miser-fiber:with-fiber-thread ()
    (miser-fiber:with-fiber (fa (lambda () (walk-fringe tree-a) (values nil nil)))
      (miser-fiber:with-fiber (fb (lambda () (walk-fringe tree-b) (values nil nil)))
        (loop :for index :from 0
              :do (multiple-value-bind (a more-a) (miser-fiber:resume-fiber fa)
                    (multiple-value-bind (b more-b) (miser-fiber:resume-fiber fb)
                      (cond ((and (not more-a) (not more-b))
                             (return nil))
                            ((or (not more-a) (not more-b) (not (funcall test a b)))
                             (return (values index
                                             (if more-a a ':end)
                                             (if more-b b ':end))))))))))))

(defun same-fringe-p (tree-a tree-b &key (test #'eql))
  "Return true if TREE-A and TREE-B have the same sequence of leaves."
  (null (fringe-mismatch tree-a tree-b :test test)))

(defun make-skewed-tree (lo hi split &key replace-at replacement)
  "Build a cons tree whose fringe is the integers [LO, HI), partitioning each
internal node at fraction SPLIT (between 0 and 1). If REPLACE-AT is given,
substitute REPLACEMENT for that leaf."
  (let ((count (- hi lo)))
    (cond ((<= count 0) nil)
          ((= count 1)
           (if (and replace-at (= lo replace-at)) replacement lo))
          (t
           (let ((mid (+ lo (max 1 (min (1- count) (floor (* count split)))))))
             (cons (make-skewed-tree lo mid split
                                     :replace-at replace-at
                                     :replacement replacement)
                   (make-skewed-tree mid hi split
                                     :replace-at replace-at
                                     :replacement replacement)))))))

(defun report (label tree-a tree-b)
  (multiple-value-bind (index a b) (fringe-mismatch tree-a tree-b)
    (cond ((null index)
           (format t "~A: same fringe~%" label))
          (t
           (format t "~A: diverged at leaf ~D (~S vs ~S)~%" label index a b)))))

(defun demo ()
  (report "Different shapes, same leaves"
          '((1 . 2) . (3 . 4))
          '(1 (2 (3 . 4))))
  (report "Nested lists vs dotted pairs"
          '(((a) b) (c (d)))
          '(a . (b . (c . d))))
  (report "Different lengths"
          '(1 2 3)
          '((1 . 2) . (3 . 4)))
  (report "Empty trees"
          '(nil (nil . nil))
          nil)

  ;; Two 50,000-leaf trees with completely different branching shapes.
  (let ((left-skewed (make-skewed-tree 0 50000 1/3))
        (right-skewed (make-skewed-tree 0 50000 2/3))
        (early-diff (make-skewed-tree 0 50000 2/3 :replace-at 5 :replacement ':oops)))
    (report "50,000 leaves, 1/3 vs 2/3 split (match)"
            left-skewed right-skewed)
    (report "50,000 leaves, 1/3 vs 2/3 split (early mismatch)"
            left-skewed early-diff)))

(demo)
