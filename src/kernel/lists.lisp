(defpackage #:miser-internal/kernel/lists
  (:use #:cl #:miser-internal/kernel/primitives)
  (:export #:list-remove-if #:simplest-test)
  (:documentation
   "Conses and lists (chapter 14 of the standard), apart from the sequence
functions, and property lists.

The compiler open-codes CAR, CDR, CONS, LIST, LIST*, and a few others; their
definitions here serve FUNCALL and APPLY."))

(in-package #:miser-internal/kernel/lists)

;;;; Conses

(defun car (list) "Return the car of LIST." (car list))
(defun cdr (list) "Return the cdr of LIST." (cdr list))
(defun cons (car cdr) "Return a new cons of CAR and CDR." (cons car cdr))
(defun consp (object) "True if OBJECT is a cons." (consp object))
(defun atom (object) "True if OBJECT is not a cons." (atom object))
(defun listp (object) "True if OBJECT is a cons or NIL." (listp object))
(defun null (object) "True if OBJECT is NIL." (null object))
(defun rplaca (cons object) "Set the car of CONS to OBJECT, and return CONS." (rplaca cons object))
(defun rplacd (cons object) "Set the cdr of CONS to OBJECT, and return CONS." (rplacd cons object))

(defun caar (list) "(car (car list))" (car (car list)))
(defun cadr (list) "(car (cdr list))" (car (cdr list)))
(defun cdar (list) "(cdr (car list))" (cdr (car list)))
(defun cddr (list) "(cdr (cdr list))" (cdr (cdr list)))
(defun caaar (list) "(car (car (car list)))" (car (car (car list))))
(defun caadr (list) "(car (car (cdr list)))" (car (car (cdr list))))
(defun cadar (list) "(car (cdr (car list)))" (car (cdr (car list))))
(defun caddr (list) "(car (cdr (cdr list)))" (car (cdr (cdr list))))
(defun cdaar (list) "(cdr (car (car list)))" (cdr (car (car list))))
(defun cdadr (list) "(cdr (car (cdr list)))" (cdr (car (cdr list))))
(defun cddar (list) "(cdr (cdr (car list)))" (cdr (cdr (car list))))
(defun cdddr (list) "(cdr (cdr (cdr list)))" (cdr (cdr (cdr list))))
(defun caaaar (list) "(car (car (car (car list))))" (car (car (car (car list)))))
(defun caaadr (list) "(car (car (car (cdr list))))" (car (car (car (cdr list)))))
(defun caadar (list) "(car (car (cdr (car list))))" (car (car (cdr (car list)))))
(defun caaddr (list) "(car (car (cdr (cdr list))))" (car (car (cdr (cdr list)))))
(defun cadaar (list) "(car (cdr (car (car list))))" (car (cdr (car (car list)))))
(defun cadadr (list) "(car (cdr (car (cdr list))))" (car (cdr (car (cdr list)))))
(defun caddar (list) "(car (cdr (cdr (car list))))" (car (cdr (cdr (car list)))))
(defun cadddr (list) "(car (cdr (cdr (cdr list))))" (car (cdr (cdr (cdr list)))))
(defun cdaaar (list) "(cdr (car (car (car list))))" (cdr (car (car (car list)))))
(defun cdaadr (list) "(cdr (car (car (cdr list))))" (cdr (car (car (cdr list)))))
(defun cdadar (list) "(cdr (car (cdr (car list))))" (cdr (car (cdr (car list)))))
(defun cdaddr (list) "(cdr (car (cdr (cdr list))))" (cdr (car (cdr (cdr list)))))
(defun cddaar (list) "(cdr (cdr (car (car list))))" (cdr (cdr (car (car list)))))
(defun cddadr (list) "(cdr (cdr (car (cdr list))))" (cdr (cdr (car (cdr list)))))
(defun cdddar (list) "(cdr (cdr (cdr (car list))))" (cdr (cdr (cdr (car list)))))
(defun cddddr (list) "(cdr (cdr (cdr (cdr list))))" (cdr (cdr (cdr (cdr list)))))

(defun first (list) "Return the first element of LIST." (car list))
(defun second (list) "Return the second element of LIST." (car (cdr list)))
(defun third (list) "Return the third element of LIST." (car (cdr (cdr list))))
(defun fourth (list) "Return the fourth element of LIST." (nth 3 list))
(defun fifth (list) "Return the fifth element of LIST." (nth 4 list))
(defun sixth (list) "Return the sixth element of LIST." (nth 5 list))
(defun seventh (list) "Return the seventh element of LIST." (nth 6 list))
(defun eighth (list) "Return the eighth element of LIST." (nth 7 list))
(defun ninth (list) "Return the ninth element of LIST." (nth 8 list))
(defun tenth (list) "Return the tenth element of LIST." (nth 9 list))
(defun rest (list) "Return the cdr of LIST." (cdr list))

;;;; Lists

(defun list (&rest objects) "Return a list of OBJECTS." objects)

(defun list* (object &rest objects)
  "Return a list of OBJECT and OBJECTS whose last cdr is the last argument."
  (cond ((null objects) object)
        (t (let ((result (cons object objects))
                 (tail nil))
             (setq tail result)
             (loop
               (when (null (cdr (cdr tail)))
                 (rplacd tail (car (cdr tail)))
                 (return result))
               (setq tail (cdr tail)))))))

(defun endp (list)
  "True if LIST, which must be a list, is empty."
  (cond ((consp list) nil)
        ((null list) t)
        (t (error 'type-error :datum list :expected-type 'list))))

(defmacro %dolist ((var list &optional result) &body body)
  "Like DOLIST, but signal a TYPE-ERROR if LIST does not end in NIL."
  (let ((tail (gensym "TAIL")))
    `(do ((,tail ,list (cdr ,tail)))
         ((null ,tail) ,result)
       ;; CAR signals the error that ENDP would, at less cost.
       (let ((,var (car ,tail)))
         ,@body))))

(defun list-length (list)
  "Return the length of LIST, or NIL if it is circular."
  (do ((n 0 (+ n 2))
       (fast list (cdr (cdr fast)))
       (slow list (cdr slow)))
      (nil)
    (when (endp fast)
      (return n))
    (when (endp (cdr fast))
      (return (+ n 1)))
    (when (and (eq fast slow) (> n 0))
      (return nil))))

(defun %check-count (count)
  "Signal a TYPE-ERROR unless COUNT is a non-negative integer."
  (unless (and (integerp count) (>= count 0))
    (error 'type-error :datum count :expected-type '(integer 0))))

(defun nthcdr (n list)
  "Return the tail of LIST after N conses."
  (%check-count n)
  (dotimes (i n list)
    (setq list (cdr list))))

(defun nth (n list)
  "Return element N of LIST."
  (car (nthcdr n list)))

(defun make-list (size &key initial-element)
  "Return a list of SIZE elements, each INITIAL-ELEMENT."
  (%check-count size)
  (let ((list '()))
    (dotimes (i size list)
      (setq list (cons initial-element list)))))

(defun last (list &optional (n 1))
  "Return the last N conses of LIST."
  (cond ((and (eq n 1) (consp list))
         (let ((tail (cdr list)))
           (loop
             (when (atom tail)
               (return list))
             (setq list tail
                   tail (cdr tail)))))
        (t (%check-count n)
           (let ((tail list))
             (dotimes (i n)
               (when (atom tail)
                 (return-from last list))
               (setq tail (cdr tail)))
             (loop
               (when (atom tail)
                 (return list))
               (setq list (cdr list)
                     tail (cdr tail)))))))

(defun copy-list (list)
  "Return a copy of the conses of LIST."
  (cond ((atom list) list)
        (t (let* ((result (cons (car list) nil))
                  (tail result))
             (setq list (cdr list))
             (loop
               (when (atom list)
                 (rplacd tail list)
                 (return result))
               (let ((cons (cons (car list) nil)))
                 (rplacd tail cons)
                 (setq tail cons
                       list (cdr list))))))))

(defun revappend (list tail)
  "Return the elements of LIST in reverse order followed by TAIL."
  (%dolist (element list tail)
    (setq tail (cons element tail))))

(defun nreconc (list tail)
  "Return the elements of LIST, destructively reversed, followed by TAIL."
  (loop
    (when (endp list)
      (return tail))
    (let ((next (cdr list)))
      (rplacd list tail)
      (setq tail list
            list next))))

(defun append (&rest lists)
  "Return the concatenation of LISTS, copying all but the last."
  (let* ((head (list nil))
         (tail head))
    (do ((rest lists (cdr rest)))
        ((null (cdr rest))
         (rplacd tail (car rest))
         (cdr head))
      (%dolist (element (car rest))
        (let ((cell (list element)))
          (rplacd tail cell)
          (setq tail cell))))))

(defun nconc (&rest lists)
  "Return the concatenation of LISTS, destructively."
  (let ((result '())
        (tail nil))
    (dolist (list lists result)
      (cond ((null result) (setq result list
                                 tail list))
            ((consp tail) (rplacd (last tail) list)
                          (when (consp list)
                            (setq tail list)))
            (t (setq result list
                     tail list))))))

(defun %dotted-length (list)
  "Return the number of conses of LIST, which may be a dotted list."
  (unless (listp list)
    (error 'type-error :datum list :expected-type 'list))
  (do ((n 0 (+ n 1))
       (tail list (cdr tail)))
      ((atom tail) n)))

(defun butlast (list &optional (n 1))
  "Return a copy of LIST without its last N conses."
  (%check-count n)
  (let ((length (%dotted-length list)))
    (cond ((= n 0) (copy-list list))
          ((<= length n) '())
          (t (let ((result '()))
               (dotimes (i (- length n) (nreconc result nil))
                 (push (car list) result)
                 (setq list (cdr list))))))))

(defun nbutlast (list &optional (n 1))
  "Return LIST without its last N conses, destructively."
  (%check-count n)
  (let ((length (%dotted-length list)))
    (cond ((= n 0) list)
          ((<= length n) '())
          (t (rplacd (nthcdr (- length n 1) list) nil)
             list))))

(defun ldiff (list object)
  "Return a copy of LIST up to the tail OBJECT."
  (unless (listp list)
    (error 'type-error :datum list :expected-type 'list))
  (let ((result '()))
    (loop
      (when (or (eq list object) (atom list))
        (return (nreconc result (cond ((eql list object) nil) (t list)))))
      (push (car list) result)
      (setq list (cdr list)))))

(defun tailp (object list)
  "True if OBJECT is a tail of LIST."
  (loop
    (when (eql object list)
      (return t))
    (when (atom list)
      (return nil))
    (setq list (cdr list))))

(defun copy-alist (alist)
  "Return a copy of ALIST and of its conses."
  (mapcar (lambda (entry) (cond ((consp entry) (cons (car entry) (cdr entry))) (t entry)))
          alist))

(defun copy-tree (tree)
  "Return a copy of the conses of TREE."
  (cond ((atom tree) tree)
        (t (flet ((copy (part) (cond ((atom part) part) (t (copy-tree part)))))
             (declare (inline copy))
             (let* ((result (cons (copy (car tree)) (cdr tree)))
                    (tail result))
               (loop
                 (setq tree (cdr tree))
                 (when (atom tree)
                   (return result))
                 (let ((cons (cons (copy (car tree)) (cdr tree))))
                   (rplacd tail cons)
                   (setq tail cons))))))))

(defun list-remove-if (predicate list)
  "Return a list of the elements of the proper LIST that do not satisfy
PREDICATE, sharing a tail of LIST."
  (let ((result '())
        (kept list))
    (do ((tail list (cdr tail)))
        ((endp tail) (nreconc result kept))
      (when (funcall predicate (car tail))
        (do ((copy kept (cdr copy)))
            ((eq copy tail))
          (push (car copy) result))
        (setq kept (cdr tail))))))

;;;; Tests

(defun satisfies-test-p (item element key test test-not)
  "True if ITEM and ELEMENT, after KEY if it is not NIL, satisfy TEST or do not
satisfy TEST-NOT, or are EQL if both are NIL."
  (let ((element (cond (key (funcall key element)) (t element))))
    (cond (test (funcall test item element))
          (test-not (not (funcall test-not item element)))
          (t (eql item element)))))

(defun %key (key element)
  (cond (key (funcall key element))
        (t element)))

(defun simplest-test (item test)
  "Return the symbol EQL or EQ if comparing ITEM with it is the same as with the
:TEST argument TEST, or else TEST. For a symbol or a fixnum, EQUAL is EQ."
  (cond ((or (null test) (eq test 'eql) (eq test #'eql)) 'eql)
        ((or (eq test 'eq) (eq test #'eq)
             (and (or (eq test 'equal) (eq test #'equal))
                  (or (symbolp item) (%typep item ':fixnum))))
         'eq)
        (t test)))

(defmacro %scan-by-test (scan item element key test test-not)
  "Choose once, for a whole list, how to compare ITEM with the form ELEMENT as
KEY, TEST, and TEST-NOT ask. The local macro SCAN makes the loop of each choice
from the form that compares, which calls no function for EQL and EQ."
  `(cond ((or ,key ,test-not) (,scan (satisfies-test-p ,item ,element ,key ,test ,test-not)))
         ;; Without a call for the default, a search that ends at once is fast.
         (t (let ((,test (cond (,test (simplest-test ,item ,test)) (t 'eql))))
              (cond ((eq ,test 'eql) (,scan (eql ,item ,element)))
                    ((eq ,test 'eq) (,scan (eq ,item ,element)))
                    (t (,scan (funcall ,test ,item ,element))))))))

(defun member (item list &key key test test-not)
  "Return the tail of LIST whose first element satisfies the test with ITEM."
  (macrolet ((scan (match)
               `(do ((tail list (cdr tail)))
                    ((null tail) nil)
                  (when ,match (return tail)))))
    (%scan-by-test scan item (car tail) key test test-not)))

(defun member-if (predicate list &key key)
  "Return the tail of LIST whose first element satisfies PREDICATE."
  (do ((tail list (cdr tail)))
      ((endp tail) nil)
    (when (funcall predicate (%key key (car tail)))
      (return tail))))

(defun member-if-not (predicate list &key key)
  "Return the tail of LIST whose first element does not satisfy PREDICATE."
  (do ((tail list (cdr tail)))
      ((endp tail) nil)
    (unless (funcall predicate (%key key (car tail)))
      (return tail))))

(defun assoc (item alist &key key test test-not)
  "Return the first entry of ALIST whose car satisfies the test with ITEM."
  (macrolet ((scan (match)
               `(%dolist (entry alist nil)
                  (when (and entry ,match) (return entry)))))
    (%scan-by-test scan item (car entry) key test test-not)))

(defun assoc-if (predicate alist &key key)
  "Return the first entry of ALIST whose car satisfies PREDICATE."
  (%dolist (entry alist nil)
    (when (and entry (funcall predicate (%key key (car entry))))
      (return entry))))

(defun assoc-if-not (predicate alist &key key)
  "Return the first entry of ALIST whose car does not satisfy PREDICATE."
  (%dolist (entry alist nil)
    (when (and entry (not (funcall predicate (%key key (car entry)))))
      (return entry))))

(defun rassoc (item alist &key key test test-not)
  "Return the first entry of ALIST whose cdr satisfies the test with ITEM."
  (macrolet ((scan (match)
               `(%dolist (entry alist nil)
                  (when (and entry ,match) (return entry)))))
    (%scan-by-test scan item (cdr entry) key test test-not)))

(defun rassoc-if (predicate alist &key key)
  "Return the first entry of ALIST whose cdr satisfies PREDICATE."
  (%dolist (entry alist nil)
    (when (and entry (funcall predicate (%key key (cdr entry))))
      (return entry))))

(defun rassoc-if-not (predicate alist &key key)
  "Return the first entry of ALIST whose cdr does not satisfy PREDICATE."
  (%dolist (entry alist nil)
    (when (and entry (not (funcall predicate (%key key (cdr entry)))))
      (return entry))))

(defun acons (key datum alist)
  "Return ALIST with the entry (KEY . DATUM) added in front."
  (cons (cons key datum) alist))

(defun pairlis (keys data &optional alist)
  "Return ALIST with entries pairing KEYS and DATA added in front."
  (loop
    (when (or (endp keys) (endp data))
      (return alist))
    (push (cons (car keys) (car data)) alist)
    (setq keys (cdr keys)
          data (cdr data))))

(defun %member-p (item list key test test-not)
  ;; KEY may not accept ITEM, so do not call it if there is nothing to compare.
  (let ((item (cond ((and key (consp list)) (funcall key item))
                    (t item))))
    (macrolet ((scan (match)
                 `(do ((tail list (cdr tail)))
                      ((null tail) nil)
                    (when ,match (return t)))))
      (%scan-by-test scan item (car tail) key test test-not))))

(defun adjoin (item list &key key test test-not)
  "Return LIST with ITEM added in front unless it is already a member."
  (cond ((%member-p item list key test test-not) list)
        (t (cons item list))))

(defun union (list-1 list-2 &key key test test-not)
  "Return the elements of either list."
  (let ((result list-2))
    (%dolist (element list-1 result)
      (unless (%member-p element list-2 key test test-not)
        (push element result)))))

(defun nunion (list-1 list-2 &key key test test-not)
  "Return the elements of either list, possibly destructively."
  (union list-1 list-2 :key key :test test :test-not test-not))

(defun intersection (list-1 list-2 &key key test test-not)
  "Return the elements of LIST-1 that are in LIST-2."
  (let ((result '()))
    (%dolist (element list-1 (nreconc result nil))
      (when (%member-p element list-2 key test test-not)
        (push element result)))))

(defun nintersection (list-1 list-2 &key key test test-not)
  "Return the elements of LIST-1 that are in LIST-2, possibly destructively."
  (intersection list-1 list-2 :key key :test test :test-not test-not))

(defun set-difference (list-1 list-2 &key key test test-not)
  "Return the elements of LIST-1 that are not in LIST-2."
  (let ((result '()))
    (%dolist (element list-1 (nreconc result nil))
      (unless (%member-p element list-2 key test test-not)
        (push element result)))))

(defun nset-difference (list-1 list-2 &key key test test-not)
  "Return the elements of LIST-1 that are not in LIST-2, possibly destructively."
  (set-difference list-1 list-2 :key key :test test :test-not test-not))

(defun set-exclusive-or (list-1 list-2 &key key test test-not)
  "Return the elements that are in exactly one of the lists."
  (append (set-difference list-1 list-2 :key key :test test :test-not test-not)
          (let ((result '()))
            (%dolist (element list-2 (nreconc result nil))
              (unless (do ((tail list-1 (cdr tail)))
                          ((endp tail) nil)
                        (when (satisfies-test-p (%key key (car tail)) element key test test-not)
                          (return t)))
                (push element result))))))

(defun nset-exclusive-or (list-1 list-2 &key key test test-not)
  "Return the elements that are in exactly one of the lists, possibly destructively."
  (set-exclusive-or list-1 list-2 :key key :test test :test-not test-not))

(defun subsetp (list-1 list-2 &key key test test-not)
  "True if every element of LIST-1 is in LIST-2."
  (%dolist (element list-1 t)
    (unless (%member-p element list-2 key test test-not)
      (return nil))))

;;;; Trees

(defun tree-equal (tree-1 tree-2 &key test test-not)
  "True if the trees have the same shape and their leaves satisfy the test."
  (cond ((and (consp tree-1) (consp tree-2))
         (and (tree-equal (car tree-1) (car tree-2) :test test :test-not test-not)
              (tree-equal (cdr tree-1) (cdr tree-2) :test test :test-not test-not)))
        ((or (consp tree-1) (consp tree-2)) nil)
        (t (values (satisfies-test-p tree-1 tree-2 nil test test-not)))))

(defun %subst (new predicate tree key)
  (cond ((funcall predicate (%key key tree)) new)
        ((atom tree) tree)
        (t (let ((car (%subst new predicate (car tree) key))
                 (cdr (%subst new predicate (cdr tree) key)))
             (cond ((and (eq car (car tree)) (eq cdr (cdr tree))) tree)
                   (t (cons car cdr)))))))

(defun subst (new old tree &key key test test-not)
  "Return TREE with the subtrees that satisfy the test with OLD replaced by NEW."
  (flet ((match (subtree) (satisfies-test-p old subtree nil test test-not)))
    (declare (%trusted-dynamic-extent #'match))
    (%subst new #'match tree key)))

(defun subst-if (new predicate tree &key key)
  "Return TREE with the subtrees that satisfy PREDICATE replaced by NEW."
  (%subst new predicate tree key))

(defun subst-if-not (new predicate tree &key key)
  "Return TREE with the subtrees that do not satisfy PREDICATE replaced by NEW."
  (flet ((match (subtree) (not (funcall predicate subtree))))
    (declare (%trusted-dynamic-extent #'match))
    (%subst new #'match tree key)))

(defun %nsubst (new predicate tree key)
  "Replace the subtrees of TREE that satisfy PREDICATE with NEW in place, and
return TREE, or NEW if TREE itself satisfies it. Callers may hold conses of
TREE, as SUBST's result would not let them see the replacements."
  (cond ((funcall predicate (%key key tree)) new)
        ((atom tree) tree)
        (t (let ((cons tree))
             (loop
               (let ((car (%nsubst new predicate (car cons) key)))
                 (unless (eq car (car cons))
                   (setf (car cons) car)))
               (let ((cdr (cdr cons)))
                 (cond ((funcall predicate (%key key cdr))
                        (setf (cdr cons) new)
                        (return))
                       ((atom cdr) (return))
                       (t (setq cons cdr))))))
           tree)))

(defun nsubst (new old tree &key key test test-not)
  "Like SUBST, but replace the subtrees of TREE in place."
  (flet ((match (subtree) (satisfies-test-p old subtree nil test test-not)))
    (declare (%trusted-dynamic-extent #'match))
    (%nsubst new #'match tree key)))

(defun nsubst-if (new predicate tree &key key)
  "Like SUBST-IF, but replace the subtrees of TREE in place."
  (%nsubst new predicate tree key))

(defun nsubst-if-not (new predicate tree &key key)
  "Like SUBST-IF-NOT, but replace the subtrees of TREE in place."
  (flet ((match (subtree) (not (funcall predicate subtree))))
    (declare (%trusted-dynamic-extent #'match))
    (%nsubst new #'match tree key)))

(defun sublis (alist tree &key key test test-not)
  "Return TREE with the subtrees that are keys of ALIST replaced by their data."
  (labels ((walk (subtree)
             (let ((entry (assoc (%key key subtree) alist :test test :test-not test-not)))
               (cond (entry (cdr entry))
                     ((atom subtree) subtree)
                     (t (let ((car (walk (car subtree)))
                              (cdr (walk (cdr subtree))))
                          (cond ((and (eq car (car subtree)) (eq cdr (cdr subtree))) subtree)
                                (t (cons car cdr)))))))))
    (walk tree)))

(defun nsublis (alist tree &key key test test-not)
  "Like SUBLIS, but replace the subtrees of TREE in place."
  (labels ((entry (subtree)
             (assoc (%key key subtree) alist :test test :test-not test-not))
           (walk (subtree)
             (let ((entry (entry subtree)))
               (cond (entry (cdr entry))
                     ((atom subtree) subtree)
                     (t (let ((cons subtree))
                          (loop
                            (let ((car (walk (car cons))))
                              (unless (eq car (car cons))
                                (setf (car cons) car)))
                            (let* ((cdr (cdr cons))
                                   (entry (entry cdr)))
                              (cond (entry
                                     (setf (cdr cons) (cdr entry))
                                     (return))
                                    ((atom cdr) (return))
                                    (t (setq cons cdr))))))
                        subtree)))))
    (walk tree)))

;;;; Mapping

(defun %accumulate (end value accumulate)
  "Add VALUE as ACCUMULATE says to the list being built whose last cons is END,
and return its new last cons: :LIST and :TAILS-LIST add VALUE as an element,
and :NCONC and :TAILS-NCONC splice it in as NCONC does."
  (case accumulate
    ((:list :tails-list) (let ((cell (list value)))
                           (rplacd end cell)
                           cell))
    ((:nconc :tails-nconc) (rplacd end value)
                           (cond ((consp value) (last value))
                                 (t end)))
    (otherwise end)))

(defun %map1 (function list accumulate)
  "Call FUNCTION on each element of LIST (for :NCONC) or on each tail of LIST
(for :TAILS, :TAILS-LIST, and :TAILS-NCONC), returning LIST for :TAILS or else
the values as %ACCUMULATE builds them."
  (let* ((head (list nil))
         (end head)
         (tails-p (not (eq accumulate ':nconc))))
    (do ((tail list (cdr tail)))
        ((endp tail))
      (setq end (%accumulate end
                             (funcall function (cond (tails-p tail) (t (car tail))))
                             accumulate)))
    (cond ((eq accumulate ':tails) list)
          (t (cdr head)))))

(defun %map (function lists accumulate)
  (cond ((null (cdr lists)) (%map1 function (car lists) accumulate))
        (t (let* ((head (list nil))
                  (end head)
                  (tails-p (member accumulate '(:tails :tails-list :tails-nconc)))
                  (tails (copy-list lists)))
             (loop
               (dolist (tail tails)
                 (when (endp tail)
                   (return-from %map (case accumulate
                                       ((:each :tails) (car lists))
                                       (otherwise (cdr head))))))
               (setq end (%accumulate end
                                      (apply function (cond (tails-p tails)
                                                            (t (mapcar 'car tails))))
                                      accumulate)
                     tails (mapcar 'cdr tails)))))))

(defun mapcar (function list &rest lists)
  "Return a list of the results of FUNCTION on successive elements of the lists."
  (declare (%trusted-dynamic-extent lists))
  (cond ((null lists)
         (let* ((head (list nil))
                (end head))
           (%dolist (element list (cdr head))
             (let ((cell (list (funcall function element))))
               (rplacd end cell)
               (setq end cell)))))
        (t (let ((all (cons list lists)))
             (declare (%trusted-dynamic-extent all))
             (%map function all ':list)))))

(defun mapc (function list &rest lists)
  "Call FUNCTION on successive elements of the lists, and return the first list."
  (declare (%trusted-dynamic-extent lists))
  (cond ((null lists)
         (%dolist (element list list)
           (funcall function element)))
        (t (let ((all (cons list lists)))
             (declare (%trusted-dynamic-extent all))
             (%map function all ':each)))))

(defun mapcan (function list &rest lists)
  "Return the concatenation of the results of FUNCTION on successive elements."
  (declare (%trusted-dynamic-extent lists))
  (let ((all (cons list lists)))
    (declare (%trusted-dynamic-extent all))
    (%map function all ':nconc)))

(defun maplist (function list &rest lists)
  "Return a list of the results of FUNCTION on successive tails of the lists."
  (declare (%trusted-dynamic-extent lists))
  (let ((all (cons list lists)))
    (declare (%trusted-dynamic-extent all))
    (%map function all ':tails-list)))

(defun mapl (function list &rest lists)
  "Call FUNCTION on successive tails of the lists, and return the first list."
  (declare (%trusted-dynamic-extent lists))
  (let ((all (cons list lists)))
    (declare (%trusted-dynamic-extent all))
    (%map function all ':tails)))

(defun mapcon (function list &rest lists)
  "Return the concatenation of the results of FUNCTION on successive tails."
  (declare (%trusted-dynamic-extent lists))
  (let ((all (cons list lists)))
    (declare (%trusted-dynamic-extent all))
    (%map function all ':tails-nconc)))

;;;; Property lists

(defun getf (plist indicator &optional default)
  "Return the value of the property INDICATOR in PLIST, or DEFAULT."
  (loop
    (cond ((endp plist) (return default))
          ((eq (car plist) indicator) (return (car (cdr plist))))
          (t (setq plist (cdr (cdr plist)))))))

(defun get-properties (plist indicators)
  "Return the first property of PLIST whose indicator is in INDICATORS: its
indicator, its value, and the tail of PLIST that starts with it."
  (loop
    (cond ((endp plist) (return (values nil nil nil)))
          ((member (car plist) indicators :test 'eq)
           (return (values (car plist) (car (cdr plist)) plist)))
          (t (setq plist (cdr (cdr plist)))))))
