(defpackage #:miser-internal/kernel/tools
  (:use #:cl #:miser-internal/kernel/primitives #:miser-internal/kernel/widetags)
  (:import-from #:miser-internal/conditions/frames #:%function-name)
  (:import-from #:miser-internal/streams/base #:output-designator)
  (:import-from #:miser-internal/kernel/packages #:implementation-package-p)
  (:import-from #:miser-internal/kernel/environment
                #:%name-symbol #:%special-operator-lambda-list)
  (:import-from #:miser-internal/kernel/symbols
                #:encapsulate #:encapsulation #:unencapsulate)
  (:import-from #:miser-internal/kernel/defstruct
                #:layout-of #:layout-slots #:slot-description-name #:slot-description-index)
  (:import-from #:miser-internal/kernel/hash-tables #:*finalizers*)
  (:import-from #:miser-internal/compiler/load #:function-debug-info #:named-function)
  (:import-from #:miser-ext
                #:function-lambda-list #:function-callees #:who-calls #:definition-source
                #:dynamic-usage)
  (:local-nicknames (#:disassembler #:miser-internal/compiler/disassemble)
                    (#:target #:miser-internal/compiler/target)
                    #-miser-no-clos
                    (#:mop #:miser-mop))
  (:documentation
   "The programming tools of the environment (chapter 25 of the standard):
APROPOS, DESCRIBE and INSPECT, TRACE, TIME and ROOM, DISASSEMBLE,
DRIBBLE, and ED, and FUNCTION-LAMBDA-EXPRESSION; and MISER-EXT's
FUNCTION-LAMBDA-LIST, FUNCTION-CALLEES and WHO-CALLS.

With CLOS, the default DESCRIBE-OBJECT becomes a method on T. The compiler's
disassembler decodes the bytecode that DISASSEMBLE prints. TRACE encapsulates
a function (src/kernel/symbols.lisp), so FDEFINITION returns the traced definition
and DEFMETHOD can add methods to a traced generic function. Miser keeps no
source of functions and has no inspector or editor of its own: INSPECT
describes its object, and ED signals an error."))

(in-package #:miser-internal/kernel/tools)

;;;; Apropos

(defun apropos-list (string &optional package)
  "Return the symbols whose names contain STRING, a string designator, ignoring
case: those accessible in PACKAGE, or if it is NIL, those in any package."
  (let ((string (string string))
        (seen (make-hash-table :test 'eq))
        (result '()))
    (flet ((visit (symbol)
             (when (and (not (gethash symbol seen))
                        (search string (symbol-name symbol) :test 'char-equal))
               (setf (gethash symbol seen) t)
               (push symbol result))))
      (cond (package (do-symbols (symbol package) (visit symbol)))
            (t (do-all-symbols (symbol) (visit symbol)))))
    result))

(defun apropos (string &optional package)
  "Print the symbols that APROPOS-LIST returns, with what they name, and return
no values."
  (dolist (symbol (sort (apropos-list string package) 'string< :key 'symbol-name))
    (fresh-line)
    (prin1 symbol)
    (when (boundp symbol)
      (write-string (cond ((constantp symbol) " (constant)") (t " (variable)"))))
    (when (fboundp symbol)
      (write-string (cond ((special-operator-p symbol) " (special operator)")
                          ((macro-function symbol) " (macro)")
                          (t " (function)"))))
    (terpri))
  (values))

;;;; Describe and inspect

(defun describe (object &optional stream)
  "Print a description of OBJECT to STREAM, an output stream designator, by
DESCRIBE-OBJECT, and return no values."
  (let ((stream (output-designator stream)))
    (fresh-line stream)
    (describe-object object stream)
    (fresh-line stream)
    (values)))

(defun inspect (object)
  "Describe OBJECT to *STANDARD-OUTPUT*; Miser has no interactive inspector."
  (describe object)
  (values))

(defun %public-properties (plist)
  "Return the properties of PLIST other than those that Miser keeps for itself,
which are under indicators whose home is an implementation package."
  (let ((result '()))
    (do ((tail plist (cddr tail)))
        ((atom tail) (nreverse result))
      (let ((indicator (car tail)))
        (unless (and (symbolp indicator)
                     (symbol-package indicator)
                     (implementation-package-p (symbol-package indicator)))
          (push indicator result)
          (push (cadr tail) result))))))

(defun %lambda-list-package (lambda-list)
  "Return the home package of the first symbol in LAMBDA-LIST outside
COMMON-LISP and KEYWORD, or NIL. Printed from there, the lambda list's
parameters need no package prefixes."
  (labels ((walk (tree)
             (cond ((consp tree) (or (walk (car tree)) (walk (cdr tree))))
                   ((and tree (symbolp tree) (symbol-package tree)
                         (not (member (package-name (symbol-package tree))
                                      '("COMMON-LISP" "KEYWORD")
                                      :test 'string=)))
                    (symbol-package tree))
                   (t nil))))
    (walk lambda-list)))

(defun %describe-function (function stream)
  "Print the lambda list of FUNCTION, a function or a function name, and the file
that defines it, if they are known."
  (multiple-value-bind (lambda-list known) (function-lambda-list function)
    (when known
      (let ((*package* (or (%lambda-list-package lambda-list) *package*))
            (*print-gensym* nil))
        (format stream "  Lambda list: ~S~%" lambda-list))))
  (let ((file (definition-source function)))
    (when file
      (format stream "  Source file: ~A~%" file))))

(defun %write-documentation (label text stream)
  "Print LABEL on a line, and then each line of the docstring TEXT indented
under it."
  (format stream "  ~A:~%" label)
  (do ((start 0 (+ end 1))
       (end (position #\Newline text) (position #\Newline text :start (+ end 1))))
      ((null end) (format stream "    ~A~%" (subseq text start)))
    (format stream "    ~A~%" (subseq text start end))))

(defun %describe-symbol (symbol stream)
  (format stream "  Package: ~S~%" (symbol-package symbol))
  (when (boundp symbol)
    (format stream "  ~A: ~S~%"
            (cond ((constantp symbol) "Constant")
                  ((%global-global-p symbol) "Global value")
                  (t "Value"))
            (symbol-value symbol)))
  (when (fboundp symbol)
    (format stream "  ~A~%" (cond ((special-operator-p symbol) "Special operator")
                                  ((macro-function symbol) "Macro")
                                  #-miser-no-clos
                                  ((typep (fdefinition symbol) 'generic-function)
                                   "Generic function")
                                  (t "Function")))
    (%describe-function symbol stream))
  (dolist (type '(variable function type))
    (let ((documentation (documentation symbol type)))
      (when documentation
        (%write-documentation (format nil "~A documentation" (string-capitalize (symbol-name type)))
                              documentation stream))))
  (let ((plist (%public-properties (symbol-plist symbol))))
    (when plist
      (format stream "  Property list: ~S~%" plist))))

(defun %describe-package (package stream)
  (let ((internal 0)
        (external '()))
    (do-symbols (symbol package)
      (when (eq (nth-value 1 (find-symbol (symbol-name symbol) package)) ':internal)
        (setq internal (+ internal 1))))
    (do-external-symbols (symbol package)
      (push (symbol-name symbol) external))
    (format stream "  Nicknames: ~S~%  Uses: ~S~%  Used by: ~S~%  ~D internal and ~D external symbols~%"
            (package-nicknames package)
            (mapcar 'package-name (package-use-list package))
            (mapcar 'package-name (package-used-by-list package))
            internal (length external))
    (when (documentation package t)
      (%write-documentation "Documentation" (documentation package t) stream))
    (when external
      (format stream "  External symbols:")
      (let ((column 80))
        (dolist (name (sort external 'string<))
          (when (> (+ column 1 (length name)) 78)
            (format stream "~%   ")
            (setq column 3))
          (format stream " ~A" name)
          (setq column (+ column 1 (length name)))))
      (terpri stream))))

(defun #+miser-no-clos describe-object #-miser-no-clos %describe-object (object stream)
  (format stream "~S~%  Type: ~S~%" object (type-of object))
  (typecase object
    (symbol (%describe-symbol object stream))
    (package (%describe-package object stream))
    (function
     (format stream "  Name: ~S~%" (%function-name object))
     (%describe-function object stream)
     (when (documentation object t)
       (%write-documentation "Documentation" (documentation object t) stream)))
    (hash-table
     (format stream "  Test: ~S~%  Count: ~D~%" (hash-table-test object) (hash-table-count object)))
    (array
     (format stream "  Dimensions: ~S~%  Element type: ~S~%"
             (array-dimensions object) (array-element-type object))
     (when (array-has-fill-pointer-p object)
       (format stream "  Fill pointer: ~D~%" (fill-pointer object))))
    (character
     (format stream "  Code: ~D~%  Name: ~S~%" (char-code object) (char-name object)))
    (cons
     (let ((length (list-length object)))
       (cond (length (format stream "  A list of length ~D~%" length))
             (t (format stream "  A circular list~%")))))
    (otherwise
     (let ((layout (layout-of object)))
       (when layout
         (dolist (slot (layout-slots layout))
           (format stream "  ~S: ~S~%" (slot-description-name slot)
                   (%object-ref-x object (+ (slot-description-index slot) 2)))))))))

#-miser-no-clos
(defmethod describe-object ((object t) stream)
  (%describe-object object stream))

;;;; Trace

(defvar *traced* '()
  "The traced function names, each with the encapsulation that traces it, most
recently traced first.")

(defvar *trace-depth* 0
  "The number of traced calls in progress.")

(defvar *trace-printing* nil
  "True while a traced call is printed, so that the functions that print do
not print their own calls.")

(defun %print-trace (depth call &optional (results nil returned-p))
  "Print a traced CALL at DEPTH, or its name and RESULTS on return."
  (let ((*trace-printing* t)
        (stream *trace-output*))
    (fresh-line stream)
    (dotimes (i (min depth 20))
      (write-string "  " stream))
    (format stream "~D: ~S" depth call)
    (when returned-p
      (write-string " returned" stream)
      (dolist (value results)
        (write-char #\Space stream)
        (prin1 value stream)))
    (terpri stream)))

(defun %call-traced (name definition arguments)
  (cond (*trace-printing* (apply definition arguments))
        (t (let ((depth *trace-depth*))
             (%print-trace depth (cons name arguments))
             (let ((values (let ((*trace-depth* (+ depth 1)))
                             (multiple-value-list (apply definition arguments)))))
               (%print-trace depth name values)
               (values-list values))))))

(defun %traced-names ()
  "Forget the traced functions that have been redefined since, and return the
names of the others, in the order they were traced."
  (setq *traced* (remove-if-not (lambda (entry) (eq (encapsulation (car entry)) (cdr entry)))
                                *traced*))
  (reverse (mapcar 'car *traced*)))

(defun %trace (names)
  (dolist (name names)
    (cond ((member name (%traced-names) :test 'equal)
           (warn "~S is already traced." name))
          ((or (not (fboundp name))
               (and (symbolp name) (or (special-operator-p name) (macro-function name))))
           (warn "~S does not name a function, so it is not traced." name))
          (t (let* ((definition (fdefinition name))
                    (encapsulation (lambda (&rest arguments)
                                     (%call-traced name definition arguments))))
               (encapsulate name encapsulation)
               (push (cons name encapsulation) *traced*)))))
  (%traced-names))

(defmacro trace (&rest names)
  "Print each call of the functions NAMES, with its arguments, and its values to
*TRACE-OUTPUT*. Return the names of the traced functions."
  `(%trace ',names))

(defun %untrace (names)
  (let ((traced (%traced-names)))
    (dolist (name names)
      (unless (member name traced :test 'equal)
        (warn "~S is not traced." name)))
    (dolist (entry *traced*)
      (when (or (null names) (member (car entry) names :test 'equal))
        (unencapsulate (car entry) (cdr entry))))
    (setq *traced* (remove-if (lambda (entry) (or (null names) (member (car entry) names :test 'equal)))
                              *traced*))
    nil))

(defmacro untrace (&rest names)
  "Stop tracing the functions NAMES, or all of them if there are none."
  `(%untrace ',names))

;;;; Time and room

(defmacro time (form)
  "Evaluate FORM, print the real and run time it took and the memory it
allocated to *TRACE-OUTPUT*, and return its values."
  (let ((thunk (gensym "TIME")))
    `(flet ((,thunk () ,form))
       (declare (%trusted-dynamic-extent #',thunk))
       (%time #',thunk))))

(defun %time (function)
  (let ((before (%primitive 'heap-statistics))
        (real (get-internal-real-time))
        (run (get-internal-run-time)))
    (let* ((values (multiple-value-list (funcall function)))
           (run (- (get-internal-run-time) run))
           (real (- (get-internal-real-time) real))
           (after (%primitive 'heap-statistics))
           (collections (- (svref after 3) (svref before 3)))
           (unit (float internal-time-units-per-second 1d0)))
      (format *trace-output*
              "~&Evaluation took:~%  ~,6F seconds of real time~%  ~,6F seconds of run time~%  ~,6F seconds of GC~%  ~D bytes allocated~%  ~D GC~A~%"
              (/ real unit) (/ run unit)
              (/ (- (svref after 4) (svref before 4)) unit)
              (- (svref after 1) (svref before 1))
              collections (if (= collections 1) "" "s"))
      (values-list values))))

(defun dynamic-usage ()
  "Return an approximation of the bytes of dynamic heap currently in use: the
bytes live after the last collection plus the bytes allocated since; and as a
second value, the total bytes of memory the heap currently holds."
  (let ((statistics (%primitive 'heap-statistics)))
    (values (+ (svref statistics 2) (svref statistics 0))
            (svref statistics 5))))

(defun %room-census-rows (s)
  "Return ((name heap-count heap-bytes image-count image-bytes) ...) for types
with reachable objects in S, ordered by dynamic heap bytes, then image bytes."
  (let ((names '#.(coerce (cons "cons"
                                (mapcar (lambda (sym) (string-downcase (symbol-name sym)))
                                        miser-internal/layout:*widetags*))
                          'simple-vector))
        (offset #.(miser-internal/layout:constant-value 'miser-internal/layout::room-census-offset))
        (rows '())
        (heap-objects 0)
        (heap-bytes 0)
        (image-objects 0)
        (image-bytes 0))
    (dotimes (i (length names))
      (let* ((base (+ offset (* 4 i)))
             (hc (svref s base))
             (hb (svref s (+ base 1)))
             (ic (svref s (+ base 2)))
             (ib (svref s (+ base 3))))
        (when (or (plusp hc) (plusp ic))
          (incf heap-objects hc)
          (incf heap-bytes hb)
          (incf image-objects ic)
          (incf image-bytes ib)
          (push (list (svref names i) hc hb ic ib) rows))))
    (values (sort rows (lambda (a b)
                         (cond ((/= (third a) (third b)) (> (third a) (third b)))
                               ((/= (fifth a) (fifth b)) (> (fifth a) (fifth b)))
                               (t (string< (first a) (first b))))))
            heap-objects heap-bytes image-objects image-bytes)))

(defun room (&optional (x ':default))
  "Print structured memory statistics to *STANDARD-OUTPUT* without forcing a
collection, and return no values. X may be NIL (minimal dynamic heap usage),
:DEFAULT (heap, VM spaces, and GC summary), or T (detailed layout,
fragmentation, runtime spaces, and a non-destructive census of reachable
objects by type)."
  (check-type x (member t nil :default))
  (let ((s (%primitive 'room-statistics (and (eq x t) '*finalizers*)))
        (stream *standard-output*)
        (block-bytes #.(miser-internal/layout:constant-value 'miser-internal/layout::block-bytes))
        (line-bytes #.(miser-internal/layout:constant-value 'miser-internal/layout::line-bytes))
        (card-bytes #.(miser-internal/layout:constant-value 'miser-internal/layout::card-bytes)))
    (flet ((bytes-row (label n)
             (format stream "  ~22A~13:D bytes~%" label n))
           (count-row (label n)
             (format stream "  ~22A~13:D~%" label n))
           (plural (n singular plural)
             (if (= n 1) singular plural)))
      (flet ((gc-rows ()
               (count-row "Collections:" (svref s 6))
               (bytes-row "Total allocated:" (svref s 5))
               (format stream "  ~22A~13,3F s~%"
                       "GC time:" (/ (svref s 7) (float internal-time-units-per-second 1d0))))
             (stack-row (label base)
               (format stream "  ~22A~13:D bytes  (~:D used, ~:D reserved)~%"
                       label (svref s (+ base 1)) (svref s base) (svref s (+ base 2)))))
        (cond
          ((null x)
           (format stream "~&Dynamic heap:~%")
           (bytes-row "Live (last GC):" (svref s 0))
           (bytes-row "Allocated since:" (svref s 1))
           (bytes-row "Committed:" (svref s 4)))
          ((eq x ':default)
           (let ((image-span (svref s 8))
                 (image-cold (svref s 9))
                 (image-tables (svref s 10))
                 (threads (svref s 11)))
             (format stream "~&Dynamic heap:~%")
             (bytes-row "Live (last GC):" (svref s 0))
             (bytes-row "Allocated since:" (svref s 1))
             (format stream "  ~22A~13:D bytes  (~:D headroom)~%"
                     "GC threshold:" (svref s 2) (svref s 3))
             (bytes-row "Committed:" (svref s 4))
             (format stream "Spaces:~%")
             (format stream "  ~22A~13:D bytes  (~:D segment, ~:D cold, ~:D tables)~%"
                     "Image:" (+ image-span image-cold image-tables)
                     image-span image-cold image-tables)
             (format stream "  ~22A~13:D bytes  (~:D ~A)~%"
                     "Stacks & TLS:" (svref s 12) threads (plural threads "thread" "threads"))
             (when (plusp (svref s 13))
               (format stream "  ~22A~13:D bytes  (~:D ~A)~%"
                       "JIT cache:" (svref s 15) (svref s 14)
                       (plural (svref s 14) "block" "blocks")))
             (format stream "GC:~%")
             (gc-rows)))
          (t
           (let* ((committed (svref s 4))
                  (image-span (svref s 8))
                  (image-cold-map (svref s 9))
                  (image-tables-map (svref s 10))
                  (jit-blocks (svref s 14))
                  (chunk-count (svref s 16))
                  (chunks-reserved (svref s 17))
                  (object-blocks (svref s 18))
                  (cons-blocks (svref s 19))
                  (used-blocks (+ object-blocks cons-blocks))
                  (warm-blocks (svref s 20))
                  (free-blocks (svref s 21))
                  (large-count (svref s 23))
                  (large-committed (svref s 24))
                  (single-holes (svref s 26))
                  (single-hole-bytes (* single-holes line-bytes))
                  (multi-holes (svref s 27))
                  (multi-hole-bytes (svref s 28))
                  (image-objects-bytes (svref s 29))
                  (image-conses-bytes (svref s 30))
                  (image-cold-bytes (svref s 31))
                  (image-data-bytes (+ image-objects-bytes image-conses-bytes))
                  (dirty-cards (svref s 33))
                  (placement (case (svref s 34)
                               ((1) "in-place")
                               ((2) "relocated")
                               ((3) "copied")
                               (otherwise "none")))
                  (relocations (svref s 35))
                  (census-ok (plusp (svref s 52)))
                  (live-lines (svref s 54))
                  (live-line-bytes (* live-lines line-bytes))
                  (live-block-bytes (svref s 55))
                  (line-waste (max 0 (- live-line-bytes live-block-bytes)))
                  (live-large-bytes (svref s 57))
                  (wp-live (svref s 59))
                  (wp-broken (svref s 60))
                  (wp-dead (svref s 61)))
             (multiple-value-bind (rows heap-objs heap-bytes image-objs image-bytes)
                 (cond (census-ok (%room-census-rows s))
                       (t (values '() 0 0 0 0)))
               (format stream "~&Dynamic heap:~%")
               (when census-ok
                 (format stream "  ~22A~13:D bytes  (~:D ~A: ~:D in blocks, ~:D large)~%"
                         "Reachable:" heap-bytes heap-objs
                         (plural heap-objs "object" "objects")
                         live-block-bytes live-large-bytes))
               (bytes-row "Live (last GC):" (svref s 0))
               (bytes-row "Allocated since:" (svref s 1))
               (format stream "  ~22A~13:D bytes  (~:D headroom)~%"
                       "GC threshold:" (svref s 2) (svref s 3))
               (format stream "  ~22A~13:D bytes  (~:D reserved: ~:D ~A, ~:D large)~%"
                       "Committed:" committed (+ chunks-reserved large-committed)
                       chunk-count (plural chunk-count "chunk" "chunks") large-count)
               (format stream "Heap layout & fragmentation:~%")
               (cond (census-ok
                      (format stream "  ~22A~13:D        (~:D object, ~:D cons; ~:D with live objects)~%"
                              "Used blocks (32 KB):" used-blocks object-blocks cons-blocks (svref s 53)))
                     (t
                      (format stream "  ~22A~13:D        (~:D object, ~:D cons)~%"
                              "Used blocks (32 KB):" used-blocks object-blocks cons-blocks)))
               (format stream "  ~22A~13:D bytes  (~:D warm, ~:D uncommitted: ~:D bytes)~%"
                       "Warm blocks:" (* warm-blocks block-bytes) warm-blocks free-blocks
                       (* free-blocks block-bytes))
               (bytes-row "Trimmed pages:" (svref s 22))
               (bytes-row "Block headers:" (svref s 50))
               (when census-ok
                 (format stream "  ~22A~12,1F%        (~:D / ~:D bytes in ~:D ~A; ~:D waste)~%"
                         "Line density:"
                         (if (plusp live-line-bytes) (* 100d0 (/ live-block-bytes live-line-bytes)) 0d0)
                         live-block-bytes live-line-bytes live-lines
                         (plural live-lines "line" "lines")
                         line-waste))
               (bytes-row "Bump regions:" (svref s 25))
               (format stream "  ~22A~13:D bytes  (~:D 1-line: ~:D B, ~:D multi-line: ~:D B)~%"
                       "Unclaimed holes:" (+ single-hole-bytes multi-hole-bytes)
                       single-holes single-hole-bytes multi-holes multi-hole-bytes)
               (cond (census-ok
                      (format stream "  ~22A~13:D bytes  (~:D total, ~:D reachable, ~:D slack)~%"
                              "Large objects:" large-committed large-count (svref s 56)
                              (max 0 (- (svref s 58) live-large-bytes))))
                     (t
                      (format stream "  ~22A~13:D bytes  (~:D total)~%"
                              "Large objects:" large-committed large-count)))
               (when census-ok
                 (format stream "  ~22A~13:D        (~:D live, ~:D broken, ~:D pending dead)~%"
                         "Weak pointers:" (+ wp-live wp-broken wp-dead) wp-live wp-broken wp-dead)
                 (format stream "  ~22A~13:D        (~:D tombstones, ~:D pending dead)~%"
                         "Weak vectors:" (svref s 62) (svref s 63) (svref s 64)))
               (count-row "Finalizers:" (svref s 51))
               (format stream "Image:~%")
               (format stream "  ~22A~13:D bytes  (~:D segment, ~:D cold, ~:D tables)~%"
                       "Mapped:" (+ image-span image-cold-map image-tables-map)
                       image-span image-cold-map image-tables-map)
               (format stream "  ~22A~13:D bytes  (~:D objects, ~:D conses, ~:D cold)~%"
                       "Payload:" (+ image-data-bytes image-cold-bytes)
                       image-objects-bytes image-conses-bytes image-cold-bytes)
               (when (and census-ok (plusp image-data-bytes))
                 (format stream "  ~22A~13:D bytes  (~:D objects, ~:D unreachable)~%"
                         "Reachable:" image-bytes image-objs (max 0 (- image-data-bytes image-bytes))))
               (format stream "  ~22A~13:D bytes  (~:D / ~:D cards)~%"
                       "Dirty cards:" (* dirty-cards card-bytes) dirty-cards (svref s 32))
               (format stream "  ~22A~13@A        (~:D ~A)~%"
                       "Placement:" placement relocations
                       (plural relocations "relocation" "relocations"))
               (format stream "Runtime & GC:~%")
               (count-row "Threads:" (svref s 11))
               (stack-row "Register stack:" 36)
               (stack-row "Binding stack:" 39)
               (stack-row "Control stack:" 42)
               (format stream "  ~22A~13:D bytes  (~:D specials)~%"
                       "Thread-local storage:" (svref s 46) (svref s 45))
               (when (plusp (svref s 13))
                 (format stream "  ~22A~13:D bytes  (~:D ~A, ~A; ~:D compilations, ~:D evictions)~%"
                         "JIT cache:" (svref s 15) jit-blocks
                         (plural jit-blocks "block" "blocks")
                         (if (plusp (svref s 47)) "enabled" "disabled")
                         (svref s 48) (svref s 49)))
               (gc-rows)
               (when census-ok
                 (format stream "Objects by type:~%")
                 (format stream "  ~21A~13@A~15@A~14@A~15@A~%"
                         "Type" "Heap count" "Heap bytes" "Image count" "Image bytes")
                 (dolist (row rows)
                   (format stream "  ~21A~13:D~15:D~14:D~15:D~%"
                           (first row) (second row) (third row) (fourth row) (fifth row)))
                 (format stream "  ~21A~13:D~15:D~14:D~15:D~%"
                         "Total" heap-objs heap-bytes image-objs image-bytes))))))))
    (values)))

;;;; Functions

(defun function-lambda-list (function)
  "Return the lambda list of FUNCTION and true, or NIL and NIL if it is not
known. FUNCTION may be a function or the name of a function, a macro, or a
standard special operator.

For a special operator the lambda list describes its syntax, as in
(BINDINGS &BODY BODY) for LET. The lambda list of a macro is the one that its
DEFMACRO gave, and that of a generic function is the one that
GENERIC-FUNCTION-LAMBDA-LIST returns. Other functions find theirs in their
debug info, which a function compiled with a DEBUG quality of 0, or stripped
without debug info, does not have; a parameter there whose symbol the running
world lacks is an uninterned symbol of the same name."
  (let ((lambda-list (and (symbolp function) (%special-operator-lambda-list function))))
    (when lambda-list
      (return-from function-lambda-list (values (copy-list lambda-list) t))))
  (let ((function (named-function function)))
    (cond ((null function) (values nil nil))
          #-miser-no-clos
          ((typep function 'generic-function)
           (values (mop:generic-function-lambda-list function) t))
          (t (let ((info (function-debug-info function)))
               (cond ((and info (listp (fourth info))) (values (fourth info) t))
                     (t (values nil nil))))))))

(defun function-lambda-expression (function)
  "Return NIL for the unavailable lambda expression, T because Miser does not
record the original lexical environment, and the function's name or NIL."
  (check-type function function)
  ;; Even a bare template may have closed over a binding that was folded away.
  (values nil t (%function-name function)))

(defun %constant (template index)
  "Return constant INDEX of TEMPLATE; the constants follow its header and its
five slots."
  (%object-ref-x template (+ index 6)))

(defun %named-template (function)
  "Return the code template of FUNCTION or its current definition, if any."
  (let* ((function (named-function function))
         (code (%type-code function)))
    (cond ((= code +widetag-template+) function)
          ((= code +widetag-closure+) (%object-ref function ':closure ':template)))))

(defun %worker-template (template)
  "Return the split fixed-arity worker template of a general-entry TEMPLATE, or NIL."
  (when (and (> (%byte-length template) 0)
             (= (%byte-ref template 0) #.(target:opcode-encoding ':entry)))
    (let ((name (%object-ref template ':template ':name)))
      (when name
        (dotimes (i (%header-info template))
          (let ((constant (%constant template i)))
            (when (and (= (%type-code constant) +widetag-template+)
                       (not (eq constant template)))
              (let ((cname (%object-ref constant ':template ':name)))
                (when (and (consp cname) (eq (car cname) ':worker)
                           (equal (cdr cname) name))
                  (return constant))))))))))

(defun %template-calls (template calls)
  "Accumulate into CALLS the distinct symbols and SETF function cells called
directly by TEMPLATE."
  ;; Walk the bytecode in place. One byte per opcode suffices to skip other
  ;; instructions, even after stripping the compiler and its disassembler.
  (let ((sizes '#.(coerce (loop :for number :from 0
                                :for name := (target:opcode-name number)
                                :while name :collect (target:opcode-size name))
                          '(vector (unsigned-byte 8)))))
    (do ((pc 0)
         (end (%byte-length template)))
        ((= pc end) calls)
      (let* ((opcode (%byte-ref template pc))
             (index (case opcode
                      ((#.(target:opcode-encoding ':call-global)
                        #.(target:opcode-encoding ':tail-call-global))
                       (%byte-ref template (1+ pc)))
                      ((#.(target:opcode-encoding ':call-global-w)
                        #.(target:opcode-encoding ':tail-call-global-w))
                       (+ (%byte-ref template (1+ pc)) (ash (%byte-ref template (+ pc 2)) 8))))))
        (when index
          (pushnew (%constant template index) calls))
        (incf pc (%byte-ref sizes opcode))))))

(defun %global-calls (template)
  "Return the distinct symbols and SETF function cells called directly by TEMPLATE,
including its split fixed-arity worker if it has one."
  (let* ((calls (%template-calls template '()))
         (worker (%worker-template template)))
    (when worker
      (setq calls (%template-calls worker calls)))
    (nreverse calls)))

(defun %template-has-constant-p (template cell)
  (loop :for i :below (%header-info template)
        :thereis (eq cell (%constant template i))))

(defun function-callees (function)
  "List the global function names called directly by FUNCTION, each once
in order of first occurrence in the bytecode. FUNCTION may be a function
object or a name (a symbol or (SETF symbol)). A macro name denotes its
expander. An undefined name or a funcallable instance, including a generic
function, gives NIL.

Only global call instructions in this function's own code count, including
tail calls and calls to undefined names. This excludes mere references,
indirect calls, calls eliminated by inlining or direct self-calls, and calls
in separate local functions. No source or debug information is needed."
  (let ((template (%named-template function)))
    (when template
      (mapcar (lambda (cell)
                (if (symbolp cell) cell (copy-list (%object-ref cell ':function-cell ':name))))
              (%global-calls template)))))

(defun who-calls (name)
  "List the names of functions and macro expanders that directly call NAME,
a symbol or (SETF symbol), even if NAME is undefined. Search the current
definitions of symbols present in any package. Return each name once, in
unspecified order. See FUNCTION-CALLEES for which calls count and
DEFINITION-SOURCE for the location of a definition."
  (let ((cell (if (symbolp name) name
                  (or (get (%name-symbol name) 'setf-function-cell)
                      (return-from who-calls nil))))
        (callers '()))
    (flet ((visit (caller)
             (let ((template (%named-template caller)))
               ;; Skip templates without CELL. A literal or a function
               ;; reference can put it there without a call.
               (when (and template
                          (or (%template-has-constant-p template cell)
                              (let ((worker (%worker-template template)))
                                (and worker (%template-has-constant-p worker cell))))
                          (member cell (%global-calls template)))
                 (pushnew caller callers :test 'equal)))))
      (do-all-symbols (symbol callers)
        (visit symbol)
        (when (get symbol 'setf-function-cell)
          (visit (list 'setf symbol)))))))

(defun %bytecode (template)
  "Return a vector of the bytes of TEMPLATE's bytecode."
  (let* ((length (%byte-length template))
         (bytes (make-array length :element-type '(unsigned-byte 8))))
    (dotimes (i length bytes)
      (setf (aref bytes i) (%byte-ref template i)))))

(defun %print-instruction (instruction template stream)
  "Print INSTRUCTION, (offset opcode operand...) of TEMPLATE, on a line of
STREAM, with the constants that its operands name."
  (destructuring-bind (offset name &rest operands) instruction
    (format stream "~&~6D  ~A" offset (string-downcase (symbol-name name)))
    (mapc (lambda (kind operand)
            (format stream " ~D" operand)
            (when (member kind '(:const :const16))
              (format stream " ~S" (%constant template operand))))
          (target:opcode-operands name)
          operands)
    (terpri stream)))

(defun %disassemble (function stream)
  (let ((code (%type-code function))
        (*print-length* 8)
        (*print-level* 3))
    (cond ((= code +widetag-closure+)
           (format stream "~&; A closure over ~D values of:~%" (%header-info function))
           (%disassemble (%object-ref function ':closure ':template) stream))
          ((= code +widetag-funcallable-instance+)
           (format stream "~&; A funcallable instance that runs:~%")
           (%disassemble (%object-ref function ':funcallable-instance ':function) stream))
          (t (format stream "~&; ~S: a frame of ~D, ~D bytes of bytecode, ~D constants~%"
                     (%function-name function)
                     (%object-ref function ':template ':frame-size)
                     (%object-ref function ':template ':bytecode-length)
                     (%header-info function))
             ;; A stripped program without the compiler has no disassembler.
             (cond ((fboundp 'disassembler:decode)
                    (dolist (instruction (disassembler:decode (%bytecode function)))
                      (%print-instruction instruction function stream)))
                   (t (dotimes (i (%header-info function))
                        (format stream ";   ~D: ~S~%" i (%constant function i)))))
             (let ((worker (%worker-template function)))
               (when worker
                 (format stream "~&; Worker:~%")
                 (%disassemble worker stream)))))))

(defun disassemble (fn)
  "Print the code of FN, a function, a function name, or a lambda expression,
which is compiled first, to *STANDARD-OUTPUT*, and return NIL."
  (%disassemble (cond ((functionp fn) fn)
                      ((and (consp fn) (eq (car fn) 'lambda)) (compile nil fn))
                      (t (fdefinition fn)))
                *standard-output*)
  nil)

;;;; Dribble and ed

(defvar *dribble* nil
  "While DRIBBLE records, its file stream and the standard input and output it
replaced.")

(defun dribble (&optional pathname)
  "Record the input and output of the interactive session in the file PATHNAME,
appending to it; without PATHNAME, stop recording."
  (when *dribble*
    (destructuring-bind (file input output) *dribble*
      (setq *standard-input* input
            *standard-output* output
            *dribble* nil)
      (close file)))
  (when pathname
    (let ((file (open pathname :direction ':output :if-exists ':append
                               :if-does-not-exist ':create)))
      (setq *dribble* (list file *standard-input* *standard-output*)
            *standard-input* (make-echo-stream *standard-input* file)
            *standard-output* (make-broadcast-stream *standard-output* file))))
  (values))

(defun ed (&optional x)
  "Edit X, a pathname or a function name. Miser has no editor, so ED signals an
error."
  (error "Miser has no editor with which to edit ~S." x))
