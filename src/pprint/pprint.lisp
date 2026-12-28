(defpackage #:miser-internal/pprint/pprint
  (:use #:cl)
  (:import-from #:miser-internal/pprint/columns
                #:output-stream #:column-after-string #:stream-line-length #:tab-width)
  #+miser-xc-host (:shadow #:pprint-logical-block #:pprint-pop #:pprint-exit-if-list-exhausted)
  (:shadow #:pprint-newline #:pprint-indent #:pprint-tab
           #:pprint-fill #:pprint-linear #:pprint-tabular
           #:copy-pprint-dispatch #:set-pprint-dispatch #:pprint-dispatch)
  (:local-nicknames (#:prim #:miser-internal/kernel/primitives))
  #+miser-xc-host (:export #:pprint-logical-block #:pprint-pop #:pprint-exit-if-list-exhausted)
  (:export
   #:pprint-newline #:pprint-indent #:pprint-tab
   #:pprint-fill #:pprint-linear #:pprint-tabular
   #:copy-pprint-dispatch #:set-pprint-dispatch #:pprint-dispatch
   #:dispatch-table-p #:dispatch-table-entries
   #:call-with-logical-block #:block-check #:block-consumed #:block-pop
   #:write-object #:%plain-write #:pretty-stream-p #:stream-column #:call-with-output-column #:*contexts*)
  (:documentation
   "A buffered, portable pretty printer implementing CLHS 22.2.

Logical blocks use ordinary string output streams: flush text before each
layout event, record nested blocks, then lay out the document once. Bodies
are not replayed for layout. A bounded look-ahead measures a block or following fill
section against the available margin; one renderer handles every newline
style, by fitting sections.
Only active logical blocks allocate buffers; there is no resident cache.

STREAM-COLUMN and STREAM-LINE-LENGTH return a nonnegative column or a
positive line length, or NIL when unknown. Defaults are column zero and a 72-column right margin when
layout needs a definite value. Captured streams also answer column queries
by measuring their pending document. The protocol is independent of Gray
stream classes and uses only standard character-stream operations.

Ordinary and pretty output share the kernel printer's label table.
With *PRINT-CIRCLE*, the kernel scans
the actual output before emitting it, honoring abbreviation and user printers.
The host-only layout checks run without the target printer or streams."))

(in-package #:miser-internal/pprint/pprint)

(defvar *contexts* '())
(defvar *depth* 0)
(defvar *checked-object* nil)
(defvar *checked-tail* nil)
(prim:%proclaim-special '*print-right-margin*)
(prim:%proclaim-special '*print-miser-width*)
(prim:%proclaim-special '*print-lines*)
(unless (boundp '*print-right-margin*) (set '*print-right-margin* nil))
(unless (boundp '*print-miser-width*) (set '*print-miser-width* 40))
(unless (boundp '*print-lines*) (set '*print-lines* nil))

(defstruct (document (:constructor %document (prefix suffix per-line-p events)))
  prefix suffix per-line-p events)

(defstruct (context (:constructor %context (stream remaining escape)))
  stream remaining escape
  (count 0)
  (circle-count 0)
  (events '())
  (tracking-p nil)
  (column 0))

(defstruct (dispatch-table (:constructor %dispatch-table (&optional entries)))
  (entries '()))

(defstruct (frame (:constructor %frame (start prefix-start prefix suffix broken-p miser-p)))
  start prefix-start prefix suffix broken-p miser-p
  (indent 0)
  (section 0)
  (line 0))

(defun %context-for (stream)
  (find stream *contexts* :key 'context-stream :test 'eq))

(defun pretty-stream-p (stream)
  "Return true if STREAM is a dynamically active buffered pretty stream."
  (let ((context (%context-for (output-stream stream))))
    (and context (not (context-tracking-p context)))))

(defun %flush-context (context)
  (let ((text (get-output-stream-string (context-stream context))))
    (unless (zerop (length text))
      (when (context-tracking-p context)
        (setf (context-column context) (column-after-string (context-column context) text)))
      (push text (context-events context)))))

(defun stream-column (stream)
  "Return STREAM's current column when known, including buffered flat output."
  (let* ((stream (output-stream stream))
         (context (%context-for stream)))
    (cond
      (context
       (%flush-context context)
       (cond ((context-tracking-p context) (context-column context))
             (t (%flat-column (reverse (context-events context)) 0 0 most-positive-fixnum nil))))
      #-miser-xc-host
      (t
       (let ((column (miser-internal/streams/streams:stream-column stream)))
         (unless (or (null column) (and (integerp column) (not (minusp column))))
           (error "Invalid stream column: ~S." column))
         column)))))

(defun call-with-output-column (stream column function)
  "Call FUNCTION with a stream whose column is tracked, initially COLUMN.
Keep existing pretty streams intact. Buffer otherwise untracked output and
flush it to STREAM on exit, including a nonlocal exit."
  (cond
    ((or (stream-column stream) (pretty-stream-p stream)) (funcall function stream))
    (t
     (let* ((buffer (make-string-output-stream))
            (context (%context buffer nil nil))
            (*contexts* (cons context *contexts*)))
       (setf (context-tracking-p context) t
             (context-column context) column)
       (unwind-protect (funcall function buffer)
         (%flush-context context)
         (dolist (text (nreverse (context-events context)))
           (write-string text stream)))))))

(defun %event (stream event)
  (let ((context (%context-for (output-stream stream))))
    (when (and context (not (context-tracking-p context)) *print-pretty*)
      (%flush-context context)
      (push event (context-events context))))
  nil)

(defun pprint-newline (kind &optional stream)
  "Request a :LINEAR, :FILL, :MISER, or :MANDATORY newline on a pretty STREAM."
  (unless (member kind '(:linear :fill :miser :mandatory))
    (error 'type-error :datum kind :expected-type '(member :linear :fill :miser :mandatory)))
  (%event stream (list ':newline kind)))

(defun pprint-indent (relative-to n &optional stream)
  "Set indentation N ems from :BLOCK or :CURRENT in the innermost logical block."
  (unless (member relative-to '(:block :current))
    (error "Invalid pretty indentation origin: ~S." relative-to))
  (unless (realp n) (error 'type-error :datum n :expected-type 'real))
  (%event stream (list ':indent relative-to (round n))))

(defun pprint-tab (kind colnum colinc &optional stream)
  "Insert a :LINE, :SECTION, :LINE-RELATIVE, or :SECTION-RELATIVE tab."
  (unless (member kind '(:line :section :line-relative :section-relative))
    (error "Invalid pretty tab kind: ~S." kind))
  (dolist (number (list colnum colinc))
    (unless (and (integerp number) (not (minusp number)))
      (error 'type-error :datum number :expected-type '(integer 0 *))))
  (%event stream (list ':tab kind colnum colinc)))

(defun %flat-column (events column section margin section-only-p &optional (end-padding 0))
  "Measure flat EVENTS up to MARGIN, or return NIL at an unavoidable break."
  (let ((pending 0))
    (dolist (event events (and (<= (+ column end-padding) margin) column))
      (cond
        ((stringp event)
         (when (find #\Newline event) (return nil))
         (incf column (length event))
         (let ((last (position-if (lambda (c) (char/= c #\Space)) event :from-end t)))
           (setq pending (if last (- (length event) last 1) (+ pending (length event))))))
        ((document-p event)
         (incf column (length (document-prefix event)))
         (setq column (%flat-column (document-events event) column column margin nil
                                    (length (document-suffix event))))
         (unless column (return nil))
         (incf column (length (document-suffix event)))
         (setq pending 0))
        (t
         (case (first event)
           ((:newline)
            (when (eq (second event) ':mandatory) (return nil))
            (when section-only-p (return (values (and (<= column margin) column) t)))
            (setq section column))
           ((:tab)
            (let ((width (tab-width (second event) (third event) (fourth event)
                                    column section)))
              (incf column width)
              (incf pending width))))))
      (when (> (- column pending) margin) (return nil)))))

;;;; Rendering

(defvar *render-stream*)
(defvar *render-column*)
(defvar *render-margin*)
(defvar *render-line*)
(defvar *pending-spaces*)
(defvar *frames*)
(defvar *render-exit*)

(defun %section-column (events column section suffix continuations whole-block-p)
  (multiple-value-bind (end boundary-p)
      (%flat-column events column section *render-margin* (not whole-block-p))
    (unless end (return-from %section-column nil))
    (when boundary-p (return-from %section-column end))
    (incf end (length suffix))
    (when (> end *render-margin*) (return-from %section-column nil))
    (dolist (continuation continuations (and (<= end *render-margin*) end))
      (multiple-value-bind (next boundary-p)
          (%flat-column (first continuation) end (third continuation) *render-margin* t)
        (unless next (return-from %section-column nil))
        (when boundary-p (return-from %section-column next))
        (setq end (+ next (length (second continuation))))
        (when (> end *render-margin*) (return-from %section-column nil))))))

(defun %flush-spaces ()
  (dotimes (i *pending-spaces*) (write-char #\Space *render-stream*))
  (setq *pending-spaces* 0))

(defun %put-character (character)
  (cond ((char= character #\Space)
         (incf *pending-spaces*)
         (incf *render-column*))
        (t
         (%flush-spaces)
         (write-char character *render-stream*)
         (incf *render-column*))))

(defun %put-string (text)
  (loop :for character :across text :do (%put-character character)))

(defun %spaces-to (column)
  (dotimes (i (max 0 (- column *render-column*))) (%put-character #\Space)))

(defun %line-limit ()
  (when (and (not *print-readably*) *print-lines* (>= *render-line* *print-lines*))
    (setq *pending-spaces* 0)
    (write-string " .." *render-stream*)
    (dolist (frame *frames*)
      (write-string (frame-suffix frame) *render-stream*))
    (throw *render-exit* nil)))

(defun %new-line (frame conditional-p)
  (%line-limit)
  (cond (conditional-p (setq *pending-spaces* 0))
        (t (%flush-spaces)))
  (write-char #\Newline *render-stream*)
  (incf *render-line*)
  (setq *render-column* 0)
  (dolist (outer (reverse *frames*))
    (when (frame-prefix outer)
      (%spaces-to (frame-prefix-start outer))
      (%put-string (frame-prefix outer))))
  (when conditional-p (%spaces-to (frame-indent frame)))
  (setf (frame-section frame) *render-column*))

(defun %render-text (text frame)
  (loop :for character :across text
        :do (cond ((char= character #\Newline) (%new-line frame nil))
                  (t (%put-character character)))))

(defun %render-document (document &optional continuations)
  (let ((prefix-start *render-column*))
    (%put-string (document-prefix document))
    (let* ((start *render-column*)
           (events (document-events document))
           (flat (%section-column events start start (document-suffix document)
                                  continuations t))
           (frame (%frame start prefix-start
                          (and (document-per-line-p document) (document-prefix document))
                          (document-suffix document)
                          (null flat)
                          (and *print-miser-width*
                               (<= (- *render-margin* start) *print-miser-width*))))
           (*frames* (cons frame *frames*)))
      (setf (frame-indent frame) start
            (frame-section frame) start
            (frame-line frame) *render-line*)
      (loop :for tail :on events
            :for event := (car tail)
            :do
               (cond
                 ((stringp event) (%render-text event frame))
                 ((document-p event)
                  (%render-document event
                                    (cons (list (cdr tail) (document-suffix document)
                                                (frame-section frame))
                                          continuations)))
                 (t
                  (case (first event)
                    ((:newline)
                     (let ((take-p
                             (case (second event)
                               ((:mandatory) t)
                               ((:linear) (frame-broken-p frame))
                               ((:miser) (and (frame-miser-p frame) (frame-broken-p frame)))
                               ((:fill)
                                (or (and (frame-miser-p frame) (frame-broken-p frame))
                                    (> *render-line* (frame-line frame))
                                    (null (%section-column
                                           (cdr tail) *render-column* *render-column*
                                           (document-suffix document) continuations nil)))))))
                       (when take-p (%new-line frame t))
                       (setf (frame-section frame) *render-column*
                             (frame-line frame) *render-line*)))
                    ((:indent)
                     (unless (frame-miser-p frame)
                       (setf (frame-indent frame)
                             (max 0 (+ (if (eq (second event) ':block) start *render-column*)
                                       (third event))))))
                    ((:tab)
                     (let ((spaces (tab-width (second event) (third event) (fourth event)
                                              *render-column* (frame-section frame))))
                       (dotimes (i spaces) (%put-character #\Space))))))))
      (%put-string (document-suffix document)))))

(defun %render (document stream)
  (let* ((*render-stream* stream)
         (*render-column* (or (stream-column stream) 0))
         (*render-margin* (or *print-right-margin* (stream-line-length stream) 72))
         (*render-line* 1)
         (*pending-spaces* 0)
         (*frames* '())
         (*render-exit* (list nil)))
    (catch *render-exit* (%render-document document))
    (%flush-spaces)))

;;;; List abbreviation and circularity

(defun block-check (state)
  "Check STATE before an argument is popped, abbreviating and exiting if needed."
  (let ((remaining (context-remaining state))
        (stream (context-stream state)))
    (cond
      ((and remaining (atom remaining))
       (write-string ". " stream)
       (write-object remaining stream)
       (throw (context-escape state) nil))
      ((and (not *print-readably*) *print-length*
             (>= (context-count state) *print-length*))
       (write-string "..." stream)
       (throw (context-escape state) nil))
      #-miser-xc-host
      ((and *print-circle* (consp remaining) (> (context-count state) (context-circle-count state)))
       ;; FORMAT may recheck or rewind its argument cursor.
       (setf (context-circle-count state) (context-count state))
       (when (miser-internal/kernel/printer:circle-tail-p remaining)
         (write-string ". " stream)
         (write-object remaining stream)
         (throw (context-escape state) nil)))))
  nil)

(defun block-consumed (state remaining &optional count)
  "Tell STATE that an argument was consumed; COUNT optionally restores a cursor."
  (setf (context-remaining state) remaining
        (context-count state) (or count (1+ (context-count state))))
  nil)

(defun block-pop (state)
  "Pop STATE's next object, enforcing length, dotted-tail, and circle abbreviation."
  (block-check state)
  (let ((remaining (context-remaining state)))
    (block-consumed state (cdr remaining))
    (car remaining)))

(defun %block-exit (state)
  (when (null (context-remaining state))
    (throw (context-escape state) nil))
  nil)

(defun %call-with-logical-block (stream object function prefix suffix per-line-prefix-p)
  (let ((parent (%context-for stream))
        (checked-p (and object (eq object *checked-object*))))
    (cond
      ((and object (atom object))
       (cond (checked-p (%plain-write stream object))
             (t (write-object object stream))))
      ((and (not *print-readably*) *print-level* (>= *depth* *print-level*))
       (write-char #\# stream))
      #-miser-xc-host
      ((and object (not checked-p) (not (miser-internal/kernel/printer:circle-check object stream)))
       nil)
      (t
       (when checked-p (setq *checked-object* nil))
       (let* ((buffer (make-string-output-stream))
              (state (%context buffer object (list nil)))
              (*contexts* (cons state *contexts*))
              (*depth* (1+ *depth*)))
         (when (and *checked-tail* (eq *checked-tail* (cdr object)))
           ;; Quote abbreviation already checked the first tail.
           (setf (context-circle-count state) 1)
           (setq *checked-tail* nil))
         (unwind-protect
              (catch (context-escape state) (funcall function buffer state))
           (%flush-context state)
           (let ((document (%document prefix suffix per-line-prefix-p
                                      (nreverse (context-events state)))))
             (cond ((and parent (not (context-tracking-p parent)))
                    (%flush-context parent)
                    (push document (context-events parent)))
                   (t (%render document stream)))))))))
  nil)

(defun call-with-logical-block (stream object function &key (prefix "") (suffix "")
                                                        per-line-prefix-p)
  "Call FUNCTION with a buffered stream and list-pop state for OBJECT.
Emit PREFIX/SUFFIX and arrange the captured output on STREAM. When
PER-LINE-PREFIX-P is true, PREFIX is repeated after every newline."
  (dolist (string (list prefix suffix))
    (unless (stringp string) (error 'type-error :datum string :expected-type 'string)))
  (let ((stream (output-stream stream)))
    (cond
      #-miser-xc-host
      (*print-circle*
       (miser-internal/kernel/printer:call-with-circle-detection
        (lambda (stream)
          (%call-with-logical-block stream object function prefix suffix per-line-prefix-p))
        stream))
      (t (%call-with-logical-block stream object function prefix suffix per-line-prefix-p))))
  nil)

;;;; Lexical interface

(defun %expand-block (spec body pop-name exit-name)
  (destructuring-bind (stream object &rest options) spec
    (let ((prefix-p nil)
          (per-line-p nil)
          (prefix "")
          (suffix "")
          (state (gensym "BLOCK"))
          (buffer (gensym "STREAM"))
          (variable (case stream
                      ((nil) '*standard-output*)
                      ((t) '*terminal-io*)
                      (otherwise stream))))
      (unless (symbolp variable) (error "A pprint stream variable must be a symbol."))
      (loop :while options
            :do (let ((key (pop options)))
                  (unless options (error "Missing pprint logical block option value."))
                  (let ((value (pop options)))
                    (case key
                      ((:prefix) (setq prefix-p t prefix value))
                      ((:per-line-prefix) (setq per-line-p t prefix value))
                      ((:suffix) (setq suffix value))
                      (otherwise (error "Unknown pprint logical block option: ~S." key))))))
      (when (and prefix-p per-line-p) (error "Pprint block prefix options are exclusive."))
      `(call-with-logical-block
        ,variable ,object
        (lambda (,buffer ,state)
          (declare (ignorable ,state))
          (let ((,variable ,buffer))
            (declare (ignorable ,variable))
            (macrolet ((,pop-name () '(block-pop ,state))
                       (,exit-name () '(%block-exit ,state)))
              ,@body)))
        :prefix ,prefix :suffix ,suffix :per-line-prefix-p ,per-line-p))))

#+miser-xc-host
(defmacro pprint-logical-block (spec &body body)
  "Group output into a logical block, with lexical pop and list-exhaustion macros."
  (%expand-block spec body 'pprint-pop 'pprint-exit-if-list-exhausted))

;;;; Dispatch and standard printers

(defun %plain-write (stream object)
  "Print OBJECT on STREAM without pretty dispatch and return OBJECT. A pretty
printer can delegate to PRINT-OBJECT after WRITE-OBJECT checked for sharing."
  (let ((*print-pretty* nil))
    #+miser-xc-host (write object :stream stream)
    #-miser-xc-host
    (cond
      ((and object (eq object *checked-object*))
       (setq *checked-object* nil)
       (miser-internal/kernel/printer:output-ugly-object object stream)
       object)
      (t (miser-internal/kernel/printer:output-object object stream)))))

(defvar *standard-dispatch* (%dispatch-table))
#+miser-xc-host
(defvar *default-dispatch* nil)

(defun %table (table)
  (cond ((null table) *standard-dispatch*)
        ((dispatch-table-p table) table)
        #+miser-xc-host ((eq table *print-pprint-dispatch*) *default-dispatch*)
        (t (error 'type-error :datum table :expected-type 'dispatch-table))))

(defun copy-pprint-dispatch (&optional (table *print-pprint-dispatch*))
  "Copy TABLE, or the initial dispatch table when TABLE is NIL."
  (%dispatch-table (mapcar 'copy-list (dispatch-table-entries (%table table)))))

(defun %set-pprint-dispatch (type-specifier function priority table)
  (setf (dispatch-table-entries table)
        (remove type-specifier (dispatch-table-entries table) :key 'first :test 'equal))
  (when function
    (push (list type-specifier function priority) (dispatch-table-entries table))))

(defun set-pprint-dispatch (type-specifier function &optional (priority 0)
                                                            (table *print-pprint-dispatch*))
  "Install FUNCTION for TYPE-SPECIFIER at PRIORITY, or remove it when FUNCTION is NIL.
The standard dispatch table cannot be changed."
  (unless (realp priority) (error 'type-error :datum priority :expected-type 'real))
  (when (null table) (error 'type-error :datum table :expected-type 'dispatch-table))
  (let ((table (%table table)))
    (when (eq table *standard-dispatch*)
      (error "The standard pprint dispatch table cannot be changed."))
    (%set-pprint-dispatch type-specifier function priority table))
  nil)

(defun pprint-dispatch (object &optional (table *print-pprint-dispatch*))
  "Return the highest-priority printer matching OBJECT, and whether an entry matched."
  (let ((best nil))
    (dolist (entry (dispatch-table-entries (%table table)))
      (when (and (or (null best) (> (third entry) (third best)))
                 (typep object (first entry)))
        (setq best entry)))
    (cond (best (values (second best) t))
          (t (values '%plain-write nil)))))

(defun write-object (object stream &optional checked-p)
  "Write OBJECT through the active pretty dispatch table, preserving printer controls.
The kernel passes CHECKED-P when it has already checked OBJECT for circularity."
  #-miser-xc-host
  (unless checked-p (return-from write-object (miser-internal/kernel/printer:output-object object stream)))
  (let ((*checked-object* (and checked-p object)))
    (cond (*print-pretty* (funcall (pprint-dispatch object) stream object))
          (t (%plain-write stream object))))
  object)

(defun %pprint-list (stream object colon-p kind &optional tabsize)
  (call-with-logical-block
   stream object
   (lambda (stream state)
     (loop
       (%block-exit state)
       (write-object (block-pop state) stream)
       (%block-exit state)
       (write-char #\Space stream)
       (when tabsize (pprint-tab ':section-relative 0 tabsize stream))
       (pprint-newline kind stream)))
   :prefix (if colon-p "(" "") :suffix (if colon-p ")" "")))

(defun pprint-fill (stream object &optional (colon-p t) atsign-p)
  "Print OBJECT as a fill-style list, with parentheses when COLON-P is true."
  (declare (ignore atsign-p))
  (%pprint-list stream object colon-p ':fill))

(defun pprint-linear (stream object &optional (colon-p t) atsign-p)
  "Print OBJECT as a linear-style list, with parentheses when COLON-P is true."
  (declare (ignore atsign-p))
  (%pprint-list stream object colon-p ':linear))

(defun pprint-tabular (stream object &optional (colon-p t) atsign-p (tabsize 16))
  "Print OBJECT in fill-style tabular columns of TABSIZE ems."
  (declare (ignore atsign-p))
  (%pprint-list stream object colon-p ':fill (or tabsize 16)))

(defun %pprint-quote (stream object)
  (let ((tail-visible-p (or *print-readably* (null *print-length*) (> *print-length* 1))))
    (cond
      ((and (not *print-readably*) *print-level* (>= *depth* *print-level*))
       (write-char #\# stream))
      ((and (consp (cdr object)) (null (cddr object))
            #-miser-xc-host (or (not tail-visible-p) (not (miser-internal/kernel/printer:circle-tail-p (cdr object)))))
       (let ((*checked-tail* (and tail-visible-p (cdr object))))
         (call-with-logical-block
          stream object
          (lambda (stream state)
            (block-pop state)
            (write-object (block-pop state) stream))
          :prefix (if (eq (car object) 'quote) "'" "#'"))))
      (t (pprint-fill stream object)))))

(defun %pprint-vector (stream object)
  (cond
    ((and (not *print-array*) (not *print-readably*)) (%plain-write stream object))
    ((and (not *print-readably*) *print-level* (>= *depth* *print-level*))
     (write-char #\# stream))
    ((not (eq (array-element-type object) t)) (%plain-write stream object))
    (t
     (call-with-logical-block
      stream nil
      (lambda (stream state)
        (dotimes (i (length object))
          (when (plusp i)
            (write-char #\Space stream)
            (pprint-newline ':fill stream))
          (block-pop state)
          (write-object (aref object i) stream)))
      :prefix "#(" :suffix ")"))))

(defun %pprint-call (stream object)
  (call-with-logical-block
   stream object
   (lambda (stream state)
     (write-object (block-pop state) stream)
     (%block-exit state)
     (write-char #\Space stream)
     (pprint-indent ':current 0 stream)
     (loop
       (write-object (block-pop state) stream)
       (%block-exit state)
       (write-char #\Space stream)
       (pprint-newline ':fill stream)))
   :prefix "(" :suffix ")"))

(defun %pprint-code (stream object)
  (let* ((operator (car object))
         (head-count (cond ((member operator '(defun cl:defmacro defmethod cl:deftype
                                               multiple-value-bind destructuring-bind do do*)) 3)
                           ((member operator '(let let* lambda when unless if
                                               case ecase ccase block catch prog prog*
                                               flet labels macrolet symbol-macrolet
                                               with-open-file with-open-stream
                                               unwind-protect dolist dotimes)) 2)
                           (t 1))))
    (call-with-logical-block
     stream object
     (lambda (stream state)
       (dotimes (i head-count)
         (%block-exit state)
         (when (plusp i) (write-char #\Space stream))
         (write-object (block-pop state) stream))
       (pprint-indent ':block 1 stream)
       (loop
         (%block-exit state)
         (write-char #\Space stream)
         (pprint-newline ':linear stream)
         (write-object (block-pop state) stream)))
     :prefix "(" :suffix ")")))

(%set-pprint-dispatch 'cons 'pprint-fill -10 *standard-dispatch*)
(%set-pprint-dispatch '(and vector (not string)) '%pprint-vector -10 *standard-dispatch*)
(%set-pprint-dispatch '(cons symbol) '%pprint-call -9 *standard-dispatch*)
(%set-pprint-dispatch '(cons (member quote function)) '%pprint-quote -5 *standard-dispatch*)
(%set-pprint-dispatch
 '(cons (member defun cl:defmacro defmethod defgeneric cl:deftype cl:defstruct defclass
                let let* lambda when unless if cond case ecase ccase block catch
                flet labels macrolet symbol-macrolet with-open-file with-open-stream
                unwind-protect dolist dotimes do do* loop tagbody progn prog1 prog2 prog prog*
                setq setf and or multiple-value-bind destructuring-bind))
 '%pprint-code -5 *standard-dispatch*)
(prim:%proclaim-special '*print-pprint-dispatch*)
#+miser-xc-host
(setq *default-dispatch* (copy-pprint-dispatch nil))
#-miser-xc-host
(progn
  (setq miser-internal/kernel/printer:*standard-pprint-dispatch* *standard-dispatch*)
  (when (or (not (boundp '*print-pprint-dispatch*)) (null *print-pprint-dispatch*))
    (set '*print-pprint-dispatch* (copy-pprint-dispatch nil))))

;;;; COMMON-LISP entry points, recorded without modifying the host CL package.

(defmacro cl:pprint-logical-block (spec &body body)
  "Group output into a logical block with lexical list traversal operations."
  (%expand-block spec body 'cl:pprint-pop 'cl:pprint-exit-if-list-exhausted))

(defmacro cl:pprint-pop ()
  "Pop an object in the lexically enclosing logical block."
  (error "PPRINT-POP requires a lexical PPRINT-LOGICAL-BLOCK."))

(defmacro cl:pprint-exit-if-list-exhausted ()
  "Exit the lexically enclosing logical block if its list is exhausted."
  (error "PPRINT-EXIT-IF-LIST-EXHAUSTED requires a lexical logical block."))

#-miser-xc-host
(progn
  (prim:%defun 'cl:pprint-newline #'pprint-newline)
  (prim:%defun 'cl:pprint-indent #'pprint-indent)
  (prim:%defun 'cl:pprint-tab #'pprint-tab)
  (prim:%defun 'cl:pprint-fill #'pprint-fill)
  (prim:%defun 'cl:pprint-linear #'pprint-linear)
  (prim:%defun 'cl:pprint-tabular #'pprint-tabular)
  (prim:%defun 'cl:copy-pprint-dispatch #'copy-pprint-dispatch)
  (prim:%defun 'cl:set-pprint-dispatch #'set-pprint-dispatch)
  (prim:%defun 'cl:pprint-dispatch #'pprint-dispatch))
