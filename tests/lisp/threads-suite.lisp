(defpackage #:miser-internal/tests/lisp/threads-suite
  (:use #:cl #:miser-internal/tests/lisp/harness)
  (:local-nicknames (#:mt #:miser-thread))
  (:export #:run-thread-suite)
  (:documentation "Runtime test suite for the on-demand MISER-THREAD module."))

(in-package #:miser-internal/tests/lisp/threads-suite)

(defvar *special* ':global
  "A special variable for the tests.")

(miser-ext:defglobal **shared-global** 0
  "A global variable shared by all threads.")

(defun register-garbage (box)
  (miser-ext:finalize (list 1 2 3) (lambda () (setf (car box) ':finalized)))
  nil)

(defun %finalized-when-dropped-p (holder dropped ran)
  ;; A function of its own, so that its frame is gone at the next collection.
  (loop :for i :below (length holder)
        :always (cond ((svref dropped i)
                       (and (null (svref holder i)) (eql (svref ran i) 1)))
                      (t
                       (and (eql (svref ran i) 0)
                            (equal (svref holder i) (list i (list 'content i))))))))

(defun %finalize-in-threads (threads count)
  "Threads give an old vector new objects with finalizers, and drop every other
one. Each finalizer must run once, and only after its object is dropped."
  (let* ((size (* threads count))
         (holder (make-array size :initial-element nil))
         (dropped (make-array size :initial-element nil))
         (ran (make-array size :initial-element 0))
         (early (list nil)))
    (flet ((work (thread)
             (loop :for i :from (* thread count) :below (* (1+ thread) count)
                   :do (let ((i i))
                         (setf (svref holder i)
                               (miser-ext:finalize (list i (list 'content i))
                                                   (lambda ()
                                                     (unless (svref dropped i) (setf (car early) i))
                                                     (incf (svref ran i))))))
                       (make-array 2000 :initial-element i)
                       ;; Drop one that may be old by now.
                       (let ((j (- i 100)))
                         (when (and (>= j (* thread count)) (oddp j))
                           (setf (svref dropped j) t
                                 (svref holder j) nil))))))
      (miser-ext:gc)
      (mapc #'mt:join-thread
            (loop :for thread :below threads
                  :collect (mt:make-thread #'work :arguments (list thread))))
      (miser-ext:gc)
      (check (null (car early)))
      (check (%finalized-when-dropped-p holder dropped ran))
      ;; The others die now, most of them old.
      (fill dropped t)
      (fill holder nil)
      (miser-ext:gc)
      (check (equal (loop :for n :across ran :for i :from 0 :unless (eql n 1) :collect (cons i n)) '()))
      (check (null (car early))))))

(defstruct (atomic-box (:constructor make-atomic-box (count)))
  count
  (fixed 0 :read-only t))

(defstruct (atomic-sub-box (:include atomic-box) (:constructor make-atomic-sub-box (count))))

(defvar *atomic-count* 0)

(defvar *published-cons* (cons 0 0))
(defvar *publish-stop* nil)

(defstruct (published-pair (:constructor make-published-pair (left right)))
  left
  right)

(defun %publish-objects (holder count)
  (declare (type simple-vector holder) (type fixnum count) (optimize (speed 3)))
  (loop :for i fixnum :from 1 :to count
        :do (setf (symbol-value '*published-cons*) (cons i (- i))
                  (svref holder 0) (vector i (1+ i))
                  (svref holder 1) (make-published-pair i (- i)))
            (when (zerop (logand i 255))
              (make-array 64 :element-type '(unsigned-byte 8) :initial-element 255))))

(defun %read-published-objects (holder)
  (declare (type simple-vector holder) (optimize (speed 3)))
  (let ((last-cons 0)
        (last-vec 0)
        (last-pair 0)
        (bad nil))
    (declare (type fixnum last-cons last-vec last-pair))
    (loop :until *publish-stop*
          :do (let ((c (symbol-value '*published-cons*))
                    (v (svref holder 0))
                    (p (svref holder 1)))
                (cond ((and (consp c)
                            (typep (car c) 'fixnum)
                            (eql (cdr c) (- (car c)))
                            (>= (car c) last-cons))
                       (setq last-cons (car c)))
                      (t (unless bad (setq bad (list ':cons last-cons c)))))
                (cond ((and (simple-vector-p v)
                            (= (length v) 2)
                            (typep (svref v 0) 'fixnum)
                            (eql (svref v 1) (1+ (svref v 0)))
                            (>= (svref v 0) last-vec))
                       (setq last-vec (svref v 0)))
                      (t (unless bad (setq bad (list ':vector last-vec v)))))
                (cond ((and (published-pair-p p)
                            (typep (published-pair-left p) 'fixnum)
                            (eql (published-pair-right p) (- (published-pair-left p)))
                            (>= (published-pair-left p) last-pair))
                       (setq last-pair (published-pair-left p)))
                      (t (unless bad (setq bad (list ':pair last-pair p)))))))
    bad))

(defun %seed-publication-holes ()
  (loop :for i :below 1024
        :collect (list (vector i (- i))
                       (make-array 32 :element-type '(unsigned-byte 64)
                                      :initial-element #xdeadbeef00000001)))
  nil)

(defun %check-object-publication ()
  ;; Populate and sweep holes with dead pointers and raw bytes before testing.
  (%seed-publication-holes)
  (miser-ext:gc :full t)
  (dolist (inhibit '(nil t))
    (let ((holder (vector (vector 0 1) (make-published-pair 0 0))))
      (setf (symbol-value '*published-cons*) (cons 0 0)
            (symbol-value '*publish-stop*) nil)
      (let ((reader (mt:make-thread
                     (lambda ()
                       (cond (inhibit (miser-jit:without-jit (%read-published-objects holder)))
                             (t (%read-published-objects holder)))))))
        (unwind-protect
             (cond (inhibit (miser-jit:without-jit (%publish-objects holder 40000)))
                   (t (%publish-objects holder 200000)))
          (setf (symbol-value '*publish-stop*) t))
        (check (null (mt:join-thread reader))))))
  ;; Cold call-site caches shared across threads creating thread-local instances.
  (let* ((class-name (gensym "PUBLISHED-ITEM"))
         (work (progn
                 (eval `(defclass ,class-name ()
                          ((left :initarg :left)
                           (right :initarg :right))))
                 (compile nil
                          `(lambda (start count)
                             (loop :for i :from start :below (+ start count)
                                   :for item := (make-instance ',class-name :left i :right (- i))
                                   :always (and (typep item ',class-name)
                                                (eql (slot-value item 'left) i)
                                                (eql (slot-value item 'right) (- i))))))))
         (ready (mt:make-semaphore))
         (go (mt:make-semaphore))
         (threads (loop :for k :below 4
                        :collect (mt:make-thread
                                  (lambda (offset)
                                    (mt:signal-semaphore ready)
                                    (mt:wait-on-semaphore go)
                                    (funcall work offset 2000))
                                  :arguments (list (* k 2000))))))
    (dotimes (i 4) (mt:wait-on-semaphore ready))
    (mt:signal-semaphore go 4)
    (dolist (thread threads)
      (check (eq (mt:join-thread thread) t))))
  ;; Sibling-word ordering across VECTOR-PUSH: acquiring FILL-POINTER via
  ;; OBJECT-REF orders the read of the newly pushed element after its store.
  (let ((vec (make-array 8000 :fill-pointer 0 :initial-element nil)))
    (setf (symbol-value '*publish-stop*) nil)
    (let ((readers (loop :for inhibit :in '(nil t)
                         :collect (mt:make-thread
                                   (lambda (no-jit)
                                     (flet ((scan ()
                                              (loop :until *publish-stop*
                                                    :always (let ((fp (fill-pointer vec)))
                                                              (or (zerop fp)
                                                                  (eql (aref vec (1- fp)) fp))))))
                                       (cond (no-jit (miser-jit:without-jit (scan)))
                                             (t (scan)))))
                                   :arguments (list inhibit)))))
      (unwind-protect
           (loop :for i :from 1 :to 8000
                 :do (vector-push i vec))
        (setf (symbol-value '*publish-stop*) t))
      (dolist (reader readers)
        (check (eq (mt:join-thread reader) t)))))
  ;; Concurrent ASCII->indirect and multi-byte string mutations while reading
  ;; characters, copying ranges, and snapshotting UTF-8 bytes.
  (let* ((allowed (list #\a #\b (code-char 233) (code-char #x03BB) (code-char #x1F600)))
         (strings (coerce (loop :for i :below 32
                                :collect (make-string 24 :initial-element
                                                      (cond ((evenp i) #\a)
                                                            (t (code-char 233)))))
                          'simple-vector))
         (views (coerce (loop :for i :below 32
                              :collect (make-array 24 :element-type 'character
                                                      :displaced-to (svref strings i)))
                        'simple-vector)))
    (setf (symbol-value '*publish-stop*) nil)
    (let ((readers (loop :for inhibit :in '(nil t)
                         :collect (mt:make-thread
                                   (lambda (no-jit)
                                     (let ((buf (make-array 24)))
                                       (labels ((valid-char-p (ch)
                                                  (and (member ch allowed) t))
                                                (scan ()
                                                (loop :until *publish-stop*
                                                      :always (loop :for k fixnum :below (length strings)
                                                                    :for s := (svref strings k)
                                                                    :always (and (loop :for j fixnum :below 24
                                                                                       :always (valid-char-p (schar s j)))
                                                                                 (progn
                                                                                   (replace buf s)
                                                                                   (every #'valid-char-p buf))
                                                                                 (let ((copy (subseq s 0 24)))
                                                                                   (loop :for j fixnum :below 24
                                                                                         :always (valid-char-p (schar copy j))))
                                                                                 (progn
                                                                                   (ignore-errors (string= (svref views k) s))
                                                                                   t))))))
                                         (cond (no-jit (miser-jit:without-jit (scan)))
                                               (t (scan))))))
                                   :arguments (list inhibit))))
          (writers (loop :for w :below 2
                         :collect (mt:make-thread
                                   (lambda (seed)
                                     (dotimes (round 400 t)
                                       (let* ((s (svref strings (logand (+ seed round) 31)))
                                              (pos (mod (+ seed (* round 7)) 24))
                                              (ch (case (logand (+ seed round) 3)
                                                    (0 (code-char 233))
                                                    (1 (code-char #x1F600))
                                                    (2 #\b)
                                                    (otherwise (code-char #x03BB)))))
                                         (setf (schar s pos) ch)
                                         (when (zerop (logand round 7))
                                           (fill s ch :start 2 :end 10)))))
                                   :arguments (list w)))))
      (unwind-protect
           (dolist (writer writers)
             (check (eq (mt:join-thread writer) t)))
        (setf (symbol-value '*publish-stop*) t))
      (dolist (reader readers)
        (check (eq (mt:join-thread reader) t)))))
  ;; Prefix byte comparisons and CONCATENATE stay clean while a suffix write
  ;; moves an inline ASCII string to an indirect buffer.
  (let ((cell (vector (make-string 28 :initial-element #\a)))
        (expected (make-string 16 :initial-element #\a)))
    (setf (symbol-value '*publish-stop*) nil)
    (let ((reader (mt:make-thread
                   (lambda ()
                     (loop :until *publish-stop*
                           :always (let* ((s (svref cell 0))
                                          (cat (concatenate 'string s "x")))
                                     (and (string= s expected :end1 16 :end2 16)
                                          (loop :for i fixnum :below (length cat)
                                                :for ch := (schar cat i)
                                                :always (or (eql ch #\a)
                                                            (eql ch #\x)
                                                            (eql ch (code-char 233)))))))))))
      (unwind-protect
           (dotimes (round 50000)
             (let ((s (make-string 28 :initial-element #\a)))
               (setf (svref cell 0) s)
               (setf (schar s 25) (code-char 233))))
        (setf (symbol-value '*publish-stop*) t))
      (check (eq (mt:join-thread reader) t)))))

;; The byte length of a string can change more than once while CONCATENATE runs.
(defun %check-string-functions-while-strings-change ()
  "Call string functions on strings of 28 characters while this thread changes
the byte lengths of their encodings. No function may signal an error or see
another number of characters."
  (let ((cell (vector (make-string 28 :initial-element #\a)))
        (failures '()))
    (flet ((current () (svref cell 0)))
      (loop
        :for (name function)
          :in (list
               (list 'concatenate
                     (lambda () (= (length (concatenate 'string (current) "x" (current))) 57)))
               (list 'write-string
                     (lambda ()
                       (= (length (with-output-to-string (s) (write-string (current) s))) 28)))
               (list 'write-string-range
                     (lambda ()
                       (= (length (with-output-to-string (s)
                                    (write-string (current) s :start 1 :end 27)))
                          26)))
               (list 'format (lambda () (= (length (format nil "~a" (current))) 28)))
               (list 'prin1 (lambda () (= (length (prin1-to-string (current))) 30)))
               (list 'string-upcase (lambda () (= (length (string-upcase (current))) 28)))
               (list 'string= (lambda () (string= (current) (current)) t))
               (list 'string=-range
                     (lambda () (string= (current) (current) :start1 26 :start2 26) t))
               (list 'string< (lambda () (<= 0 (or (string< (current) (current)) 0) 28)))
               (list 'string/=-range
                     (lambda ()
                       (<= 26 (or (string/= (current) (current) :start1 26 :start2 26) 26) 28)))
               (list 'sxhash (lambda () (integerp (sxhash (current)))))
               (list 'make-symbol (lambda () (symbolp (make-symbol (current)))))
               (list 'equalp-hash
                     (lambda ()
                       (let ((table (make-hash-table :test 'equalp)))
                         (setf (gethash (current) table) t))))
               (list 'read-line
                     (lambda ()
                       (= (length (read-line (make-string-input-stream (current)))) 28)))
               (list 'string-to-octets
                     (lambda () (<= 28 (length (miser-ext:string-to-octets (current))) 30)))
               (list 'utf-8-encode
                     (lambda ()
                       (<= 28 (length (miser-internal/compiler/tape:utf-8-encode (current))) 30))))
        :do (setf (symbol-value '*publish-stop*) nil)
            (let* ((function function)
                   (reader (mt:make-thread
                            (lambda ()
                              (handler-case (loop :until *publish-stop* :always (funcall function))
                                (error () nil))))))
              (unwind-protect
                   (dotimes (round 20000)
                     (let ((s (make-string 28 :initial-element #\a)))
                       (setf (svref cell 0) s
                             (schar s 25) (code-char 233)
                             (schar s 26) (code-char 233)
                             (schar s 25) #\a)))
                (setf (symbol-value '*publish-stop*) t))
              (unless (eq (mt:join-thread reader) t)
                (push name failures)))))
    (unless (null failures)
      (format t "~&While strings changed, these failed: ~s~%" failures))
    (check (null failures))))

(defun %check-string-functions-see-one-moment ()
  "Call string functions on strings whose characters are all the same at any
moment, while this thread changes them all at once. No function may see some
characters of one moment and some of another."
  (let ((failures '()))
    (dolist (pair (list (cons #\a #\b) (cons (code-char 233) (code-char 232))))
      (let* ((x (car pair))
             (y (cdr pair))
             (s (make-string 60 :initial-element x))
             (all-x (make-string 60 :initial-element x))
             (all-y (make-string 60 :initial-element y))
             (half (concatenate 'string (subseq all-x 0 30) (subseq all-y 0 30)))
             (hashes (list (sxhash all-x) (sxhash all-y))))
        (flet ((uniform-p (string) (every (lambda (c) (char= c (char string 0))) string)))
          (loop
            :for (name function)
              :in (list
                   (list 'string= (lambda () (not (string= s half))))
                   (list 'equal (lambda () (not (equal s half))))
                   (list 'string-equal (lambda () (not (string-equal s half))))
                   (list 'string<= (lambda () (not (eql (string<= s half) 60))))
                   (list 'sxhash (lambda () (and (member (sxhash s) hashes) t)))
                   (list 'search (lambda () (not (search half s :start1 29 :end1 31))))
                   (list 'string-upcase (lambda () (uniform-p (string-upcase s))))
                   (list 'copy-seq (lambda () (uniform-p (copy-seq s)))))
            :do (setf (symbol-value '*publish-stop*) nil)
                (let* ((function function)
                       (reader (mt:make-thread
                                (lambda ()
                                  (loop :until *publish-stop* :always (funcall function))))))
                  (unwind-protect
                       (dotimes (round 50000)
                         (fill s y)
                         (fill s x))
                    (setf (symbol-value '*publish-stop*) t))
                  (unless (mt:join-thread reader)
                    (push (list name x) failures)))))))
    (unless (null failures)
      (format t "~&These saw two moments of a string: ~s~%" failures))
    (check (null failures))))

(defun %snapshot (buffer depth)
  (miser-internal/kernel/primitives:%primitive 'thread-frames buffer depth))

(defun %wait-for-snapshot (ready done)
  (mt:without-interrupts
    (mt:signal-semaphore ready)
    (loop :until (mt:try-semaphore done))
    (mt:wait-on-semaphore done)))

(defun %check-thread-frames ()
  (let ((buffer (make-array 512)))
    (check (zerop (%snapshot buffer 1)))
    (check (handler-case (progn (%snapshot buffer 0) nil) (type-error () t)))
    (check (handler-case (progn (%snapshot "not a vector of objects" 1) nil) (type-error () t)))
    (let* ((ready (mt:make-semaphore))
           (done (mt:make-semaphore))
           (thread (mt:make-thread (lambda () (%wait-for-snapshot ready done)))))
      (unwind-protect
           (progn
             (mt:wait-on-semaphore ready)
             ;; Check the saved function on the first stop after READY.
             ;; A second stop can catch the worker before it resumes.
             (check (= 7 (%snapshot buffer 1)))
             (check (= (svref buffer 0) (miser-internal/threads/threads::thread-id thread)))
             (check (null (svref buffer 1)))
             (check (= -1 (svref buffer 2)))
             (check (functionp (svref buffer 3)))
             (check (typep (svref buffer 4) '(integer 0 *)))
             (check (null (%snapshot (make-array 6) 1)))
             ;; The same thread, first running with interrupts deferred, then parked.
             (mt:signal-semaphore done)
             (let ((limit (+ (get-internal-real-time) (* 5 internal-time-units-per-second))))
               (loop :until (and (%snapshot buffer 64) (svref buffer 1))
                     :do (when (> (get-internal-real-time) limit)
                           (error "The worker did not park."))
                         (mt:thread-yield)))
             (check (plusp (svref buffer 2)))
             (check (null (svref buffer 3)))
             (check (zerop (svref buffer 4)))
             (miser-ext:gc :full t)
             (check (loop :for i :from 5 :by 2 :repeat (svref buffer 2)
                          :thereis (eq (svref buffer i) #'%wait-for-snapshot)))
             (check (loop :for i :from 5 :by 2 :repeat (svref buffer 2)
                          :always (and (functionp (svref buffer i))
                                       (plusp (svref buffer (1+ i)))))))
        (mt:signal-semaphore done 2)
        (mt:join-thread thread)))
    (check (zerop (%snapshot buffer 1)))))

(defun %check-interrupted-wait-exit (notify)
  ;; Hold the queue lock so that the interrupt arrives after the wait has
  ;; succeeded or timed out, but before the waiter can leave the queue.
  (let* ((queue (mt:make-waitqueue))
         (guard (miser-internal/threads/threads::waitqueue-lock queue))
         (mutex (mt:make-mutex))
         (ready (mt:make-semaphore))
         (other nil))
    (flet ((start (timeout)
             (let ((thread
                     (mt:make-thread
                      (lambda ()
                        (mt:with-mutex (mutex)
                          (mt:signal-semaphore ready)
                          (let ((result (catch 'cancel
                                          (mt:condition-wait queue mutex :timeout timeout))))
                            (values result (mt:holding-mutex-p mutex))))))))
               (check (mt:wait-on-semaphore ready :timeout 2))
               thread)))
      (when notify
        (setq other (start 5)))
      (let ((target (start (if notify 5 0.25))))
        (mt:with-mutex (mutex)
          (when notify (mt:condition-notify queue))
          (mt:grab-mutex guard))
        (unwind-protect
             (let ((limit (+ (get-internal-real-time) (* 2 internal-time-units-per-second))))
               (loop :until (plusp (miser-internal/threads/threads::mutex-waiters guard))
                     :do (when (> (get-internal-real-time) limit)
                           (error "The waiter did not reach queue removal."))
                         (mt:thread-yield))
               (when (and notify (eq (mt:mutex-owner mutex) other))
                 (rotatef target other))
               (mt:interrupt-thread target (lambda () (throw 'cancel ':cancelled))))
          (mt:release-mutex guard))
        (check (equal (multiple-value-list (mt:join-thread target :timeout 2))
                      '(:cancelled t)))
        (when other
          (unwind-protect
               (check (eq t (mt:join-thread other :timeout 1 :default ':stuck)))
            (mt:condition-broadcast queue)
            (mt:join-thread other :timeout 2)))))))

(defun %check-condition-notifications ()
  (let ((mutex (mt:make-mutex))
        (queue (mt:make-waitqueue))
        (ready (mt:make-semaphore))
        (woken (mt:make-semaphore)))
    (check (handler-case (progn (mt:condition-notify queue -1) nil)
             (type-error (condition) (eql -1 (type-error-datum condition)))))
    ;; Once the caller takes MUTEX after READY, the waiter is on QUEUE.
    (flet ((start (&key (timeout 3) reacquire-on-timeout)
             (let ((thread
                     (mt:make-thread
                      (lambda ()
                        (mt:with-mutex (mutex)
                          (mt:signal-semaphore ready)
                          (catch 'cancel
                            (when (mt:condition-wait queue mutex :timeout timeout
                                                     :reacquire-on-timeout reacquire-on-timeout)
                              (mt:signal-semaphore woken)
                              t)))))))
               (check (mt:wait-on-semaphore ready :timeout 2))
               thread)))
      (let ((threads (loop :repeat 5 :collect (start))))
        (mt:with-mutex (mutex)
          (mt:condition-notify queue 0)
          (mt:condition-notify queue)
          (mt:condition-notify queue 2))
        (check (mt:wait-on-semaphore woken :n 3 :timeout 2))
        (check (null (mt:wait-on-semaphore woken :timeout 0.05)))
        (mt:condition-broadcast queue)
        (dolist (thread threads)
          (check (mt:join-thread thread))))

      ;; A timeout while retaking MUTEX must not cost the other waiter its wakeup.
      (let* ((other (start))
             (short (start :timeout 0.05)))
        (mt:with-mutex (mutex)
          (mt:condition-notify queue)
          (check (null (mt:join-thread short :timeout 1 :default ':stuck))))
        (check (mt:join-thread other)))

      ;; With unconditional reacquisition, a timely notification still
      ;; succeeds if the notifier holds MUTEX past the deadline.
      (let ((thread (start :timeout 0.25 :reacquire-on-timeout t)))
        (mt:with-mutex (mutex)
          (mt:condition-notify queue)
          (check (eq ':waiting (mt:join-thread thread :timeout 0.5 :default ':waiting))))
        (check (mt:join-thread thread :timeout 2)))

      ;; Cancel a waiter during a notification. Only the other original
      ;; waiter may consume it, not the one that arrives in the meantime.
      (let* ((other (start))
             (cancelled (start))
             (paused (mt:make-semaphore))
             (resume (mt:make-semaphore)))
        (mt:with-mutex (mutex)
          (mt:interrupt-thread cancelled
                               (lambda ()
                                 (mt:signal-semaphore paused)
                                 (mt:wait-on-semaphore resume :timeout 2)
                                 (throw 'cancel ':cancelled)))
          (check (mt:wait-on-semaphore paused :timeout 1))
          (mt:condition-notify queue))
        (let ((late (start :timeout 0.1)))
          (mt:with-mutex (mutex)
            (mt:signal-semaphore resume))
          (check (eq ':cancelled (mt:join-thread cancelled)))
          (check (mt:join-thread other))
          (check (null (mt:join-thread late))))))))

(defun %in-parallel (count function)
  (let* ((ready (mt:make-semaphore))
         (go (list nil))
         (threads (loop :for k :below count
                        :collect (mt:make-thread
                                  (lambda (index)
                                    (mt:signal-semaphore ready)
                                    (loop :until (mt:compare-and-swap (car go) t t))
                                    (funcall function index))
                                  :arguments (list k)))))
    (dotimes (i count)
      (mt:wait-on-semaphore ready))
    (mt:compare-and-swap (car go) nil t)
    (mapcar 'mt:join-thread threads)))

;; Threads that share an ordinary table without a lock may lose entries or get an
;; error, but must not write past the end of its vectors.
(defun %check-table-growing-in-threads ()
  (check (loop :repeat 1500
               :always (let ((table (make-hash-table)))
                         ;; The table grows when it gets its 385th entry.
                         (dotimes (i 380)
                           (setf (gethash i table) i))
                         (%in-parallel 4 (lambda (index)
                                           (loop :for i :from (* 1000 (+ index 1))
                                                 :repeat 8
                                                 :do (ignore-errors
                                                       (setf (gethash i table) i)))))
                         (eql (gethash 0 table) 0)))))

(defun %check-package-concurrency ()
  ;; Concurrent INTERN of new symbols and keywords across table growths.
  (let ((package (make-package "MISER-TEST-CONCURRENT-INTERN" :use '()))
        (keywords '()))
    (unwind-protect
         (progn
           (dotimes (round 8)
             (let* ((names (loop :for i :below 250 :collect (format nil "SYM-~D-~D" round i)))
                    (lists (%in-parallel
                            4 (lambda (index)
                                (declare (ignore index))
                                (mapcar (lambda (name) (intern name package)) names)))))
               (loop :for name :in names
                     :for a :in (first lists)
                     :for b :in (second lists)
                     :for c :in (third lists)
                     :for d :in (fourth lists)
                     :do (check (and (eq a b) (eq a c) (eq a d)))
                         (check (eq (symbol-package a) package))
                         (multiple-value-bind (found status) (find-symbol name package)
                           (check (and (eq found a) (eq status ':internal)))))))
           (let* ((names (loop :for i :below 100
                               :collect (format nil "MISER-TEST-CONCURRENT-KW-~D" i)))
                  (lists (%in-parallel
                          4 (lambda (index)
                              (declare (ignore index))
                              (mapcar (lambda (name) (intern name "KEYWORD")) names)))))
             (setq keywords (first lists))
             (loop :for a :in (first lists)
                   :for b :in (second lists)
                   :for c :in (third lists)
                   :for d :in (fourth lists)
                   :do (check (and (eq a b) (eq a c) (eq a d)))
                       (check (and (keywordp a) (boundp a) (eq (symbol-value a) a))))))
      (dolist (kw keywords)
        (unintern kw "KEYWORD"))
      (delete-package package)))

  ;; Concurrent READ-FROM-STRING interning shared new symbols and keywords.
  (let ((package (make-package "MISER-TEST-CONCURRENT-READ" :use '("COMMON-LISP")))
        (keywords '()))
    (unwind-protect
         (dotimes (round 40)
           (let* ((kw-name (format nil "MISER-TEST-READ-KW-~D" round))
                  (text (format nil "(:~A ~{word-~D-~D~^ ~})"
                                kw-name
                                (loop :for i :below 16 :collect round :collect i)))
                  (forms (%in-parallel
                          4 (lambda (index)
                              (declare (ignore index))
                              (let ((*package* package))
                                (read-from-string text))))))
             (let ((kw (find-symbol kw-name "KEYWORD")))
               (when kw (push kw keywords)))
             (check (and (equal (first forms) (second forms))
                         (equal (first forms) (third forms))
                         (equal (first forms) (fourth forms))))))
      (dolist (kw keywords)
        (unintern kw "KEYWORD"))
      (delete-package package)))

  ;; Concurrent readers during tombstoning, hash collisions ("costarring"/"liquid"),
  ;; NIL lookups, EXPORT/UNEXPORT, and SHADOWING-IMPORT over an inherited name.
  (let ((base (make-package "MISER-TEST-CONCURRENT-BASE" :use '()))
        (package nil))
    (unwind-protect
         (let ((inherited-steady (intern "STEADY" base))
               (inherited-swap (intern "SWAP" base))
               (alt-a (make-symbol "SWAP"))
               (alt-b (make-symbol "SWAP")))
           (export (list inherited-steady inherited-swap) base)
           (setq package (make-package "MISER-TEST-CONCURRENT-MUTATE" :use (list base)))
           (import '(nil t) package)
           (shadow '("STEADY") package)
           (shadowing-import alt-a package)
           (let ((liquid (intern "liquid" package))
                 (steady (find-symbol "STEADY" package))
                 (stop (list nil)))
             (export steady package)
             (let ((mutator (mt:make-thread
                             (lambda ()
                               (dotimes (i 600)
                                 (let ((colliding (intern "costarring" package))
                                       (extra (intern (format nil "EXTRA-~D" (mod i 32)) package)))
                                   (unexport steady package)
                                   (export steady package)
                                   (shadowing-import (if (evenp i) alt-b alt-a) package)
                                   (unintern colliding package)
                                   (unintern extra package)))
                               (mt:compare-and-swap (car stop) nil t))))
                   (readers (loop :repeat 3
                                  :collect (mt:make-thread
                                            (lambda ()
                                              (let ((ok t))
                                                (loop :until (mt:compare-and-swap (car stop) t t)
                                                      :do (multiple-value-bind (s1 st1)
                                                              (find-symbol "STEADY" package)
                                                            (let ((s2 (intern "SWAP" package))
                                                                  (s3 (let ((*package* package))
                                                                        (read-from-string "STEADY")))
                                                                  (seen-steady nil))
                                                              (do-symbols (sym package)
                                                                (when (eq sym steady)
                                                                  (setq seen-steady t)))
                                                              (unless (and (eq (find-symbol "liquid" package)
                                                                               liquid)
                                                                           (eq s1 steady)
                                                                           (member st1 '(:internal :external))
                                                                           (eq s3 steady)
                                                                           seen-steady
                                                                           (or (eq s2 alt-a) (eq s2 alt-b))
                                                                           (equal (multiple-value-list
                                                                                   (find-symbol "NIL" package))
                                                                                  '(nil :internal)))
                                                                (setq ok nil)))))
                                                ok))))))
               (mt:join-thread mutator)
               (check (every 'mt:join-thread readers)))))
      (when package (delete-package package))
      (delete-package base)))

  ;; Concurrent RENAME-PACKAGE and MAKE-PACKAGE visibility.
  (let ((renamed (make-package "MISER-TEST-RENAME-A" :nicknames '("MISER-TEST-RENAME-B") :use '()))
        (stop (list nil)))
    (unwind-protect
         (let ((renamer (mt:make-thread
                         (lambda ()
                           (dotimes (i 400)
                             (if (evenp i)
                                 (rename-package renamed "MISER-TEST-RENAME-B"
                                                 '("MISER-TEST-RENAME-A"))
                                 (rename-package renamed "MISER-TEST-RENAME-A"
                                                 '("MISER-TEST-RENAME-B"))))
                           (mt:compare-and-swap (car stop) nil t))))
               (lookup (mt:make-thread
                        (lambda ()
                          (let ((ok t))
                            (loop :until (mt:compare-and-swap (car stop) t t)
                                  :do (unless (and (eq (find-package "MISER-TEST-RENAME-A") renamed)
                                                   (eq (find-package "MISER-TEST-RENAME-B") renamed))
                                        (setq ok nil)))
                            ok)))))
           (mt:join-thread renamer)
           (check (mt:join-thread lookup)))
      (delete-package renamed)))

  ;; Concurrent MAKE-PACKAGE (:use CL) and DELETE-PACKAGE, plus interrupts and
  ;; finalizers that intern while a thread grows a package table.
  (let ((stop (list nil)))
    (let ((observer (mt:make-thread
                     (lambda ()
                       (let ((ok t))
                         (loop :until (mt:compare-and-swap (car stop) t t)
                               :do (dolist (pkg (list-all-packages))
                                     (let ((name (package-name pkg)))
                                       (when (and name (>= (length name) 15)
                                                  (string= name "MISER-TEST-PKG-" :end1 15))
                                         (let ((car-sym (find-symbol "CAR" pkg)))
                                           (when (and (package-name pkg) (not (eq car-sym 'car)))
                                             (setq ok nil))))))
                                   (do-all-symbols (s)
                                     (declare (ignore s))))
                         ok))))
          (kept-batches
            (%in-parallel
             4 (lambda (worker)
                 (let ((kept '()))
                   (dotimes (i 25 kept)
                     (let* ((name (format nil "MISER-TEST-PKG-~D-~D" worker i))
                            (nick (format nil "MISER-TEST-NICK-~D-~D" worker i))
                            (pkg (make-package name :nicknames (list nick) :use '("COMMON-LISP")))
                            (sym (intern "PRINT-ME" pkg)))
                       (cond ((evenp i)
                              (delete-package pkg)
                              (assert (stringp (prin1-to-string sym)))
                              (assert (null (package-name pkg)))
                              (assert (null (find-package name)))
                              (assert (null (find-package nick))))
                             (t (push (list pkg name nick) kept))))))))))
      (mt:compare-and-swap (car stop) nil t)
      (unwind-protect
           (progn
             (check (mt:join-thread observer))
             (let ((all (list-all-packages)))
               (dolist (batch kept-batches)
                 (dolist (entry batch)
                   (destructuring-bind (pkg name nick) entry
                     (check (member pkg all))
                     (check (eq (find-package name) pkg))
                     (check (eq (find-package nick) pkg))
                     (check (eq (find-symbol "CAR" pkg) 'car)))))))
        (dolist (batch kept-batches)
          (dolist (entry batch)
            (when (package-name (first entry))
              (delete-package (first entry))))))))

  (let ((package (make-package "MISER-TEST-INTERRUPT-INTERN" :use '()))
        (interrupt-names '())
        (finalizer-names '()))
    (unwind-protect
         (let* ((done (list nil))
                (worker (mt:make-thread
                         (lambda ()
                           (let ((syms '()))
                             (dotimes (i 2000 syms)
                               (when (zerop (mod i 25))
                                 (let ((fname (format nil "FIN-~D" i)))
                                   (push fname finalizer-names)
                                   (miser-ext:finalize (list i)
                                                       (lambda () (intern fname package)))))
                               (when (zerop (mod i 200))
                                 (miser-ext:gc))
                               (miser-ext:package-locked-p package)
                               (push (cons (format nil "WORK-~D" i)
                                           (intern (format nil "WORK-~D" i) package))
                                     syms)))))))
           (loop :for k :from 0
                 :until (mt:compare-and-swap (car done) t t)
                 :while (mt:thread-alive-p worker)
                 :do (let ((iname (format nil "INT-~D" k)))
                       (ignore-errors
                         (mt:interrupt-thread worker
                                              (lambda ()
                                                (intern iname package)
                                                (push iname interrupt-names)))))
                     (mt:thread-yield))
           (let ((worker-syms (mt:join-thread worker)))
             (mt:compare-and-swap (car done) nil t)
             (miser-ext:gc :full t)
             (dolist (pair worker-syms)
               (check (eq (find-symbol (car pair) package) (cdr pair))))
             (dolist (iname interrupt-names)
               (check (find-symbol iname package)))
             (dolist (fname finalizer-names)
               (check (find-symbol fname package)))))
      (delete-package package))))

(defun run-thread-suite ()
  ;; Suppression is local to this thread and survives a nested unwind.
  (let ((enabled (miser-jit:jit-enabled-p)))
    (check (equal (multiple-value-list
                   (miser-jit:without-jit
                     (catch 'out (miser-jit:without-jit (throw 'out nil)))
                     (values (miser-jit:jit-enabled-p)
                             (mt:join-thread (mt:make-thread #'miser-jit:jit-enabled-p)))))
                  (list nil enabled)))
    (check (eq enabled (miser-jit:jit-enabled-p))))

  ;; thread-basics
  (let ((thread (mt:make-thread (lambda (a b) (values (+ a b) mt:*current-thread*))
                                :name "adder" :arguments '(1 2))))
    (multiple-value-bind (sum self) (mt:join-thread thread)
      (check (= sum 3))
      (check (eq self thread)))
    (check (equal "adder" (mt:thread-name thread)))
    (check (not (mt:thread-alive-p thread)))
    (check (not (member thread (mt:list-all-threads))))
    (check (mt:main-thread-p))
    (check (eq (mt:join-thread mt:*current-thread* :default ':self) ':self)))

  (check (null (mt:join-thread
                (mt:make-thread (lambda () (mt:thread-name mt:*current-thread*))))))
  (check (handler-case (mt:join-thread (mt:make-thread (lambda () nil) :name ':worker))
           (type-error (condition) (eq ':worker (type-error-datum condition)))))

  ;; thread-joining
  (let ((threads (loop :repeat 50
                       :collect (mt:make-thread
                                 (lambda () (miser-internal/threads/threads::thread-id mt:*current-thread*))))))
    (dolist (thread threads)
      (check (eql (mt:join-thread thread) (miser-internal/threads/threads::thread-id thread)))))
  (let ((thread (miser-internal/threads/threads::%make-thread "unstarted")))
    (check (null (miser-internal/threads/threads::%join thread)))
    (check (null (miser-internal/threads/threads::thread-joined thread))))

  (%check-thread-frames)

  ;; fresh random states of several threads
  (let ((threads (loop :repeat 4
                       :collect (mt:make-thread
                                 (lambda ()
                                   (loop :repeat 2000
                                         :collect (random (ash 1 64) (make-random-state t)))))))
        (seen (make-hash-table)))
    (dolist (thread threads)
      (dolist (number (mt:join-thread thread))
        (setf (gethash number seen) t)))
    (check (= (hash-table-count seen) 8000)))

  ;; synchronized-hash-tables
  (let* ((table (make-hash-table :synchronized t))
         (threads (loop :for k :below 4
                        :collect (mt:make-thread (lambda (k)
                                                   (dotimes (i 2000)
                                                     (setf (gethash (+ (* k 2000) i) table) i)))
                                                 :arguments (list k)))))
    (mapc 'mt:join-thread threads)
    (check (miser-ext:hash-table-synchronized-p table))
    (check (= (hash-table-count table) 8000))
    (check (loop :for k :below 8000 :always (eql (gethash k table) (mod k 2000)))))
  (%check-table-growing-in-threads)
  (let* ((table (make-hash-table))
         (threads (loop :repeat 4
                        :collect (mt:make-thread (lambda ()
                                                   (dotimes (i 1000)
                                                     (miser-ext:with-locked-hash-table (table)
                                                       (incf (gethash 'count table 0)))))))))
    (mapc 'mt:join-thread threads)
    (check (not (miser-ext:hash-table-synchronized-p table)))
    (check (= (gethash 'count table) 4000)))

  (%check-package-concurrency)

  ;; interrupt-causes
  (let ((log '())
        (self mt:*current-thread*)
        (handler miser-internal/threads/threads::*interactive-interrupt*))
    (setf miser-internal/threads/threads::*interactive-interrupt* (lambda () (push ':ctrl-c log)))
    (unwind-protect
         (progn
           (push (lambda () (push ':function log)) (miser-internal/threads/threads::thread-interrupts self))
           (mt:without-interrupts
             (miser-internal/threads/threads::%interrupt t)
             (check (null log)))
           (check (equal (reverse log) '(:function :ctrl-c))))
      (setf miser-internal/threads/threads::*interactive-interrupt* handler)))

  ;; deferred-finalizers
  (let ((box (list nil)))
    (mt:join-thread (mt:make-thread 'register-garbage :arguments (list box)))
    (mt:without-interrupts
      (miser-internal/kernel/primitives:%primitive 'gc nil)
      (miser-internal/threads/threads::%finalizers-pending)
      (check (null (car box))))
    (check (eq (car box) ':finalized)))
  (let ((ballast (make-array 3000000 :initial-element 0)))
    (dotimes (round 3)
      (%finalize-in-threads 4 400))
    (check (eql (length ballast) 3000000)))

  ;; thread-local-specials
  (let ((*special* ':outer))
    (check (eq (mt:join-thread (mt:make-thread (lambda () *special*))) ':global))
    (check (eq (mt:join-thread (mt:make-thread (lambda ()
                                                 (let ((*special* ':inner))
                                                   *special*))))
               ':inner))
    (check (eq *special* ':outer)))

  ;; shared-defglobal
  (setq **shared-global** ':initial)
  (check (eq (mt:join-thread (mt:make-thread (lambda ()
                                               (let ((seen **shared-global**))
                                                 (setq **shared-global** ':updated)
                                                 seen))))
             ':initial))
  (check (eq **shared-global** ':updated))
  (setq **shared-global** 0)
  (mapc 'mt:join-thread
        (loop :repeat 4
              :collect (mt:make-thread (lambda ()
                                         (dotimes (i 1000)
                                           (mt:atomic-incf (symbol-value '**shared-global**)))))))
  (check (eql **shared-global** 4000))
  ;; Concurrent DEFGLOBAL runs the initializer once and never overwrites a
  ;; published value.
  (let* ((sym (make-symbol "CONCURRENT-GLOBAL"))
         (entered (mt:make-semaphore))
         (release (mt:make-semaphore))
         (runs (list 0))
         (t1 (mt:make-thread
              (lambda ()
                (eval `(miser-ext:defglobal ,sym
                         (progn
                           (mt:atomic-incf (car ',runs))
                           (mt:signal-semaphore ,entered)
                           (mt:wait-on-semaphore ,release)
                           11))))))
         (t2 nil))
    (mt:wait-on-semaphore entered)
    (setq t2 (mt:make-thread
              (lambda ()
                (eval `(miser-ext:defglobal ,sym
                         (progn
                           (mt:atomic-incf (car ',runs))
                           22))))))
    (sleep 0.02)
    (mt:signal-semaphore release)
    (mt:join-thread t1)
    (mt:join-thread t2)
    (check (eql (car runs) 1))
    (check (eql (symbol-value sym) 11)))
  ;; Direct SET + update while another thread is inside DEFGLOBAL's initializer
  ;; is preserved by atomic publish-if-unbound.
  (let* ((sym (make-symbol "RACE-SET-GLOBAL"))
         (entered (mt:make-semaphore))
         (release (mt:make-semaphore))
         (t1 (mt:make-thread
              (lambda ()
                (eval `(miser-ext:defglobal ,sym
                         (progn
                           (mt:signal-semaphore ,entered)
                           (mt:wait-on-semaphore ,release)
                           1)))))))
    (mt:wait-on-semaphore entered)
    (set sym 20)
    (mt:atomic-incf (symbol-value sym))
    (mt:signal-semaphore release)
    (mt:join-thread t1)
    (check (eql (symbol-value sym) 21)))

  ;; mutexes
  (let ((mutex (mt:make-mutex :name "counter"))
        (count 0))
    (dolist (thread (loop :repeat 4
                          :collect (mt:make-thread (lambda ()
                                                     (dotimes (i 1000)
                                                       (mt:with-mutex (mutex)
                                                         (setq count (+ count 1))))))))
      (mt:join-thread thread))
    (check (= count 4000))
    (check (mt:grab-mutex mutex))
    (check (mt:holding-mutex-p mutex))
    (check (null (mt:join-thread (mt:make-thread (lambda () (mt:grab-mutex mutex :waitp nil))))))
    (check (null (mt:join-thread (mt:make-thread (lambda () (mt:grab-mutex mutex :timeout 0.01))))))
    (check (eq (mt:with-recursive-lock (mutex) (mt:with-recursive-lock (mutex) ':nested)) ':nested))
    (let ((waiter (mt:make-thread (lambda () (mt:with-mutex (mutex) ':taken)))))
      (sleep 0.05)
      (mt:terminate-thread waiter)
      (check (eq (mt:join-thread waiter :default ':aborted) ':aborted))
      (check (mt:holding-mutex-p mutex)))
    (mt:release-mutex mutex)
    (check (null (mt:mutex-owner mutex))))

  ;; A scoped acquisition releases only its own share, even on a nonlocal exit.
  (let ((lock (mt:make-recursive-lock)))
    (flet ((try-elsewhere ()
             (mt:join-thread
              (mt:make-thread (lambda () (mt:with-recursive-lock (lock :wait-p nil) t))))))
      (check (catch 'out
               (mt:with-recursive-lock (lock)
                 (check (mt:grab-recursive-lock lock :waitp nil))
                 (mt:with-recursive-lock (lock :timeout 0)
                   (throw 'out t)))))
      (check (not (try-elsewhere)))
      (check (mt:join-thread
              (mt:make-thread
               (lambda ()
                 (and (not (mt:grab-recursive-lock lock :timeout 0.01))
                      (handler-case (progn (mt:release-recursive-lock lock) nil)
                        (simple-error () t)))))))
      (check (not (try-elsewhere)))
      (mt:release-recursive-lock lock)
      (check (try-elsewhere))))

  ;; condition-variables
  (%check-condition-notifications)
  (%check-interrupted-wait-exit t)
  (%check-interrupted-wait-exit nil)
  (let ((mutex (mt:make-mutex))
        (queue (mt:make-waitqueue))
        (items '()))
    (let ((consumer (mt:make-thread (lambda ()
                                      (mt:with-mutex (mutex)
                                        (loop :until items
                                              :do (mt:condition-wait queue mutex))
                                        (pop items))))))
      (mt:with-mutex (mutex)
        (push ':item items)
        (mt:condition-notify queue))
      (check (eq (mt:join-thread consumer) ':item)))
    (mt:grab-mutex mutex)
    (check (null (mt:condition-wait queue mutex :timeout 0 :reacquire-on-timeout t)))
    (check (mt:holding-mutex-p mutex))
    (check (null (mt:condition-wait queue mutex :timeout 0.01)))
    (check (null (mt:mutex-owner mutex)))
    (check (handler-case (progn (mt:condition-wait queue mutex :timeout 0.01) nil)
             (error () t)))
    (let* ((ready (mt:make-semaphore))
           (held nil)
           (waiter (mt:make-thread
                    (lambda ()
                      (catch 'out
                        (mt:with-mutex (mutex)
                          (unwind-protect
                               (progn (mt:signal-semaphore ready)
                                      (mt:condition-wait queue mutex))
                            (setq held (mt:holding-mutex-p mutex)))))))))
      (mt:wait-on-semaphore ready)
      (mt:interrupt-thread waiter (lambda () (throw 'out nil)))
      (mt:join-thread waiter)
      (check held)
      (check (null (mt:mutex-owner mutex)))))

  ;; semaphores-and-timed-joins
  (let* ((semaphore (mt:make-semaphore :count 1))
         (thread (mt:make-thread (lambda () (mt:wait-on-semaphore semaphore :n 2)))))
    (check (eq (mt:join-thread thread :timeout 0.01 :default ':waiting) ':waiting))
    (check (null (mt:try-semaphore semaphore 2)))
    (mt:signal-semaphore semaphore)
    (check (eql (mt:join-thread thread) 0))
    (check (null (mt:wait-on-semaphore semaphore :timeout 0.01)))
    (mt:signal-semaphore semaphore 3)
    (check (eql (mt:try-semaphore semaphore 2) 1))
    (check (eql (mt:semaphore-count semaphore) 1)))
  (let ((semaphore (mt:make-semaphore :count most-positive-fixnum)))
    (check (handler-case (progn (mt:signal-semaphore semaphore) nil)
             (type-error () t)))
    (check (eql (mt:semaphore-count semaphore) most-positive-fixnum))
    (check (handler-case (progn (mt:make-semaphore :count (1+ most-positive-fixnum)) nil)
             (type-error () t)))
    (check (handler-case (progn (mt:try-semaphore semaphore -1) nil)
             (type-error () t))))

  ;; thread-operations-check-their-arguments
  (let ((vector (vector 10 20 30)))
    (dolist (function (list (lambda () (mt:condition-broadcast vector))
                            (lambda () (mt:signal-semaphore vector))
                            (lambda () (mt:try-semaphore vector))
                            (lambda () (mt:wait-on-semaphore vector))
                            (lambda () (mt:release-mutex vector))
                            (lambda () (mt:thread-alive-p vector))
                            (lambda () (mt:compare-and-swap (atomic-box-count vector) 20 21))))
      (check (handler-case (progn (funcall function) nil)
               (type-error (condition) (eq (type-error-datum condition) vector)))))
    (check (equalp vector #(10 20 30))))

  ;; interrupts
  (let* ((semaphore (mt:make-semaphore))
         (thread (mt:make-thread (lambda () (mt:wait-on-semaphore semaphore) ':woken))))
    (mt:interrupt-thread thread (lambda () (mt:signal-semaphore semaphore)))
    (check (eq (mt:join-thread thread) ':woken))
    (let ((waiter (mt:make-thread (lambda () (loop (mt:wait-on-semaphore semaphore))))))
      (mt:terminate-thread waiter)
      (check (eq (mt:join-thread waiter :default ':aborted) ':aborted))
      (check (handler-case (progn (mt:join-thread waiter) nil)
               (mt:join-thread-error (condition)
                 (eq (mt:join-thread-problem condition) ':abort))))))

  ;; deferred-interrupts
  (let ((events '()))
    (mt:without-interrupts
      (mt:interrupt-thread mt:*current-thread* (lambda () (push ':interrupt events)))
      (mt:thread-yield)
      (push ':body events))
    (check (equal events '(:interrupt :body)))
    (mt:without-interrupts
      (mt:interrupt-thread mt:*current-thread* (lambda () (push ':local events)))
      (mt:thread-yield)
      (mt:with-local-interrupts
        (push ':inside events)))
    (check (equal (subseq events 0 2) '(:inside :local))))
  (let ((events '()))
    (block out
      (mt:without-interrupts
        (mt:interrupt-thread mt:*current-thread* (lambda () (push ':interrupt events)))
        (mt:thread-yield)
        (return-from out)))
    (check (equal events '(:interrupt)))
    (catch 'out
      (mt:without-interrupts
        (mt:interrupt-thread mt:*current-thread* (lambda () (push ':thrown events)))
        (mt:thread-yield)
        (throw 'out nil)))
    (check (equal events '(:thrown :interrupt))))

  ;; timeouts
  (check (eq (mt:with-timeout 1 ':quick) ':quick))
  (check (eql (handler-case (mt:with-timeout 0.01
                              (loop (sleep 0.001)))
                (mt:timeout (condition) (mt:timeout-seconds condition)))
              0.01))
  (let ((start (get-internal-real-time)))
    (check (handler-case (progn (mt:with-timeout 0.05 (sleep 10)) nil)
             (mt:timeout () t)))
    (check (< (- (get-internal-real-time) start) (* 5 internal-time-units-per-second))))
  (mt:with-timeout 1
    (mt:with-timeout 1
      (check (= (count "timeout" (mt:list-all-threads) :key 'mt:thread-name :test 'equal) 1))))
  (check (null (funcall miser-internal/kernel/system:*other-threads-hook*)))
  (check (null miser-internal/threads/threads::*timer*))

  ;; atomic-places
  (let ((cons (cons 'a 'b))
        (vector (vector 1 2))
        (box (make-atomic-box 0))
        (sub (make-atomic-sub-box 5)))
    (check (eq (mt:compare-and-swap (car cons) 'a 'c) 'a))
    (check (eq (mt:compare-and-swap (cdr cons) 'x 'd) 'b))
    (check (equal cons '(c . b)))
    (check (eql (mt:compare-and-swap (svref vector 1) 2 3) 2))
    (check (equalp vector #(1 3)))
    (check (eql (mt:compare-and-swap (atomic-box-count box) 0 4) 0))
    (check (eql (atomic-box-count box) 4))
    (check (eql (mt:compare-and-swap (atomic-box-count sub) 5 6) 5))
    (check (eql (mt:compare-and-swap (atomic-sub-box-count sub) 6 7) 6))
    (check (eql (atomic-box-count sub) 7))
    (let ((*atomic-count* 1))
      (check (eql (mt:compare-and-swap (symbol-value '*atomic-count*) 1 2) 1))
      (check (eql *atomic-count* 2)))
    (check (eql *atomic-count* 0))
    (check (handler-case (progn (mt:compare-and-swap (atomic-box-fixed box) 0 1) nil)
             (error () t)))
    (check (handler-case (progn (mt:compare-and-swap (svref vector 2) 0 1) nil)
             (type-error () t)))
    (check (eql (mt:atomic-incf (atomic-box-count box)) 4))
    (check (eql (mt:atomic-decf (svref vector 1) 5) 3))
    (check (eql (svref vector 1) -2))
    (setf (car cons) most-positive-fixnum)
    (check (eql (mt:atomic-incf (car cons)) most-positive-fixnum))
    (check (eql (car cons) most-negative-fixnum))
    (check (eql (mt:atomic-incf (symbol-value '*atomic-count*) 3) 0))
    (setq *atomic-count* 0)
    (setf (atomic-box-count box) 0)
    (mapc 'mt:join-thread
          (loop :repeat 4
                :collect (mt:make-thread (lambda ()
                                           (dotimes (i 1000)
                                             (mt:atomic-incf (atomic-box-count box)))))))
    (check (eql (atomic-box-count box) 4000)))

  (%check-object-publication)
  (%check-string-functions-while-strings-change)
  (%check-string-functions-see-one-moment)

  #-miser-no-clos
  (%check-concurrent-clos))

#-miser-no-clos
(defvar *clos-go* nil)

#-miser-no-clos
(defvar *clos-stop* nil)

#-miser-no-clos
(defun %in-parallel-thunks (thunks)
  (setq *clos-go* nil)
  (let ((threads (mapcar (lambda (thunk)
                           (mt:make-thread (lambda ()
                                             (loop :until *clos-go*)
                                             (funcall thunk))))
                         thunks)))
    (setq *clos-go* t)
    (mapcar 'mt:join-thread threads)))

(defun %check-concurrent-initargs ()
  ;; Once a method is added or removed, REINITIALIZE-INSTANCE goes by it, even
  ;; if other threads worked out what the class accepts in the meantime.
  (let* ((class (make-symbol "REINITIALIZED"))
         (object (progn (eval `(defclass ,class () ((a :initarg :a)))) (make-instance class)))
         (definers (mapcar (lambda (specializer)
                             (compile nil `(lambda ()
                                             (defmethod reinitialize-instance :after
                                               ((o ,specializer) &key extra)
                                               (declare (ignore extra))))))
                           (list class `(eql ',object)))))
    (setq *clos-stop* nil)
    (let ((threads (loop :repeat 3
                         :collect (let ((other (make-instance class)))
                                    (mt:make-thread
                                     (lambda ()
                                       (loop :until *clos-stop*
                                             :do (reinitialize-instance other :a 1))
                                       t))))))
      (flet ((accepts-p ()
               (handler-case (eq object (reinitialize-instance object :extra 1))
                 (program-error () nil))))
        (unwind-protect
             (loop :repeat 100
                   :do (dolist (definer definers)
                         (let ((method (funcall definer)))
                           (check (accepts-p))
                           (remove-method #'reinitialize-instance method)
                           (check (not (accepts-p))))))
          (setq *clos-stop* t)))
      (dolist (thread threads)
        (check (mt:join-thread thread))))))

#-miser-no-clos
(defun %check-concurrent-clos ()
  ;; Concurrent DEFMETHOD on an existing GF (and concurrent calls while adding
  ;; methods), concurrent implicit GF creation, EQL specializer interning,
  ;; DEFCLASS / direct-subclass registration, and lazy structure-class creation.
  (let ((base (make-symbol "CONCURRENT-BASE")))
    (eval `(defclass ,base () ()))
    (loop :repeat 40 :do
      (let* ((explicit (make-symbol "EXPLICIT-GF"))
             (implicit (make-symbol "IMPLICIT-GF"))
             (struct-name (make-symbol "LAZY-STRUCT"))
             (ctor-name (make-symbol "MAKE-LAZY-STRUCT"))
             (eql-tag (list ':tag))
             (classes (loop :repeat 4 :collect (make-symbol "SUB")))
             (readers (loop :repeat 4 :collect (make-symbol "READER"))))
        (eval `(defgeneric ,explicit (x y)))
        (eval `(defmethod ,explicit ((x ,base) (y t)) ':base))
        (eval `(defstruct (,struct-name (:constructor ,ctor-name ())) slot))
        ;; Define subclasses + accessors and realize structure class/prototype concurrently.
        (let* ((sample (funcall ctor-name))
               (class-definers
                 (mapcar (lambda (c r)
                           (compile nil `(lambda ()
                                           (defclass ,c (,base) ((v :initarg :v :reader ,r)))
                                           (list (class-of ',sample)
                                                 (miser-mop:class-prototype (class-of ',sample))))))
                         classes readers))
               (results (%in-parallel-thunks class-definers)))
          (dolist (c classes)
            (check (member (find-class c) (miser-mop:class-direct-subclasses (find-class base)))))
          (let ((sclass (first (first results)))
                (sproto (second (first results))))
            (dolist (pair (rest results))
              (check (eq sclass (first pair)))
              (check (eq sproto (second pair))))))
        ;; Concurrent DEFMETHOD on explicit GF (while calling it) + implicit GF creation + EQL interning.
        (setq *clos-go* nil *clos-stop* nil)
        (let* ((base-inst (make-instance base))
               (caller (mt:make-thread
                        (lambda ()
                          (loop :until *clos-go*)
                          (loop :until *clos-stop*
                                :always (eq (funcall (fdefinition explicit) base-inst nil) ':base)))))
               (definers
                 (mapcar (lambda (c)
                           (compile nil `(lambda ()
                                           (defmethod ,explicit ((x ,c) (y t)) ',c)
                                           (defmethod ,implicit ((x ,c)) ',c)
                                           (miser-mop:intern-eql-specializer ',eql-tag))))
                         classes))
               (specializers (unwind-protect (%in-parallel-thunks definers)
                               (setq *clos-stop* t))))
          (check (mt:join-thread caller))
          (let ((s0 (first specializers)))
            (dolist (s (rest specializers))
              (check (eq s0 s))))
          (let ((egf (fdefinition explicit))
                (igf (fdefinition implicit))
                (t-class (find-class 't)))
            (dolist (c classes)
              (let ((c-obj (find-class c))
                    (inst (make-instance c :v 7)))
                (let ((em (find-method egf '() (list c-obj t-class) nil))
                      (im (find-method igf '() (list c-obj) nil)))
                  (check em)
                  (check im)
                  (check (member em (miser-mop:specializer-direct-methods t-class))))
                (check (eq (funcall egf inst nil) c))
                (check (eq (funcall igf inst) c))))))))
    (%check-concurrent-initargs)
    (%check-concurrent-dispatch)
    (%check-concurrent-redefinition-and-locks)))

#-miser-no-clos
(defun %check-concurrent-dispatch ()
  "Call generic functions of the direct kinds in four threads while their methods
and the class of their argument change."
  (let* ((class (make-symbol "MOVING")) (wide (make-symbol "WIDE")) (keyed (make-symbol "KEYED"))
         (definition `(defclass ,class () ((v :initarg :v))))
         (changes (mapcar (lambda (form) (compile nil `(lambda () ,form)))
                          (list `(defclass ,class () (w (v :initarg :v)))
                                `(defmethod ,wide :before ((x ,class) a b c) (list a b c))
                                `(defmethod ,keyed ((x ,class) (key (eql ':other))) ':other)
                                definition
                                `(remove-method #',wide (find-method #',wide '(:before)
                                                                     (list* (find-class ',class)
                                                                            (make-list 3 :initial-element
                                                                                       (find-class 't)))))
                                `(remove-method #',keyed (find-method #',keyed '()
                                                                      (list (find-class ',class)
                                                                            '(eql :other))))))))
    (mapc #'eval (list definition
                       `(defgeneric ,wide (x a b c)) `(defgeneric ,keyed (x key))
                       `(defmethod ,wide (x a b c) (list x a b c))
                       `(defmethod ,wide ((x ,class) a b c) (list (slot-value x 'v) a b (third (call-next-method)) c))
                       `(defmethod ,keyed ((x ,class) (key (eql ':v))) (slot-value x 'v))))
    (setq *clos-go* nil *clos-stop* nil)
    (let* ((object (make-instance class :v 5))
           (callers (loop :repeat 4
                          :collect (mt:make-thread
                                    (lambda (&aux (n 0) (wrong nil))
                                      (loop :until *clos-go*)
                                      (loop :until *clos-stop* :do
                                        (unless (and (equal (list 5 n 2 2 3) (funcall wide object n 2 3))
                                                     (eql 5 (funcall keyed object ':v)))
                                          (push n wrong))
                                        (incf n))
                                      (list wrong (plusp n)))))))
      (setq *clos-go* t)
      (unwind-protect (dotimes (i 60) (mapc #'funcall changes))
        (setq *clos-stop* t))
      (dolist (caller callers)
        (check (equal '(nil t) (mt:join-thread caller)))))))

#-miser-no-clos
(defun %check-concurrent-redefinition-and-locks ()
  ;; 1. Redefining methods, DEFCLASS accessors, and DEFGENERIC inline methods must
  ;;    never expose a methodless gap, skip :around, or bypass slot-value-using-class.
  (let ((parent (make-symbol "REDEF-PARENT"))
        (child (make-symbol "REDEF-CHILD"))
        (meta (make-symbol "REDEF-META"))
        (tracked (make-symbol "REDEF-TRACKED"))
        (gf-name (make-symbol "REDEF-GF"))
        (inline-gf (make-symbol "REDEF-INLINE-GF"))
        (acc-name (make-symbol "REDEF-ACC")))
    (eval `(defclass ,meta (standard-class) ()))
    (eval `(defmethod miser-mop:validate-superclass ((c ,meta) (s standard-class)) t))
    (eval `(defclass ,tracked () ((s :initarg :s)) (:metaclass ,meta)))
    (eval `(defmethod miser-mop:slot-value-using-class
               ((c ,meta) (obj ,tracked) (slot miser-mop:standard-effective-slot-definition))
             (list ':hooked (call-next-method))))
    (eval `(defclass ,parent () ()))
    (eval `(defclass ,child (,parent) ((x :initarg :x :accessor ,acc-name))))
    (eval `(defgeneric ,gf-name (obj)
             (:method ((obj ,parent)) ':fallback)
             (:method ((obj ,child)) ':v1)
             (:method :around ((obj ,child)) (list ':around (call-next-method)))))
    (eval `(defgeneric ,inline-gf (obj)
             (:method ((obj ,child)) ':i1)))
    (let* ((inst (make-instance child :x 42))
           (tinst (make-instance tracked :s 9))
           (redef-primary-1 (compile nil `(lambda () (defmethod ,gf-name ((obj ,child)) ':v1))))
           (redef-primary-2 (compile nil `(lambda () (defmethod ,gf-name ((obj ,child)) ':v2))))
           (redef-around-1
             (compile nil `(lambda ()
                             (defmethod ,gf-name :around ((obj ,child))
                               (list ':around (call-next-method))))))
           (redef-svuc
             (compile nil `(lambda ()
                             (defmethod miser-mop:slot-value-using-class
                                 ((c ,meta) (obj ,tracked)
                                  (slot miser-mop:standard-effective-slot-definition))
                               (list ':hooked (call-next-method))))))
           (redef-class
             (compile nil `(lambda ()
                             (defclass ,child (,parent) ((x :initarg :x :accessor ,acc-name))))))
           (redef-inline
             (compile nil `(lambda ()
                             (defgeneric ,inline-gf (obj) (:method ((obj ,child)) ':i2))))))
      (setq *clos-go* nil *clos-stop* nil)
      (let ((callers
              (loop :repeat 3
                    :collect (mt:make-thread
                              (lambda ()
                                (loop :until *clos-go*)
                                (loop :until *clos-stop*
                                      :always (and (member (funcall (fdefinition gf-name) inst)
                                                           '((:around :v1) (:around :v2))
                                                           :test #'equal)
                                                   (eql (funcall (fdefinition acc-name) inst) 42)
                                                   (member (funcall (fdefinition inline-gf) inst)
                                                           '(:i1 :i2))
                                                   (equal (slot-value tinst 's) '(:hooked 9)))))))))
        (unwind-protect
             (progn
               (setq *clos-go* t)
               (dotimes (i 120)
                 (funcall (if (evenp i) redef-primary-1 redef-primary-2))
                 (funcall redef-around-1)
                 (funcall redef-svuc)
                 (when (zerop (mod i 4))
                   (funcall redef-class)
                   (funcall redef-inline))))
          (setq *clos-stop* t))
        (dolist (th callers)
          (check (eq (mt:join-thread th) t))))))

  ;; 2. EQL-specialized GF cache stays consistent across superclass changes under load.
  (let ((left (make-symbol "EQL-LEFT"))
        (right (make-symbol "EQL-RIGHT"))
        (leaf (make-symbol "EQL-LEAF"))
        (gf-name (make-symbol "EQL-CPL-GF")))
    (eval `(defclass ,left () ()))
    (eval `(defclass ,right () ()))
    (eval `(defclass ,leaf (,left ,right) ()))
    (eval `(defgeneric ,gf-name (obj tag)
             (:method ((obj ,left) (tag (eql ':k))) ':left)
             (:method ((obj ,right) (tag (eql ':k))) ':right)))
    (let ((inst (make-instance leaf))
          (to-lr (compile nil `(lambda () (defclass ,leaf (,left ,right) ()))))
          (to-rl (compile nil `(lambda () (defclass ,leaf (,right ,left) ())))))
      (setq *clos-go* nil *clos-stop* nil)
      (let ((callers
              (loop :repeat 2
                    :collect (mt:make-thread
                              (lambda ()
                                (loop :until *clos-go*)
                                (loop :until *clos-stop*
                                      :always (member (funcall (fdefinition gf-name) inst ':k)
                                                      '(:left :right))))))))
        (unwind-protect
             (progn
               (setq *clos-go* t)
               (dotimes (i 80)
                 (cond ((evenp i)
                        (funcall to-rl)
                        (check (eq (funcall (fdefinition gf-name) inst ':k) ':right)))
                       (t
                        (funcall to-lr)
                        (check (eq (funcall (fdefinition gf-name) inst ':k) ':left))))))
          (setq *clos-stop* t))
        (dolist (th callers)
          (check (eq (mt:join-thread th) t))))))

  ;; 3. Concurrent first-time finalization (and recovery after an aborted compute-slots)
  ;;    delivers both wrapper and default-initargs to every caller.
  (let ((abort-meta (make-symbol "ABORT-META"))
        (cell (list t)))
    (eval `(defclass ,abort-meta (standard-class) ()))
    (eval `(defmethod miser-mop:validate-superclass ((c ,abort-meta) (s standard-class)) t))
    (eval `(defmethod miser-mop:compute-slots :before ((c ,abort-meta))
             (when (car ',cell)
               (setf (car ',cell) nil)
               (throw 'abort-finalize ':aborted))))
    (let* ((forward (make-symbol "FWD-SUPER"))
           (cls-name (make-symbol "LAZY-FINAL-CLS")))
      (eval `(defclass ,cls-name (,forward)
               ((d :initarg :d))
               (:metaclass ,abort-meta)
               (:default-initargs :d 77)))
      (check (eq (catch 'abort-finalize
                   (eval `(defclass ,forward () ())))
                 ':aborted))
      (let ((cls (find-class cls-name)))
        (check (not (miser-mop:class-finalized-p cls)))
        (let ((values (%in-parallel-thunks
                       (loop :repeat 4
                             :collect (lambda ()
                                        (slot-value (make-instance cls) 'd))))))
          (check (equal values '(77 77 77 77)))))))

  ;; 4. update-instance-for-redefined-class taking a user mutex does not deadlock
  ;;    with another thread holding that mutex while touching an obsolete instance.
  (let ((uirc-cls (make-symbol "UIRC-LOCK-CLS"))
        (mutex (mt:make-mutex :name "uirc-user-lock"))
        (locked (mt:make-semaphore))
        (entered (mt:make-semaphore))
        (proceed (mt:make-semaphore)))
    (eval `(defclass ,uirc-cls () ((a :initarg :a :initform 1))))
    (let ((i1 (make-instance uirc-cls :a 10))
          (i2 (make-instance uirc-cls :a 20)))
      (eval `(defclass ,uirc-cls () ((a :initarg :a :initform 1) (b :initform 2))))
      (eval `(defmethod update-instance-for-redefined-class :after
                 ((obj ,uirc-cls) added discarded plist &rest initargs)
               (declare (ignore added discarded plist initargs))
               (when (eql (slot-value obj 'a) 10)
                 (mt:signal-semaphore ,entered)
                 (mt:with-mutex (,mutex) nil))))
      (let ((t2 (mt:make-thread
                 (lambda ()
                   (mt:with-mutex (mutex)
                     (mt:signal-semaphore locked)
                     (mt:wait-on-semaphore entered :timeout 5)
                     (mt:signal-semaphore proceed)
                     (slot-value i2 'b))))))
        (check (mt:wait-on-semaphore locked :timeout 5))
        (let ((t1 (mt:make-thread (lambda () (slot-value i1 'b)))))
          (check (mt:wait-on-semaphore proceed :timeout 5))
          (check (eql (mt:join-thread t1 :timeout 5) 2))
          (check (eql (mt:join-thread t2 :timeout 5) 2))))))

  ;; 5. Rejected DEFGENERIC preserves cached dispatch, and an error in DEFMETHOD
  ;;    does not hold *CLOS-LOCK* while condition handlers run.
  (let ((cached-gf (make-symbol "CACHED-GF"))
        (handler-entered (mt:make-semaphore))
        (handler-release (mt:make-semaphore)))
    (eval `(defgeneric ,cached-gf (x)))
    (eval `(defmethod ,cached-gf ((x integer)) (1+ x)))
    (check (eql (funcall (fdefinition cached-gf) 5) 6))
    (check (handler-case (progn (eval `(defgeneric ,cached-gf (x y))) nil)
             (error () t)))
    (let ((before (miser-ext:get-bytes-consed))
          (fn (fdefinition cached-gf)))
      (dotimes (i 500)
        (funcall fn i))
      (check (< (- (miser-ext:get-bytes-consed) before) 16384)))
    (let ((bad-thread
            (mt:make-thread
             (lambda ()
               (block escaped
                 (handler-bind
                     ((error (lambda (c)
                               (declare (ignore c))
                               (mt:signal-semaphore handler-entered)
                               (mt:wait-on-semaphore handler-release :timeout 5)
                               (return-from escaped ':handled))))
                   (eval `(defmethod ,cached-gf ((x integer) (y integer)) (+ x y)))))))))
      (check (mt:wait-on-semaphore handler-entered :timeout 5))
      (unwind-protect
           (let ((other-gf (make-symbol "OTHER-GF")))
             (eval `(defmethod ,other-gf ((x symbol)) x))
             (check (eq (funcall (fdefinition other-gf) ':ok) ':ok)))
        (mt:signal-semaphore handler-release))
      (check (eq (mt:join-thread bad-thread :timeout 5) ':handled))))

  ;; 6. Adding/removing methods that widen the dispatch profile or add EQL keys
  ;;    under load never caches a specialized method on an unspecialized key, and
  ;;    an aborted invalidation preserves custom discriminating functions and recovers.
  (let ((plain (make-symbol "PROF-PLAIN"))
        (special (make-symbol "PROF-SPECIAL"))
        (gf-name (make-symbol "PROF-GF")))
    (eval `(defclass ,plain () ()))
    (eval `(defclass ,special (,plain) ()))
    (eval `(defgeneric ,gf-name (a b)
             (:method ((a t) (b t)) ':plain)))
    (let* ((p-inst (make-instance plain))
           (s-inst (make-instance special))
           (add-spec (compile nil `(lambda () (defmethod ,gf-name ((a t) (b ,special)) ':special))))
           (add-eql (compile nil `(lambda () (defmethod ,gf-name ((a (eql ':hit)) (b t)) ':eql)))))
      (setq *clos-go* nil *clos-stop* nil)
      (let ((callers
              (loop :repeat 3
                    :collect (mt:make-thread
                              (lambda ()
                                (loop :until *clos-go*)
                                (loop :until *clos-stop*
                                      :always (and (eq (funcall (fdefinition gf-name) ':miss p-inst)
                                                       ':plain)
                                                   (member (funcall (fdefinition gf-name) ':miss s-inst)
                                                           '(:plain :special))
                                                   (member (funcall (fdefinition gf-name) ':hit p-inst)
                                                           '(:plain :eql)))))))))
        (unwind-protect
             (progn
               (setq *clos-go* t)
               (loop :repeat 120 :do
                 (funcall add-spec)
                 (funcall add-eql)
                 (let ((gf (fdefinition gf-name)))
                   (remove-method gf (find-method gf '() (list (find-class 't) (find-class special))))
                   (remove-method gf (find-method gf '() (list (miser-mop:intern-eql-specializer ':hit)
                                                               (find-class 't)))))))
          (setq *clos-stop* t))
        (dolist (th callers)
          (check (eq (mt:join-thread th :timeout 5) t))))))

  (let ((custom-gf-cls (make-symbol "CUSTOM-DISC-GF"))
        (custom-gf (make-symbol "CUSTOM-DISC-FN"))
        (hits (list 0))
        (abort-arm (list nil)))
    (eval `(defclass ,custom-gf-cls (standard-generic-function) ()
             (:metaclass miser-mop:funcallable-standard-class)))
    (eval `(defmethod miser-mop:compute-discriminating-function :around ((gf ,custom-gf-cls))
             (when (car ',abort-arm)
               (setf (car ',abort-arm) nil)
               (throw 'abort-cdf ':aborted))
             (let ((next (call-next-method)))
               (lambda (&rest args)
                 (incf (car ',hits))
                 (apply next args)))))
    (eval `(defgeneric ,custom-gf (x) (:generic-function-class ,custom-gf-cls)))
    (eval `(defmethod ,custom-gf ((x t)) ':base))
    (check (eq (funcall (fdefinition custom-gf) 1) ':base))
    (setf (car abort-arm) t)
    (check (eq (catch 'abort-cdf
                 (eval `(defmethod ,custom-gf ((x integer)) ':int)))
               ':aborted))
    (let ((before-hits (car hits)))
      (check (eq (funcall (fdefinition custom-gf) 1) ':int))
      (check (eq (funcall (fdefinition custom-gf) 1) ':int))
      (check (>= (- (car hits) before-hits) 2))))

  ;; 7. Redefining an existing class to inherit from a concurrently defined class
  ;;    must not clobber the new superclass with a forward-referenced placeholder;
  ;;    compute-default-initargs sees new class-slots on initial and repeat finalization.
  (let ((cdi-meta (make-symbol "CDI-META"))
        (cdi-cls (make-symbol "CDI-CLS")))
    (eval `(defclass ,cdi-meta (standard-class) ()))
    (eval `(defmethod miser-mop:validate-superclass ((c ,cdi-meta) (s standard-class)) t))
    (eval `(defmethod miser-mop:compute-default-initargs ((c ,cdi-meta))
             (let ((count (length (miser-mop:class-slots c))))
               (cons (list ':n count (lambda () count)) (call-next-method)))))
    (eval `(defclass ,cdi-cls () ((n :initarg :n)) (:metaclass ,cdi-meta)))
    (check (eql (slot-value (make-instance cdi-cls) 'n) 1))
    (eval `(defclass ,cdi-cls () ((n :initarg :n) (extra)) (:metaclass ,cdi-meta)))
    (check (eql (slot-value (make-instance cdi-cls) 'n) 2)))

  (loop :repeat 40 :do
    (let* ((sub (make-symbol "EXISTING-SUB"))
           (sup (make-symbol "NEW-SUPER"))
           (redef-sub (compile nil `(lambda () (defclass ,sub (,sup) ()))))
           (def-sup (compile nil `(lambda () (defclass ,sup () ((k :initform 11)))))))
      (eval `(defclass ,sub () ()))
      (%in-parallel-thunks (list redef-sub def-sup))
      (check (eq (class-of (find-class sup)) (find-class 'standard-class)))
      (check (eql (slot-value (make-instance sub) 'k) 11))))

  ;; 8. Concurrent DEFINE-CONDITION registers every condition class cleanly,
  ;;    and redefining a supertype updates subtype effective-slot caches cleanly.
  (loop :repeat 25 :do
    (let* ((names (loop :repeat 4 :collect (make-symbol "CONC-COND")))
           (definers (mapcar (lambda (n)
                               (compile nil `(lambda ()
                                               (define-condition ,n (simple-error)
                                                 ((tag :initarg :tag :initform ',n))))))
                             names)))
      (%in-parallel-thunks definers)
      (dolist (n names)
        (let ((c (make-condition (find-class n))))
          (check (typep c n))
          (check (eq (slot-value c 'tag) n))))))
  (let ((cbase (make-symbol "COND-BASE"))
        (csub (make-symbol "COND-SUB")))
    (eval `(define-condition ,cbase (error) ((v :initform 1))))
    (eval `(define-condition ,csub (,cbase) ()))
    (let ((to-1 (compile nil `(lambda () (define-condition ,cbase (error) ((v :initform 1))))))
          (to-2 (compile nil `(lambda () (define-condition ,cbase (error) ((v :initform 2)))))))
      (setq *clos-go* nil *clos-stop* nil)
      (let ((maker (mt:make-thread
                    (lambda ()
                      (loop :until *clos-go*)
                      (loop :until *clos-stop*
                            :always (member (slot-value (make-condition csub) 'v) '(1 2)))))))
        (unwind-protect
             (progn
               (setq *clos-go* t)
               (dotimes (i 80)
                 (cond ((evenp i)
                        (funcall to-2)
                        (check (eql (slot-value (make-condition csub) 'v) 2)))
                       (t
                        (funcall to-1)
                        (check (eql (slot-value (make-condition csub) 'v) 1))))))
          (setq *clos-stop* t))
        (check (eq (mt:join-thread maker :timeout 5) t)))))

  ;; 9. Racing DEFGENERIC with DEFMETHOD preserves DEFGENERIC's options;
  ;;    concurrent obsolete-instance reads wait for added slot initialization;
  ;;    concurrent first use finalizes once; and class UPDATE-DEPENDENT /
  ;;    :ALLOCATION :CLASS initforms run outside *CLOS-LOCK*.
  (loop :repeat 40 :do
    (let* ((gname (make-symbol "RACE-ORDER-GF"))
           (dg (compile nil `(lambda ()
                               (defgeneric ,gname (a b &key k1 k2)
                                 (:argument-precedence-order b a)))))
           (dm (compile nil `(lambda ()
                               (defmethod ,gname ((a integer) (b t) &key k1 k2)
                                 (declare (ignore a b k1 k2))
                                 ':first-arg)))))
      (%in-parallel-thunks (list dg dm))
      (eval `(defmethod ,gname ((a t) (b integer) &key k1 k2)
               (declare (ignore a b k1 k2))
               ':second-arg))
      (let ((gf (fdefinition gname)))
        (check (equal (miser-mop:generic-function-argument-precedence-order gf) '(b a)))
        (check (eq (funcall gf 1 2 :k1 t) ':second-arg)))))

  (loop :repeat 40 :do
    (let ((mcls (make-symbol "CONC-MIG-CLS")))
      (eval `(defclass ,mcls () ((a :initform 1))))
      (let ((inst (make-instance mcls)))
        (eval `(defclass ,mcls () ((a :initform 1) (b :initform 99))))
        (let ((vals (%in-parallel-thunks (loop :repeat 4 :collect (lambda () (slot-value inst 'b))))))
          (check (equal vals '(99 99 99 99)))))))

  ;; Linked obsolete objects reading each other during migration, and reading a
  ;; retained slot on the SAME migrating instance while holding a user mutex,
  ;; must both complete without deadlocking.
  (loop :repeat 15 :do
    (let ((peer-cls (make-symbol "LINKED-MIG-CLS")))
      (eval `(defclass ,peer-cls () ((peer :initarg :peer :initform nil) (v :initarg :v))))
      (let ((o1 (make-instance peer-cls :v 10))
            (o2 (make-instance peer-cls :v 20)))
        (setf (slot-value o1 'peer) o2
              (slot-value o2 'peer) o1)
        (eval `(defclass ,peer-cls () ((peer :initarg :peer :initform nil)
                                       (v :initarg :v)
                                       (sum :initform 0))))
        (eval `(defmethod update-instance-for-redefined-class :after
                   ((obj ,peer-cls) added discarded plist &rest initargs)
                 (declare (ignore added discarded plist initargs))
                 (setf (slot-value obj 'sum)
                       (+ (slot-value obj 'v) (slot-value (slot-value obj 'peer) 'v)))))
        (setq *clos-go* nil)
        (let ((t1 (mt:make-thread (lambda () (loop :until *clos-go*) (slot-value o1 'sum))))
              (t2 (mt:make-thread (lambda () (loop :until *clos-go*) (slot-value o2 'sum)))))
          (setq *clos-go* t)
          (check (eql (mt:join-thread t1 :timeout 5) 30))
          (check (eql (mt:join-thread t2 :timeout 5) 30))))))

  (let ((same-cls (make-symbol "SAME-INST-MIG-CLS"))
        (mutex (mt:make-mutex :name "same-inst-lock"))
        (locked (mt:make-semaphore))
        (entered (mt:make-semaphore))
        (proceed (mt:make-semaphore)))
    (eval `(defclass ,same-cls () ((retained :initarg :retained))))
    (let ((inst (make-instance same-cls :retained 42)))
      (eval `(defclass ,same-cls () ((retained :initarg :retained) (added :initform 7))))
      (eval `(defmethod update-instance-for-redefined-class :after
                 ((obj ,same-cls) added discarded plist &rest initargs)
               (declare (ignore added discarded plist initargs))
               (mt:signal-semaphore ,entered)
               (mt:with-mutex (,mutex) nil)))
      (let ((t2 (mt:make-thread
                 (lambda ()
                   (mt:with-mutex (mutex)
                     (mt:signal-semaphore locked)
                     (check (mt:wait-on-semaphore entered :timeout 5))
                     (mt:signal-semaphore proceed)
                     (slot-value inst 'retained))))))
        (check (mt:wait-on-semaphore locked :timeout 5))
        (let ((t1 (mt:make-thread (lambda () (slot-value inst 'added)))))
          (check (mt:wait-on-semaphore proceed :timeout 5))
          (check (eql (mt:join-thread t2 :timeout 5) 42))
          (check (eql (mt:join-thread t1 :timeout 5) 7))))))

  (let ((fmeta (make-symbol "ONCE-FINAL-META"))
        (fcount (list 0)))
    (eval `(defclass ,fmeta (standard-class) ()))
    (eval `(defmethod miser-mop:validate-superclass ((c ,fmeta) (s standard-class)) t))
    (eval `(defmethod miser-mop:finalize-inheritance :before ((c ,fmeta))
             (incf (car ',fcount))))
    (loop :repeat 30 :do
      (setf (car fcount) 0)
      (let ((anon (make-instance fmeta :name (make-symbol "ANON-CLS")
                                 :direct-superclasses (list (find-class 'standard-object))
                                 :direct-slots '())))
        (%in-parallel-thunks (loop :repeat 4 :collect (lambda () (make-instance anon))))
        (check (eql (car fcount) 1)))))

  (let ((dep-cls (make-symbol "DEP-LOCK-CLS"))
        (dep-obj (list ':dep))
        (dep-mutex (mt:make-mutex :name "dep-user-lock"))
        (dep-locked (mt:make-semaphore))
        (dep-entered (mt:make-semaphore))
        (dep-proceed (mt:make-semaphore))
        (other-cls (make-symbol "OTHER-UNFINAL-CLS")))
    (eval `(defclass ,dep-cls () ((x :initform 1))))
    (miser-mop:add-dependent (find-class dep-cls) dep-obj)
    (eval `(defmethod miser-mop:update-dependent ((meta standard-class) (dep (eql ',dep-obj)) &rest args)
             (declare (ignore meta args))
             (mt:signal-semaphore ,dep-entered)
             (mt:with-mutex (,dep-mutex) nil)))
    (let* ((anon (make-instance 'standard-class :name other-cls
                                :direct-superclasses (list (find-class 'standard-object))
                                :direct-slots '()))
           (t2 (mt:make-thread
                (lambda ()
                  (mt:with-mutex (dep-mutex)
                    (mt:signal-semaphore dep-locked)
                    (check (mt:wait-on-semaphore dep-entered :timeout 5))
                    (mt:signal-semaphore dep-proceed)
                    (class-name (class-of (make-instance anon))))))))
      (check (mt:wait-on-semaphore dep-locked :timeout 5))
      (let ((t1 (mt:make-thread
                 (lambda ()
                   (eval `(defclass ,dep-cls () ((x :initform 2))))
                   ':redefined))))
        (check (mt:wait-on-semaphore dep-proceed :timeout 5))
        (check (eq (mt:join-thread t1 :timeout 5) ':redefined))
        (check (eq (mt:join-thread t2 :timeout 5) other-cls)))))

  (let ((shared-cls (make-symbol "SHARED-INIT-CLS"))
        (helper-cls (make-symbol "SHARED-HELPER-CLS")))
    (eval `(defclass ,helper-cls () ((v :initarg :v))))
    (eval `(defclass ,shared-cls ()
             ((s :allocation :class
                 :initform (mt:join-thread
                            (mt:make-thread
                             (lambda ()
                               (slot-value (make-instance ',helper-cls :v 55) 'v)))
                            :timeout 5)))))
    (check (eql (slot-value (make-instance shared-cls) 's) 55)))

  ;; 10. Repeated redefinitions under concurrent slot reads never corrupt retained
  ;;     slots; layout shifts during migration re-resolve slot locations by name;
  ;;     lock cycles on added slots time out cleanly; and UPDATE-DEPENDENT runs
  ;;     with interrupts enabled on normal exit.
  (let* ((multi-mig (make-symbol "MULTI-MIG-CLS"))
         (add-1 (compile nil `(lambda ()
                                (defclass ,multi-mig ()
                                  ((p1 :initform -1) (id :initarg :id) (e1 :initform -2))))))
         (add-2 (compile nil `(lambda ()
                                (defclass ,multi-mig ()
                                  ((p1 :initform -1) (p2 :initform -3) (id :initarg :id)))))))
    (eval `(defclass ,multi-mig () ((id :initarg :id))))
    (let ((instances (loop :for k :below 24 :collect (make-instance multi-mig :id (+ 100 k)))))
      (setq *clos-go* nil *clos-stop* nil)
      (let ((readers
              (loop :repeat 4
                    :collect (mt:make-thread
                              (lambda ()
                                (loop :until *clos-go*)
                                (loop :until *clos-stop*
                                      :always (loop :for k :from 0
                                                    :for inst :in instances
                                                    :always (eql (slot-value inst 'id) (+ 100 k)))))))))
        (unwind-protect
             (progn
               (setq *clos-go* t)
               (dotimes (i 40)
                 (funcall (if (evenp i) add-1 add-2))))
          (setq *clos-stop* t))
        (dolist (th readers)
          (check (eq (mt:join-thread th :timeout 5) t)))
        (loop :for k :from 0 :for inst :in instances
              :do (check (eql (slot-value inst 'id) (+ 100 k)))))))

  (let ((shift-cls (make-symbol "SHIFT-WAIT-CLS"))
        (entered (mt:make-semaphore))
        (release (mt:make-semaphore)))
    (eval `(defclass ,shift-cls () ((a :initform 11))))
    (let ((inst (make-instance shift-cls)))
      (eval `(defclass ,shift-cls () ((a :initform 11) (b :initform 22))))
      (eval `(defmethod update-instance-for-redefined-class :before
                 ((obj ,shift-cls) added discarded plist &rest initargs)
               (declare (ignore discarded plist initargs))
               (when (member 'b added)
                 (mt:signal-semaphore ,entered)
                 (mt:wait-on-semaphore ,release :timeout 5))))
      (let ((t1 (mt:make-thread (lambda () (slot-value inst 'b)))))
        (check (mt:wait-on-semaphore entered :timeout 5))
        (let ((t2 (mt:make-thread (lambda () (slot-value inst 'b)))))
          (sleep 0.01)
          ;; Shift B from index 1 to index 2 while T2 is waiting on T1's migration.
          (eval `(defclass ,shift-cls () ((pad :initform 99) (a :initform 11) (b :initform 22))))
          (mt:signal-semaphore release)
          (check (eql (mt:join-thread t1 :timeout 5) 22))
          (check (eql (mt:join-thread t2 :timeout 5) 22))))))

  (let ((cycle-cls (make-symbol "CYCLE-WAIT-CLS"))
        (mutex (mt:make-mutex :name "cycle-added-slot-lock"))
        (locked (mt:make-semaphore))
        (entered (mt:make-semaphore)))
    (eval `(defclass ,cycle-cls () ((a :initform 1))))
    (let ((inst (make-instance cycle-cls)))
      (eval `(defclass ,cycle-cls () ((a :initform 1) (added :initform 5))))
      (eval `(defmethod update-instance-for-redefined-class :before
                 ((obj ,cycle-cls) added discarded plist &rest initargs)
               (declare (ignore added discarded plist initargs))
               (mt:signal-semaphore ,entered)
               (mt:with-mutex (,mutex) nil)))
      (let ((t2 (mt:make-thread
                 (lambda ()
                   (mt:with-mutex (mutex)
                     (mt:signal-semaphore locked)
                     (check (mt:wait-on-semaphore entered :timeout 5))
                     (handler-case (progn (slot-value inst 'added) ':unexpected)
                       (unbound-slot () ':unbound)))))))
        (check (mt:wait-on-semaphore locked :timeout 5))
        (let ((t1 (mt:make-thread (lambda () (slot-value inst 'added)))))
          (check (eq (mt:join-thread t2 :timeout 5) ':unbound))
          (check (eql (mt:join-thread t1 :timeout 5) 5))))))

  (let ((int-dep-cls (make-symbol "INT-DEP-CLS"))
        (int-dep (list ':int-dep))
        (timed-out (list nil)))
    (eval `(defclass ,int-dep-cls () ((x :initform 1))))
    (miser-mop:add-dependent (find-class int-dep-cls) int-dep)
    (eval `(defmethod miser-mop:update-dependent ((meta standard-class) (d (eql ',int-dep)) &rest args)
             (declare (ignore meta args))
             (handler-case (mt:with-timeout 0.02 (sleep 5))
               (mt:timeout () (setf (car ',timed-out) t)))))
    (eval `(defclass ,int-dep-cls () ((x :initform 2))))
    (check (car timed-out)))

  ;; Inconsistent CPL in DEFCLASS signals with *CLOS-LOCK* already released.
  (let ((ca (make-symbol "CPL-A"))
        (cb (make-symbol "CPL-B"))
        (cx (make-symbol "CPL-X"))
        (cy (make-symbol "CPL-Y"))
        (bad (make-symbol "CPL-BAD"))
        (entered (mt:make-semaphore))
        (release (mt:make-semaphore)))
    (eval `(defclass ,ca () ()))
    (eval `(defclass ,cb () ()))
    (eval `(defclass ,cx (,ca ,cb) ()))
    (eval `(defclass ,cy (,cb ,ca) ()))
    (let ((t1 (mt:make-thread
               (lambda ()
                 (block escaped
                   (handler-bind
                       ((error (lambda (c)
                                 (declare (ignore c))
                                 (mt:signal-semaphore entered)
                                 (mt:wait-on-semaphore release :timeout 5)
                                 (return-from escaped ':handled))))
                     (eval `(defclass ,bad (,cx ,cy) ()))))))))
      (check (mt:wait-on-semaphore entered :timeout 5))
      (unwind-protect
           (let ((probe (make-symbol "CPL-PROBE-GF")))
             (eval `(defmethod ,probe ((x symbol)) x))
             (check (eq (funcall (fdefinition probe) ':free) ':free)))
        (mt:signal-semaphore release))
      (check (eq (mt:join-thread t1 :timeout 5) ':handled))))

  ;; Concurrent bit stores, partial-word FILL, REPLACE, and BIT-BOOLE keep
  ;; disjoint slices of shared 64-bit words intact.
  (let* ((bits (make-array 192 :element-type 'bit))
         (short-zeros (make-array 13 :element-type 'bit :initial-element 0))
         (short-pat #*0110011001100)
         (long-zeros (make-array 76 :element-type 'bit :initial-element 0))
         (long-pat (make-array 76 :element-type 'bit)))
    (dotimes (i 192)
      (setf (sbit bits i) (logand i 1)))
    (dotimes (i 76)
      (setf (sbit long-pat i) (if (zerop (mod i 3)) 1 0)))
    (let ((expected (copy-seq bits)))
      (flet ((apply-worker (worker target rounds)
               (let ((t-prefix (make-array 15 :element-type 'bit :displaced-to target))
                     (t-mid (make-array 66 :element-type 'bit :displaced-to target
                                           :displaced-index-offset 32)))
                 (dotimes (r rounds)
                   (ecase worker
                     ((0)
                      (setf (sbit target 16) 0 (sbit target 16) 1)
                      (setf (sbit target 17) 1 (sbit target 17) 0)
                      (setf (sbit target 48) 0 (sbit target 48) 1)
                      (setf (sbit target 49) 1 (sbit target 49) 0)
                      (setf (sbit target 190) 0 (sbit target 190) 1))
                     ((1)
                      (setf (aref target 18) 0 (aref target 18) 1)
                      (setf (aref target 52) 1 (aref target 52) 0)
                      (setf (aref target 191) 0 (aref target 191) 1))
                     ((2)
                      (setf (bit t-mid 0) 0 (bit t-mid 0) 1)
                      (setf (bit t-mid 1) 1 (bit t-mid 1) 0)
                      (setf (bit t-mid 64) 0 (bit t-mid 64) 1)
                      (setf (bit t-mid 65) 1 (bit t-mid 65) 0))
                     ((3)
                      (fill target 0 :start 20 :end 31)
                      (fill target 1 :start 20 :end 31))
                     ((4)
                      (fill target 1 :start 56 :end 72)
                      (fill target 0 :start 56 :end 72))
                     ((5)
                      (replace target short-zeros :start1 35 :end1 47 :start2 1)
                      (replace target short-pat :start1 35 :end1 47 :start2 1))
                     ((6)
                      (replace target long-zeros :start1 100 :end1 175 :start2 1)
                      (replace target long-pat :start1 100 :end1 175 :start2 1))
                     ((7)
                      (bit-not t-prefix t)))))))
        (%in-parallel 8 (lambda (worker) (apply-worker worker bits 400)))
        (dotimes (worker 8)
          (apply-worker worker expected 2))
        (check (equal bits expected)))))

  ;; While another thread evaluates an added slot's initform, SLOT-BOUNDP waits
  ;; for it and new values are not lost, whether or not caches are warm.
  (dolist (warm '(nil t))
    (let ((settle-cls (make-symbol "SETTLE-WAIT-CLS"))
          (slot-b (make-symbol "SETTLE-B"))
          (armed (list nil))
          (entered (mt:make-semaphore))
          (release (mt:make-semaphore))
          (boundp (compile nil '(lambda (object) (slot-boundp object 'b)))))
      (eval `(defclass ,settle-cls () ((a :initform 11))))
      (let ((tested (make-instance settle-cls))
            (written (make-instance settle-cls))
            (accessed (make-instance settle-cls))
            (other (make-instance settle-cls)))
        (eval `(defclass ,settle-cls ()
                 ((a :initform 11)
                  (b :accessor ,slot-b
                     :initform (progn
                                 (when (shiftf (car ',armed) nil)
                                   (mt:signal-semaphore ,entered)
                                   (mt:wait-on-semaphore ,release :timeout 5))
                                 22)))))
        (let ((write-b (compile nil `(lambda (object) (setf (,slot-b object) 5)))))
          (when warm
            (check (funcall boundp other))
            (funcall write-b other))
          (flet ((during-migration (object function)
                   (setf (car armed) t)
                   (let ((t1 (mt:make-thread (lambda () (slot-value object 'a)))))
                     (check (mt:wait-on-semaphore entered :timeout 5))
                     (let ((t2 (mt:make-thread (lambda () (funcall function object)))))
                       (sleep 0.01)
                       (mt:signal-semaphore release)
                       (check (eql (mt:join-thread t1 :timeout 5) 11))
                       (mt:join-thread t2 :timeout 5)))))
            (check (during-migration tested boundp))
            (during-migration written (lambda (object) (setf (slot-value object 'b) 5)))
            (check (eql (slot-value written 'b) 5))
            (during-migration accessed write-b)
            (check (eql (slot-value accessed 'b) 5))))))))
