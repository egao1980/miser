(defpackage #:miser-internal/sockets/sockets
  (:use #:cl #:miser-internal/kernel/primitives)
  (:import-from #:miser-internal/kernel/early-macros #:parse-body)
  (:import-from #:miser-internal/kernel/strings #:ensure-simple-string #:string-octets)
  (:import-from #:miser-internal/streams/base #:checked-end)
  (:import-from #:miser-internal/streams/streams #:make-fd-stream #:fd-input-buffered-p)
  (:import-from #:miser-ext #:finalize #:lock-package)
  (:import-from #:miser-internal/kernel/locks #:make-lock #:with-lock #:call-with-system-lock)
  (:import-from #:miser-internal/sockets/conditions
                #:would-block-error-p #:signal-os-socket-error #:signal-socket-stream-error)
  (:import-from #:miser-internal/sockets/addresses
                #:check-family #:u8-vector-p #:resolve-single-address #:family-wildcard)
  (:import-from #:miser-socket
                #:address-family #:resolve-host
                #:socket #:socketp
                #:tcp-socket #:tcp-socket-p
                #:tcp-listener #:tcp-listener-p
                #:udp-socket #:udp-socket-p
                #:socket-open-p #:socket-family
                #:with-socket-descriptor
                #:detach-socket-descriptor
                #:socket-stream #:make-socket-stream #:udp-connected-p
                #:socket-local-address #:socket-peer-address
                #:socket-close #:socket-shutdown #:with-socket
                #:tcp-connect #:tcp-listen #:tcp-accept
                #:udp-open #:socket-send #:socket-receive
                #:socket-option #:wait-for-input
                #:socket-error #:socket-stream-error
                #:socket-timeout-error #:host-not-found-error)
  (:documentation
   "TCP clients and listeners, UDP datagram sockets, duplex socket streams,
socket options, and readiness polling for MISER-SOCKET.

Every socket holds a shared descriptor handle (%HANDLE) that owns the OS
descriptor, tracks active in-flight operations with a reference count, and
ensures OS-CLOSE runs exactly once across SOCKET-CLOSE, CL:CLOSE on an
attached stream, shallow structure copies, and garbage-collector finalization."))

(in-package #:miser-internal/sockets/sockets)

;;;; Option constants (must match src/layout.lisp; tape headers enforce MISER_ABI_FINGERPRINT)

(defconstant +opt-reuse-address+ 1)
(defconstant +opt-nodelay+ 2)
(defconstant +opt-keepalive+ 3)
(defconstant +opt-broadcast+ 4)
(defconstant +opt-ipv6-only+ 5)
(defconstant +opt-receive-timeout+ 6)
(defconstant +opt-send-timeout+ 7)
(defconstant +opt-receive-buffer+ 8)
(defconstant +opt-send-buffer+ 9)
(defconstant +opt-exclusive-address+ 10)

;;;; Starting Winsock

;;; On Windows the socket and lookup primitives need Winsock started. The VM
;;; leaves that to this file, so that a program without MISER-SOCKET never
;;; loads ws2_32.dll: it is loaded and started when this file is loaded and
;;; when a world that holds it starts, and at no other time. The library is
;;; never closed, which would unload it and undo the start. If Winsock does
;;; not start, the socket functions signal errors of WSANOTINITIALISED.
(defun %start-winsock ()
  (when (member ':windows *features*)
    (let* ((library (%primitive 'foreign-library-open "ws2_32.dll"))
           (startup (%primitive 'foreign-library-symbol library "WSAStartup"))
           ;; int WSAStartup(WORD version, WSADATA *data), in the FOREIGN-TYPE-
           ;; codes of src/layout.lisp: S32, then U16 and POINTER.
           (signature (make-array 3 :element-type '(unsigned-byte 8)
                                    :initial-contents '(5 2 10)))
           ;; A WSADATA is 408 bytes at most.
           (data (%primitive 'foreign-alloc 408)))
      ;; Version 2.2.
      (%primitive 'foreign-call startup signature (vector #x0202 data))
      (%primitive 'foreign-free data))))

(%start-winsock)
(pushnew '%start-winsock miser-internal/kernel/system:*system-init-functions*)

;;;; World generation tracking

;;; Every saved world restart increments *GENERATION* via *SYSTEM-INIT-FUNCTIONS*.
;;; Handles created in an earlier process have a stale generation and are treated
;;; as already closed without touching their old OS descriptor numbers.
(defvar *generation* 0)

(defun %advance-generation ()
  (setq *generation* (+ *generation* 1)))

(pushnew '%advance-generation miser-internal/kernel/system:*system-init-functions*)

;;;; Descriptor ownership handle

;;; A %HANDLE is the single owner of an OS socket descriptor. Both the SOCKET
;;; struct (and any COPY-STRUCTURE of it) and any attached stream's cleanup
;;; reference the same %HANDLE. The finalizer on %HANDLE captures only BOX, a
;;; cons (FD . NIL), never %HANDLE itself, so %HANDLE is collected once both
;;; socket and stream are unreachable.
(defstruct (%handle (:constructor %make-raw-handle (fd box generation))
                    (:copier nil))
  fd
  box
  generation
  (closed-p nil)
  (refs 0)
  (stream nil)
  (closing-stream nil)
  (lock (make-lock)))

(defun %new-handle (fd)
  (let* ((box (cons fd nil))
         (handle (%make-raw-handle fd box *generation*)))
    (finalize handle
              (lambda ()
                (let ((f (car box)))
                  (when f
                    (setf (car box) nil)
                    (%primitive 'os-close f))))
              :dont-save t)
    handle))

(defun %handle-live-p (handle)
  "True if HANDLE belongs to the current process generation and is not closed.
Caller holds (%HANDLE-LOCK HANDLE) or performs an advisory read."
  (and (eql (%handle-generation handle) *generation*)
       (not (%handle-closed-p handle))
       (%handle-fd handle)
       t))

(declaim (inline %retire-handle %mark-handle-closed-locked))

(defun %retire-handle (handle)
  "Take the descriptor from HANDLE, which is closed from then on, and return
NIL. The finalizer of HANDLE holds only its box, so emptying the box disarms
it without a search of the finalizer registry; its entry goes when HANDLE
dies. Caller holds (%HANDLE-LOCK HANDLE), and closes the descriptor or hands
it on."
  (setf (%handle-closed-p handle) t
        (%handle-fd handle) nil
        (car (%handle-box handle)) nil)
  nil)

(defun %closed-socket-error (socket operation)
  (error 'socket-error
         :kind ':bad-file-descriptor
         :socket socket
         :operation operation
         :detail (format nil "~S is closed." socket)))

(defun %invalid-argument-error (operation detail &optional socket)
  (error 'socket-error
         :kind ':invalid-argument
         :socket socket
         :operation operation
         :detail detail))

(defun %idle-socket-problem (handle)
  "Return NIL if HANDLE is open with no attached stream and no operation in
progress, so that its descriptor can get a new sole user; else :CLOSED,
:EXISTS, or :BUSY. Caller holds (%HANDLE-LOCK HANDLE)."
  (cond ((not (%handle-live-p handle)) ':closed)
        ((%handle-stream handle) ':exists)
        ((> (%handle-refs handle) 0) ':busy)))

(defun %idle-socket-error (problem socket operation)
  "Signal the SOCKET-ERROR for PROBLEM, which %IDLE-SOCKET-PROBLEM returned."
  (case problem
    ((:closed) (%closed-socket-error socket operation))
    ((:exists)
     (%invalid-argument-error operation
                              (format nil "~S already has an attached stream." socket)
                              socket))
    (t
     (%invalid-argument-error operation
                              (format nil "~S has an active raw socket operation in progress." socket)
                              socket))))

(defun %handle-open-p (handle)
  (with-lock ((%handle-lock handle))
    (%handle-live-p handle)))

(defun %acquire-fd (socket operation &key (allow-stream t))
  (let* ((handle (%socket-handle socket))
         (problem nil)
         (fd (with-lock ((%handle-lock handle))
               (let ((f (and (%handle-live-p handle) (%handle-fd handle))))
                 (cond ((null f) (setq problem ':closed) nil)
                       ((and (not allow-stream) (%handle-stream handle))
                        (setq problem ':has-stream) nil)
                       (t (setf (%handle-refs handle) (+ (%handle-refs handle) 1))
                          f))))))
    (cond ((eq problem ':closed)
           (%closed-socket-error socket operation))
          ((eq problem ':has-stream)
           (%invalid-argument-error
            operation
            (format nil "~S has an attached stream; use stream I/O or open with :ELEMENT-TYPE NIL."
                    socket)
            socket))
          (t fd))))

(defun %acquire-stream-fd (handle stream socket)
  (let ((fd (with-lock ((%handle-lock handle))
              (let ((f (and (%handle-live-p handle) (%handle-fd handle))))
                (when f
                  (setf (%handle-refs handle) (+ (%handle-refs handle) 1)))
                f))))
    (unless fd
      (error 'socket-stream-error
             :kind ':bad-file-descriptor
             :stream stream :socket socket :operation "stream I/O"
             :detail (format nil "~S is closed." stream)))
    fd))

(defun %claim-stream-close (handle)
  "Atomically claim single-closer ownership of HANDLE's attached stream before
flushing. Returns T for the winning closer and NIL for all others."
  (with-lock ((%handle-lock handle))
    (cond ((or (not (%handle-live-p handle)) (%handle-closing-stream handle)) nil)
          (t (setf (%handle-closing-stream handle) t)
             t))))

(defun %release-fd (handle)
  (let ((close-fd nil))
    (with-lock ((%handle-lock handle))
      (setf (%handle-refs handle) (- (%handle-refs handle) 1))
      (when (and (= (%handle-refs handle) 0)
                 (%handle-closed-p handle)
                 (%handle-fd handle))
        (when (eql (%handle-generation handle) *generation*)
          (setq close-fd (%handle-fd handle)))
        (%retire-handle handle)))
    (when close-fd
      (%primitive 'os-close close-fd)))
  nil)

(defmacro %with-socket-fd ((fd-var socket operation &key (allow-stream t)) &body body)
  (let ((sock-var (gensym "SOCKET"))
        (handle-var (gensym "HANDLE")))
    `(let* ((,sock-var ,socket)
            (,handle-var (%socket-handle ,sock-var))
            (,fd-var (%acquire-fd ,sock-var ,operation :allow-stream ,allow-stream)))
       (unwind-protect (progn ,@body)
         (%release-fd ,handle-var)))))

(defun %finish-close-handle (handle close-fd wake-fd closed-now)
  "Complete closing HANDLE outside %HANDLE-LOCK. When WAKE-FD is non-NIL, the
caller incremented REFS by 1 so the descriptor stays pinned during OS-SHUTDOWN."
  (when wake-fd
    (unwind-protect
         (%primitive 'os-shutdown wake-fd 2)
      (%release-fd handle)))
  (when close-fd
    (%primitive 'os-close close-fd))
  closed-now)

(defun %mark-handle-closed-locked (handle)
  "Mark an open HANDLE closed under %HANDLE-LOCK and return (VALUES CLOSE-FD WAKE-FD).
If operations are active, increment REFS to pin WAKE-FD across OS-SHUTDOWN so
%RELEASE-FD cannot close and recycle it before OS-SHUTDOWN executes."
  (setf (%handle-closed-p handle) t)
  (let ((fd (%handle-fd handle)))
    (cond ((null fd) (values nil nil))
          ((= (%handle-refs handle) 0)
           (%retire-handle handle)
           (values fd nil))
          (t
           (setf (%handle-refs handle) (+ (%handle-refs handle) 1))
           (values nil fd)))))

(defun %close-handle (handle)
  "Mark HANDLE closed and close its OS descriptor once no operations reference
it. If operations are active, hold a temporary reference while calling
OS-SHUTDOWN to unblock them and let the last %RELEASE-FD perform OS-CLOSE.
Return T if this call transitioned the handle from open to closed, else NIL."
  (let ((close-fd nil)
        (wake-fd nil)
        (closed-now nil))
    (unwind-protect
         (progn
           (call-with-system-lock
            (%handle-lock handle)
            (lambda ()
              (cond ((not (eql (%handle-generation handle) *generation*))
                     ;; Stale handle from a saved world: never close its old OS fd.
                     (%retire-handle handle))
                    ((not (%handle-closed-p handle))
                     (setq closed-now t)
                     (multiple-value-setq (close-fd wake-fd)
                       (%mark-handle-closed-locked handle))))))
           closed-now)
      (when (or wake-fd close-fd)
        (%finish-close-handle handle close-fd wake-fd closed-now)))))

;;;; Socket structures

(defstruct (socket (:constructor nil)
                   (:predicate socketp)
                   (:copier nil)
                   (:conc-name %socket-)
                   (:print-object %print-socket))
  "The base structure of all MISER-SOCKET sockets."
  handle
  family)

(defstruct (tcp-socket (:include socket)
                       (:constructor %make-tcp-socket (handle family))
                       (:predicate tcp-socket-p)
                       (:copier nil)
                       (:conc-name %tcp-))
  "A connected TCP stream socket.")

(defstruct (tcp-listener (:include socket)
                         (:constructor %make-tcp-listener (handle family))
                         (:predicate tcp-listener-p)
                         (:copier nil)
                         (:conc-name %listener-))
  "A listening TCP server socket."
  (accept-lock (make-lock)))

(defstruct (udp-socket (:include socket)
                       (:constructor %make-udp-socket (handle family connected-p))
                       (:predicate udp-socket-p)
                       (:copier nil)
                       (:conc-name %udp-))
  "A UDP datagram socket."
  (connected-p nil))

(setf (documentation 'socketp 'function) "True if OBJECT is a socket.")
(setf (documentation 'tcp-socket-p 'function) "True if OBJECT is a TCP socket.")
(setf (documentation 'tcp-listener-p 'function) "True if OBJECT is a TCP listener.")
(setf (documentation 'udp-socket-p 'function) "True if OBJECT is a UDP socket.")

(defun %print-socket (socket stream)
  (print-unreadable-object (socket stream :type t :identity t)
    (let* ((handle (%socket-handle socket))
           (fd (and handle (%handle-live-p handle) (%handle-fd handle))))
      (format stream "~A ~:[closed~;fd ~D~]" (%socket-family socket) fd fd))))

;;;; Validation helpers

(defun %check-socket (object)
  (unless (socketp object)
    (error 'type-error :datum object :expected-type 'socket))
  object)

(defun %check-port (port)
  (unless (typep port '(integer 0 65535))
    (error 'type-error :datum port :expected-type '(integer 0 65535)))
  port)

(defun %timeout-microseconds (timeout)
  "Convert TIMEOUT (NIL or a nonnegative real in seconds) to NIL or
microseconds as a nonnegative integer."
  (cond ((null timeout) nil)
        ((and (realp timeout) (>= timeout 0))
         (cond ((= timeout 0) 0)
               (t (max 1 (values (round (* timeout 1000000)))))))
        (t (error 'type-error :datum timeout :expected-type '(or null (real 0))))))

(defun %family-number (family)
  (ecase family
    ((:ipv4) 4)
    ((:ipv6) 6)))

;;;; Inspection and lifecycle

(defun socket-open-p (socket)
  "True if SOCKET has not been closed."
  (%check-socket socket)
  (%handle-open-p (%socket-handle socket)))

(defun socket-family (socket)
  "Return the address family of SOCKET: :IPV4 or :IPV6."
  (%check-socket socket)
  (%socket-family socket))

(defun socket-stream (socket)
  "Return the stream attached to the TCP SOCKET, or NIL if none was created."
  (unless (tcp-socket-p socket)
    (error 'type-error :datum socket :expected-type 'tcp-socket))
  (%handle-stream (%socket-handle socket)))

(defun udp-connected-p (socket)
  "True if the UDP SOCKET is connected to a default remote peer."
  (unless (udp-socket-p socket)
    (error 'type-error :datum socket :expected-type 'udp-socket))
  (and (%udp-connected-p socket) t))

(defun make-socket-stream (socket &key (element-type 'character) (external-format ':utf-8)
                                    (buffering ':full))
  "Create, attach, and return a duplex stream on the TCP SOCKET. Closing the
stream closes the socket, and closing the socket closes the stream. Signal an
error if SOCKET is closed, already has a stream, or has active raw I/O."
  (unless (tcp-socket-p socket)
    (error 'type-error :datum socket :expected-type 'tcp-socket))
  (let* ((handle (%socket-handle socket))
         (problem nil)
         (stream
           (with-lock ((%handle-lock handle))
             (setq problem (%idle-socket-problem handle))
             (unless problem
               (let* ((owner (vector
                              (lambda () (%handle-open-p handle))
                              (lambda (st) (%acquire-stream-fd handle st socket))
                              (lambda () (%release-fd handle))
                              (lambda () (%claim-stream-close handle))))
                      (s (make-fd-stream (%handle-fd handle)
                                         :direction ':io
                                         :element-type element-type
                                         :external-format external-format
                                         :buffering buffering
                                         :duplex t
                                         :close-fd nil
                                         :owner owner
                                         :error-handler (lambda (st code)
                                                          (signal-socket-stream-error st socket code))
                                         :cleanup (lambda (st abort)
                                                    (declare (ignore st abort))
                                                    (%close-handle handle)))))
                 (setf (%handle-stream handle) s)
                 s)))))
    (when problem
      (%idle-socket-error problem socket "make-socket-stream"))
    stream))

(defun socket-close (socket &key abort)
  "Close SOCKET (and its attached stream, if any). Calling SOCKET-CLOSE on an
already-closed socket is a safe no-op returning NIL; closing an open socket
returns T. If ABORT is true, discard buffered stream output before closing."
  (%check-socket socket)
  (let ((handle (%socket-handle socket))
        (stream nil)
        (aborted-stream nil)
        (close-fd nil)
        (wake-fd nil)
        (closed-now nil))
    (unwind-protect
         (progn
           (call-with-system-lock
            (%handle-lock handle)
            (lambda ()
              (cond ((not (eql (%handle-generation handle) *generation*))
                     (%retire-handle handle))
                    ((%handle-closed-p handle) nil)
                    ((and (%handle-stream handle) (not abort))
                     ;; Hand off to CL:CLOSE whose FD-CLOSE atomically claims close via
                     ;; %CLAIM-STREAM-CLOSE before flushing and calling %CLOSE-HANDLE.
                     (unless (%handle-closing-stream handle)
                       (setq stream (%handle-stream handle))))
                    (t
                     ;; Atomically close a raw socket, or abort a stream socket even if
                     ;; another thread is stalled flushing inside CL:CLOSE.
                     (when (%handle-stream handle)
                       (setf (%handle-closing-stream handle) t)
                       (setq aborted-stream (%handle-stream handle)))
                     (setq closed-now t)
                     (multiple-value-setq (close-fd wake-fd)
                       (%mark-handle-closed-locked handle))))))
           (cond (stream
                  (close stream :abort nil)
                  t)
                 (t closed-now)))
      (when (or wake-fd close-fd)
        (%finish-close-handle handle close-fd wake-fd closed-now))
      (when aborted-stream
        (close aborted-stream :abort t)))))

(defun socket-shutdown (socket direction)
  "Shut down communication on SOCKET in DIRECTION (:INPUT, :OUTPUT, or :IO),
flushing any buffered output on :OUTPUT or :IO, and return SOCKET."
  (let ((how (case direction
               ((:input) 0)
               ((:output) 1)
               ((:io) 2)
               (otherwise (error 'type-error :datum direction
                                             :expected-type '(member :input :output :io))))))
    (%check-socket socket)
    (let ((stream (and (tcp-socket-p socket) (%handle-stream (%socket-handle socket)))))
      (when (and stream (member direction '(:output :io)) (open-stream-p stream))
        (finish-output stream)))
    (%with-socket-fd (fd socket "shutdown")
      (let ((code (%primitive 'os-shutdown fd how)))
        (when (< code 0)
          (signal-os-socket-error code :socket socket :operation "shutdown"))))
    socket))

(defmacro with-socket ((variable socket-form &key abort) &body body)
  "Evaluate BODY with VARIABLE bound to the socket returned by SOCKET-FORM,
closing it with SOCKET-CLOSE on exit."
  (multiple-value-bind (declarations forms) (parse-body body)
    `(let ((,variable ,socket-form))
       ,@declarations
       (unwind-protect (progn ,@forms)
         (when ,variable
           (socket-close ,variable :abort ,abort))))))

(defun %call-with-socket-descriptor (function socket)
  (%check-socket socket)
  (%with-socket-fd (fd socket "with-socket-descriptor")
    (let ((descriptor (%primitive 'os-socket-descriptor fd)))
      (when (< descriptor 0)
        (signal-os-socket-error descriptor :socket socket
                                           :operation "with-socket-descriptor"))
      (funcall function descriptor))))

(defmacro with-socket-descriptor ((variable socket) &body body)
  "Evaluate BODY with VARIABLE bound to the operating system's descriptor of
SOCKET, a non-negative integer: the file descriptor on POSIX, the SOCKET on
Windows. Use it to call the system's socket functions, through MISER-FFI for
example.

BODY borrows the descriptor: it stays open, and its number is not reused,
until BODY and every other operation that uses SOCKET have ended. If SOCKET
is closed meanwhile, the connection is shut down at once, and the descriptor
is closed when the last of them ends, which need not be when this BODY exits.
Borrowing gives neither exclusive access nor a live connection: other threads
can still read from, write to, and close SOCKET, and the peer can go away.

SOCKET keeps the descriptor: do not close it, and do not use it after BODY
exits. What BODY does with the descriptor bypasses Miser. Calls from other
threads interleave with BODY's. An attached stream can hold input that BODY
will not see and output that is not yet sent, and never sees what BODY reads.
Miser expects a blocking descriptor: if BODY makes it non-blocking, it must
make it blocking again before SOCKET or its stream is used through Miser, in
this thread or another.

Signal SOCKET-ERROR if SOCKET is closed. To keep the descriptor, see
DETACH-SOCKET-DESCRIPTOR."
  (let ((fn (gensym "SOCKET-DESC")))
    `(flet ((,fn (,variable) ,@body))
       (declare (%trusted-dynamic-extent #',fn))
       (%call-with-socket-descriptor #',fn ,socket))))

(defun detach-socket-descriptor (socket)
  "Transfer the ownership of SOCKET's descriptor to the caller and return it,
as WITH-SOCKET-DESCRIPTOR binds it. SOCKET is a TCP socket, a listener, or a
UDP socket. It must be open, with no attached stream and no operation in
progress in any thread; otherwise signal SOCKET-ERROR and leave SOCKET as it
was.

On return SOCKET, and every copy of it, is closed as far as Miser can tell,
but nothing was shut down or closed. The caller closes the descriptor, with
close on POSIX and closesocket on Windows. Miser never does: not when SOCKET
is closed again, and not when it becomes garbage. Use it to hand a socket to
foreign code for good, such as an event loop."
  (%check-socket socket)
  (let ((handle (%socket-handle socket))
        (problem nil)
        (descriptor nil)
        (depth (%primitive 'cleanup-depth)))
    ;; The VM handles no interrupt while the cleanup depth is above 0, so an
    ;; interrupt unwinds this call either before the transfer, with SOCKET as
    ;; it was, or once the caller has the descriptor.
    (%primitive 'set-cleanup-depth (+ depth 1))
    (with-lock ((%handle-lock handle))
      (setq problem (%idle-socket-problem handle))
      (unless problem
        (setq descriptor (%primitive 'os-detach-socket (%handle-fd handle)))
        (when (>= descriptor 0)
          (%retire-handle handle))))
    (%primitive 'set-cleanup-depth depth)
    (cond (problem
           (%idle-socket-error problem socket "detach-socket-descriptor"))
          ((< descriptor 0)
           (signal-os-socket-error descriptor :socket socket
                                              :operation "detach-socket-descriptor"))
          (t descriptor))))

(defun socket-local-address (socket)
  "Return the local IP address (as a 4- or 16-byte u8-vector) and local port
number of SOCKET as two values."
  (%check-socket socket)
  (%with-socket-fd (fd socket "socket-local-address")
    (let ((result (%primitive 'os-socket-address fd nil)))
      (when (and (integerp result) (< result 0))
        (signal-os-socket-error result :socket socket :operation "socket-local-address"))
      (values (svref result 0) (svref result 1)))))

(defun socket-peer-address (socket)
  "Return the remote peer IP address (as a 4- or 16-byte u8-vector) and port
number of SOCKET as two values."
  (%check-socket socket)
  (%with-socket-fd (fd socket "socket-peer-address")
    (let ((result (%primitive 'os-socket-address fd t)))
      (when (and (integerp result) (< result 0))
        (signal-os-socket-error result :socket socket :operation "socket-peer-address"))
      (values (svref result 0) (svref result 1)))))

;;;; Socket options

(defun %option-spec (option)
  (case option
    ((:reuse-address) (values +opt-reuse-address+ ':bool))
    ((:nodelay) (values +opt-nodelay+ ':bool))
    ((:keepalive) (values +opt-keepalive+ ':bool))
    ((:broadcast) (values +opt-broadcast+ ':bool))
    ((:ipv6-only) (values +opt-ipv6-only+ ':bool))
    ((:receive-timeout) (values +opt-receive-timeout+ ':timeout))
    ((:send-timeout) (values +opt-send-timeout+ ':timeout))
    ((:receive-buffer) (values +opt-receive-buffer+ ':size))
    ((:send-buffer) (values +opt-send-buffer+ ':size))
    (otherwise
     (error 'type-error
            :datum option
            :expected-type '(member :reuse-address :nodelay :keepalive
                             :broadcast :ipv6-only :receive-timeout :send-timeout
                             :receive-buffer :send-buffer)))))

(defun %set-fd-option (fd option value &optional socket)
  (multiple-value-bind (id kind) (%option-spec option)
    (let* ((raw (case kind
                  ((:bool) (and value t))
                  ((:timeout) (or (%timeout-microseconds value) 0))
                  ((:size)
                   (unless (typep value '(integer 1))
                     (error 'type-error :datum value :expected-type '(integer 1)))
                   value)))
           (code (%primitive 'os-socket-option fd id raw)))
      (when (< code 0)
        (signal-os-socket-error code :socket socket :operation "set socket option"))
      value)))

(defun socket-option (socket option)
  "Return the value of OPTION on SOCKET. Supported options are :REUSE-ADDRESS,
:NODELAY, :KEEPALIVE, :BROADCAST, :IPV6-ONLY (booleans), :RECEIVE-TIMEOUT,
:SEND-TIMEOUT (nonnegative seconds, or NIL if unset), and :RECEIVE-BUFFER,
:SEND-BUFFER (bytes)."
  (%check-socket socket)
  (multiple-value-bind (id kind) (%option-spec option)
    (%with-socket-fd (fd socket "socket-option")
      (let ((raw (%primitive 'os-get-socket-option fd id)))
        (when (< raw 0)
          (signal-os-socket-error raw :socket socket :operation "socket-option"))
        (case kind
          ((:bool) (not (zerop raw)))
          ((:timeout) (cond ((zerop raw) nil) (t (/ raw 1000000))))
          ((:size) raw))))))

(defun (setf socket-option) (value socket option)
  "Set OPTION on SOCKET to VALUE and return VALUE."
  (%check-socket socket)
  (%with-socket-fd (fd socket "(setf socket-option)")
    (%set-fd-option fd option value socket)))

;;;; TCP connect, listen, accept

(defun %connect-fd (fd address port timeout-us deadline)
  "Start a single connect on FD to ADDRESS and PORT with optional TIMEOUT-US /
DEADLINE. If interrupted without unwinding, resume waiting on the in-progress
connect (passing NIL address) rather than calling connect() a second time."
  (let* ((initial-rem (cond ((null timeout-us) nil)
                            ((= timeout-us 0) 0)
                            (t (max 0 (- deadline (get-internal-real-time))))))
         (code (%primitive 'os-connect-timeout fd address port initial-rem)))
    (cond (code code)
          (t
           (loop
             (let* ((rem (cond ((null timeout-us) nil)
                               ((= timeout-us 0) 0)
                               (t (max 0 (- deadline (get-internal-real-time))))))
                    (res (%primitive 'os-connect-timeout fd nil 0 rem)))
               (when res
                 (return res))))))))

(defun %pair-candidates (remote-list local-list host)
  "Pair each candidate in REMOTE-LIST with the first compatible-family address
in LOCAL-LIST (or NIL if LOCAL-LIST is NIL). Signal HOST-NOT-FOUND-ERROR if no
compatible pair exists."
  (cond ((null local-list)
         (mapcar (lambda (r) (cons r nil)) remote-list))
        (t
         (let ((pairs '()))
           (dolist (remote remote-list)
             (let* ((fam (address-family remote))
                    (local (find fam local-list :key 'address-family)))
               (when local
                 (push (cons remote local) pairs))))
           (unless pairs
             (error 'host-not-found-error :host host))
           (nreverse pairs)))))

(defun %windows-p ()
  (and (member ':win32 *features*) t))

(defun %accept-fd (listener timeout-us fd-box)
  "Accept one client descriptor from LISTENER using non-blocking accept and
bounded 50 ms poll slices for both timed and untimed calls, ensuring mixed
concurrent acceptors never see stale non-blocking mode and listener close or
thread interrupts cancel promptly on both POSIX and Windows. Store any accepted
descriptor into (CAR FD-BOX) while holding the accept lock with interrupts
deferred so an unwind before returning cannot leak it."
  (let ((deadline (and timeout-us (+ (get-internal-real-time) timeout-us)))
        (handle (%socket-handle listener)))
    (loop
      (let ((res
              (%with-socket-fd (fd listener "accept")
                (let ((r nil))
                  (call-with-system-lock
                   (%listener-accept-lock listener)
                   (lambda ()
                     (cond ((%handle-closed-p handle) (setq r ':closed))
                           (t (setq r (%primitive 'os-accept-nonblocking fd))
                              (when (and r (>= r 0))
                                (cond ((%handle-closed-p handle)
                                       (%primitive 'os-close r)
                                       (setq r ':closed))
                                      (t (setf (car fd-box) r))))))))
                  (cond ((eq r ':closed) ':closed)
                        ((null r) ':interrupted)
                        ((>= r 0) r)
                        ((would-block-error-p r)
                         (let ((rem (cond (deadline (- deadline (get-internal-real-time)))
                                          (t 50000))))
                           (cond ((and timeout-us (or (= timeout-us 0) (<= rem 0)))
                                  ':timeout)
                                 (t
                                  (let ((polled (%primitive 'os-poll (vector fd) (min rem 50000))))
                                    (cond ((not (%handle-live-p handle)) ':closed)
                                          ((and (integerp polled) (< polled 0))
                                           (signal-os-socket-error polled :socket listener
                                                                          :operation "accept"))
                                          (t ':retry)))))))
                        ((not (%handle-live-p handle)) ':closed)
                        (t (signal-os-socket-error r :socket listener :operation "accept")))))))
        (cond ((integerp res) (return res))
              ((eq res ':closed)
               (%closed-socket-error listener "accept"))
              ((eq res ':timeout)
               (error 'socket-timeout-error
                      :socket listener :operation "accept"
                      :detail "Accept timed out."))
              ((and (eq res ':interrupted)
                    timeout-us
                    (or (= timeout-us 0) (>= (get-internal-real-time) deadline)))
               (error 'socket-timeout-error
                      :socket listener :operation "accept"
                      :detail "Accept timed out.")))))))

;; Enter UNWIND-PROTECT before acquiring the OS descriptor so no function-entry
;; safepoint or heap allocation can unwind and leak an unwrapped descriptor.
(macrolet ((with-new-fd ((fd-var fd-form) &body body)
             (let ((handle (gensym "HANDLE"))
                   (sock (gensym "SOCK"))
                   (committed (gensym "COMMITTED")))
               `(let ((,fd-var nil)
                      (,handle nil)
                      (,sock nil)
                      (,committed nil))
                  (macrolet ((commit-socket (handle-var constructor-form
                                             &key element-type external-format buffering)
                               `(progn
                                  (setq ,',handle (%new-handle ,',fd-var)
                                        ,',fd-var nil
                                        ,',sock (let ((,handle-var ,',handle))
                                                  ,constructor-form))
                                  ,@(when element-type
                                      `((when ,element-type
                                          (make-socket-stream ,',sock
                                                              :element-type ,element-type
                                                              :external-format ,external-format
                                                              :buffering ,buffering))))
                                  (setq ,',committed t)
                                  ,',sock))
                             (commit-tcp-socket (family element-type external-format buffering)
                               (let ((h (gensym "HANDLE")))
                                 `(commit-socket ,h (%make-tcp-socket ,h ,family)
                                    :element-type ,element-type
                                    :external-format ,external-format
                                    :buffering ,buffering))))
                    (unwind-protect
                         (progn
                           (setq ,fd-var ,fd-form)
                           ,@body)
                      (unless ,committed
                        (cond (,sock (socket-close ,sock :abort t))
                              (,handle (%close-handle ,handle))
                              ((and ,fd-var (>= ,fd-var 0))
                               (%primitive 'os-close ,fd-var))))))))))
  (defun tcp-connect (host port &key timeout receive-timeout send-timeout
                        (nodelay nil nodelay-p) keepalive
                        local-host local-port family
                        (element-type 'character) (external-format ':utf-8) (buffering ':full))
    "Connect a TCP socket to HOST and PORT and return a TCP-SOCKET.
HOST may be a hostname, IP literal string, or 4-/16-byte octet vector.
TIMEOUT limits the connection attempt in seconds; RECEIVE-TIMEOUT and
SEND-TIMEOUT set SO_RCVTIMEO and SO_SNDTIMEO after connection establishment.
When ELEMENT-TYPE is non-NIL (default CHARACTER), a duplex stream is attached
and accessible via SOCKET-STREAM; pass :ELEMENT-TYPE NIL for a raw TCP socket."
    (%check-port port)
    (when local-port
      (%check-port local-port))
    (check-family family)
    (let* ((timeout-us (%timeout-microseconds timeout))
           (receive-timeout-us (%timeout-microseconds receive-timeout))
           (send-timeout-us (%timeout-microseconds send-timeout))
           (local-candidates (and local-host (resolve-host local-host :family family)))
           (remote-candidates (resolve-host host :family family))
           (pairs (%pair-candidates remote-candidates local-candidates host))
           (deadline (and timeout-us (> timeout-us 0)
                          (+ (get-internal-real-time) timeout-us)))
           (last-error nil))
      (do ((tail pairs (cdr tail)))
          ((null tail))
        (let* ((pair (car tail))
               (remaining-count (length tail))
               (remote (car pair))
               (local-addr (cdr pair))
               (addr-family (address-family remote)))
          (with-new-fd (fd (%primitive 'os-socket (%family-number addr-family) nil))
            (cond ((< fd 0)
                   (setq last-error fd))
                  (t
                   (when nodelay-p
                     (%set-fd-option fd ':nodelay nodelay))
                   (when keepalive
                     (%set-fd-option fd ':keepalive t))
                   (let ((bind-code (cond ((or local-addr local-port)
                                           (%primitive 'os-bind fd
                                                       (or local-addr (family-wildcard addr-family))
                                                       (or local-port 0)))
                                          (t 0))))
                     (cond ((< bind-code 0)
                            (setq last-error bind-code))
                           (t
                            (let* ((now (get-internal-real-time))
                                   (attempt-deadline
                                     (cond ((null deadline) nil)
                                           ((= remaining-count 1) deadline)
                                           (t (+ now (max 1 (floor (max 0 (- deadline now))
                                                                   remaining-count))))))
                                   (code (%connect-fd fd remote port timeout-us attempt-deadline)))
                              (cond ((= code 0)
                                     ;; Apply receive/send timeouts after connect so SO_SNDTIMEO on Linux
                                     ;; never interferes with connection establishment.
                                     (when receive-timeout-us
                                       (%set-fd-option fd ':receive-timeout receive-timeout))
                                     (when send-timeout-us
                                       (%set-fd-option fd ':send-timeout send-timeout))
                                     (return-from tcp-connect
                                       (commit-tcp-socket addr-family
                                                          element-type external-format buffering)))
                                    (t
                                     (setq last-error code)
                                     (when (and timeout-us
                                                (or (= timeout-us 0)
                                                    (and deadline (>= (get-internal-real-time) deadline))))
                                       (return)))))))))))))
      (signal-os-socket-error last-error :operation "connect")))

  (defun tcp-listen (host port &key (backlog 128)
                       (reuse-address (not (%windows-p)))
                       (ipv6-only nil ipv6-only-p) family)
    "Create a TCP-LISTENER bound to HOST (or NIL for the wildcard address) and
PORT (0 selects an ephemeral port). BACKLOG sets the listen queue length.
REUSE-ADDRESS sets SO_REUSEADDR (default T on POSIX for TIME_WAIT restarts,
NIL on Windows where exclusive binding is used unless explicitly opted in).
IPV6-ONLY controls IPV6_V6ONLY for IPv6 listeners."
    (%check-port port)
    (check-family family)
    (unless (typep backlog '(integer 0))
      (error 'type-error :datum backlog :expected-type '(integer 0)))
    (let* ((bind-addr (resolve-single-address host :family family))
           (addr-family (address-family bind-addr)))
      (with-new-fd (fd (%primitive 'os-socket (%family-number addr-family) nil))
        (when (< fd 0)
          (signal-os-socket-error fd :operation "socket"))
        (cond (reuse-address
               (%set-fd-option fd ':reuse-address t))
              ((%windows-p)
               (let ((code (%primitive 'os-socket-option fd +opt-exclusive-address+ t)))
                 (when (< code 0)
                   (signal-os-socket-error code :operation "set socket option")))))
        (when (and ipv6-only-p (eq addr-family ':ipv6))
          (%set-fd-option fd ':ipv6-only ipv6-only))
        (let ((code (%primitive 'os-bind fd bind-addr port)))
          (when (< code 0)
            (signal-os-socket-error code :operation "bind")))
        (let ((code (%primitive 'os-listen fd backlog)))
          (when (< code 0)
            (signal-os-socket-error code :operation "listen")))
        (commit-socket handle (%make-tcp-listener handle addr-family)))))

  (defun tcp-accept (listener &key timeout (element-type 'character)
                       (external-format ':utf-8) (buffering ':full))
    "Accept the next incoming connection on LISTENER and return a TCP-SOCKET.
If TIMEOUT (nonnegative seconds) is given and no connection arrives in time,
signal SOCKET-TIMEOUT-ERROR. ELEMENT-TYPE, EXTERNAL-FORMAT, and BUFFERING
configure the attached stream as in TCP-CONNECT."
    (unless (tcp-listener-p listener)
      (error 'type-error :datum listener :expected-type 'tcp-listener))
    (let ((timeout-us (%timeout-microseconds timeout))
          (fd-box (cons nil nil)))
      (unwind-protect
           (with-new-fd (fd (progn
                              (%accept-fd listener timeout-us fd-box)
                              (let ((accepted (car fd-box)))
                                (setf (car fd-box) nil)
                                accepted)))
             (commit-tcp-socket (%socket-family listener)
                                element-type external-format buffering))
        (when (car fd-box)
          (%primitive 'os-close (car fd-box))))))

  ;;;; UDP sockets and datagram / raw transfer

  (defun udp-open (&key host port local-host local-port broadcast reuse-address
                     receive-timeout send-timeout family)
    "Open and return a UDP-SOCKET. Supply LOCAL-HOST and/or LOCAL-PORT to bind a
local endpoint, and HOST and PORT to connect the socket to a default peer.
BROADCAST sets SO_BROADCAST, REUSE-ADDRESS sets SO_REUSEADDR, and
RECEIVE-TIMEOUT and SEND-TIMEOUT set SO_RCVTIMEO and SO_SNDTIMEO."
    (check-family family)
    (when (or (and host (null port)) (and port (null host)))
      (%invalid-argument-error
       "udp-open"
       "Both :HOST and :PORT must be supplied together for a connected UDP socket."))
    (when port
      (%check-port port))
    (when local-port
      (%check-port local-port))
    (let* ((receive-timeout-us (%timeout-microseconds receive-timeout))
           (send-timeout-us (%timeout-microseconds send-timeout))
           (local-candidates (and local-host (resolve-host local-host :family family)))
           (remote-candidates (and host (resolve-host host :family family)))
           (pair (cond ((and remote-candidates local-candidates)
                        (first (%pair-candidates remote-candidates local-candidates host)))
                       (remote-candidates (cons (first remote-candidates) nil))
                       (local-candidates (cons nil (first local-candidates)))
                       (t (cons nil nil))))
           (remote-addr (car pair))
           (local-addr (cdr pair))
           (sock-family (or (and remote-addr (address-family remote-addr))
                            (and local-addr (address-family local-addr))
                            family
                            ':ipv4)))
      (with-new-fd (fd (%primitive 'os-socket (%family-number sock-family) t))
        (when (< fd 0)
          (signal-os-socket-error fd :operation "socket"))
        (when broadcast
          (%set-fd-option fd ':broadcast t))
        (when reuse-address
          (%set-fd-option fd ':reuse-address t))
        (when receive-timeout-us
          (%set-fd-option fd ':receive-timeout receive-timeout))
        (when send-timeout-us
          (%set-fd-option fd ':send-timeout send-timeout))
        (when (or local-addr local-port)
          (let ((code (%primitive 'os-bind fd
                                  (or local-addr (family-wildcard sock-family))
                                  (or local-port 0))))
            (when (< code 0)
              (signal-os-socket-error code :operation "bind"))))
        (when (and remote-addr port)
          (let ((code (loop
                        (let ((r (%primitive 'os-connect-timeout fd remote-addr port nil)))
                          (when r
                            (return r))))))
            (when (< code 0)
              (signal-os-socket-error code :operation "connect"))))
        (commit-socket handle
                       (%make-udp-socket handle sock-family (and remote-addr port t)))))))

(defun %send-bytes (buffer start end)
  "Return (values bytes-object byte-start byte-end) suitable for OS-SEND-TO or
WRITE-BYTES from BUFFER[START..END)."
  (unless (vectorp buffer)
    (error 'type-error :datum buffer :expected-type 'vector))
  (let ((end (checked-end (length buffer) start end)))
    (cond ((u8-vector-p buffer)
           (values buffer start end))
          ((stringp buffer)
           (let ((octets (string-octets (ensure-simple-string buffer) start end)))
             (values octets 0 (length octets))))
          (t
           (let* ((count (- end start))
                  (copy (make-array count :element-type '(unsigned-byte 8))))
             (dotimes (i count (values copy 0 count))
               (let ((b (aref buffer (+ start i))))
                 (unless (typep b '(unsigned-byte 8))
                   (error 'type-error :datum b :expected-type '(unsigned-byte 8)))
                 (setf (aref copy i) b))))))))

(defun socket-send (socket buffer &key (start 0) end host port)
  "Send elements START to END of BUFFER (an octet vector or string) on SOCKET
and return the number of bytes sent. For an unconnected UDP-SOCKET (or to
override a connected UDP-SOCKET's destination), supply both HOST and PORT.
Raw TCP sends require a TCP-SOCKET opened without an attached stream."
  (unless (or (udp-socket-p socket) (tcp-socket-p socket))
    (error 'type-error :datum socket :expected-type '(or udp-socket tcp-socket)))
  (when (or (and host (null port)) (and port (null host)))
    (%invalid-argument-error "send" "Both :HOST and :PORT must be supplied together." socket))
  (when (and host (not (udp-socket-p socket)))
    (%invalid-argument-error "send" "Destination :HOST and :PORT are only valid on UDP sockets." socket))
  (when port
    (%check-port port))
  ;; Validate buffer and resolve destination BEFORE acquiring the fd reference.
  (multiple-value-bind (bytes s e) (%send-bytes buffer start end)
    (let ((dest (and host (resolve-single-address host :family (%socket-family socket)))))
      (%with-socket-fd (fd socket "send" :allow-stream nil)
        (let* ((handle (%socket-handle socket))
               (udp-p (udp-socket-p socket))
               (sent
                 (loop
                   (unless (%handle-live-p handle)
                     (%closed-socket-error socket "send"))
                   (let ((n (cond (udp-p (%primitive 'os-send-to fd bytes s e dest port))
                                  (t (%primitive 'write-bytes fd bytes s e)))))
                     (when n
                       (return n))))))
          (when (< sent 0)
            (unless (%handle-live-p handle)
              (%closed-socket-error socket "send"))
            (signal-os-socket-error sent :socket socket :operation "send"))
          sent)))))

(defun %check-octet-destination (buffer)
  (unless (and (vectorp buffer)
               (or (u8-vector-p buffer)
                   (subtypep '(unsigned-byte 8) (array-element-type buffer))))
    (error 'type-error :datum buffer :expected-type '(vector (unsigned-byte 8))))
  buffer)

(defun socket-receive (socket buffer &key (start 0) end)
  "Receive bytes from SOCKET into BUFFER[START..END), where BUFFER is a vector
whose element type can hold (UNSIGNED-BYTE 8) octets.
For a UDP-SOCKET, return (VALUES COUNT REMOTE-ADDRESS REMOTE-PORT).
For a TCP-SOCKET (opened without an attached stream), return (VALUES COUNT NIL NIL)."
  (unless (or (udp-socket-p socket) (tcp-socket-p socket))
    (error 'type-error :datum socket :expected-type '(or udp-socket tcp-socket)))
  (%check-octet-destination buffer)
  (let* ((end (checked-end (length buffer) start end))
         (direct (u8-vector-p buffer))
         (target (cond (direct buffer)
                       (t (make-array (- end start) :element-type '(unsigned-byte 8)))))
         (ts (cond (direct start) (t 0)))
         (te (cond (direct end) (t (- end start)))))
    (%with-socket-fd (fd socket "receive" :allow-stream nil)
      (let* ((handle (%socket-handle socket))
             (res
               (cond ((udp-socket-p socket)
                      ;; Poll in bounded slices before recvfrom so closing an unconnected
                      ;; UDP socket (which OS-SHUTDOWN cannot wake on Windows) cancels
                      ;; promptly and never accepts datagrams after close.
                      (let* ((rcvtimeo (%primitive 'os-get-socket-option fd +opt-receive-timeout+))
                             (deadline (and (> rcvtimeo 0) (+ (get-internal-real-time) rcvtimeo)))
                             (poll-fds (vector fd)))
                        (loop
                          (unless (%handle-live-p handle)
                            (%closed-socket-error socket "receive"))
                          (let* ((rem (cond (deadline (- deadline (get-internal-real-time)))
                                            (t 50000)))
                                 (slice (cond (deadline (max 0 (min 50000 rem)))
                                              (t 50000)))
                                 (polled (%primitive 'os-poll poll-fds slice)))
                            (cond ((not (%handle-live-p handle))
                                   (%closed-socket-error socket "receive"))
                                  ((and (integerp polled) (< polled 0))
                                   (signal-os-socket-error polled :socket socket :operation "receive"))
                                  ((and polled (svref polled 0))
                                   (return))
                                  ((and deadline (>= (get-internal-real-time) deadline))
                                   (error 'socket-timeout-error
                                          :socket socket :operation "receive"
                                          :detail "Receive timed out.")))))
                        (loop
                          (let ((r (%primitive 'os-receive-from fd target ts te)))
                            (when r
                              (return r))))))
                     (t
                      (loop
                        (unless (%handle-live-p handle)
                          (%closed-socket-error socket "receive"))
                        (let ((n (%primitive 'read-bytes fd target ts te)))
                          (when n
                            (return n))))))))
        (unless (%handle-live-p handle)
          (%closed-socket-error socket "receive"))
        (when (and (integerp res) (< res 0))
          (signal-os-socket-error res :socket socket :operation "receive"))
        (let ((count (cond ((integerp res) res) (t (svref res 0)))))
          (unless direct
            (dotimes (i count)
              (setf (aref buffer (+ start i)) (aref target i))))
          (cond ((integerp res) (values count nil nil))
                (t (values count (svref res 1) (svref res 2)))))))))

;;;; Readiness waiting

(defun %normalize-sockets (sockets)
  (cond ((null sockets) '())
        ((socketp sockets) (list sockets))
        ((listp sockets) sockets)
        ((vectorp sockets)
         (let ((list '()))
           (dotimes (i (length sockets) (nreverse list))
             (push (aref sockets i) list))))
        (t (error 'type-error :datum sockets :expected-type '(or socket sequence)))))

(defun %socket-buffered-p (socket)
  (let ((stream (and (tcp-socket-p socket) (%handle-stream (%socket-handle socket)))))
    (and stream (open-stream-p stream) (fd-input-buffered-p stream))))

(defun %any-true-p (vec)
  (dotimes (i (length vec) nil)
    (when (svref vec i)
      (return t))))

(defun wait-for-input (sockets &key timeout)
  "Wait until at least one socket in SOCKETS (a single socket or a sequence of
sockets) can be read or accepted without blocking, or until TIMEOUT seconds
have elapsed (NIL waits indefinitely, 0 polls immediately). Return two values:
a list of ready sockets in input order, and the remaining timeout in seconds
(or NIL if TIMEOUT was NIL or elapsed)."
  (let* ((list (%normalize-sockets sockets))
         (timeout-us (%timeout-microseconds timeout))
         (count (length list)))
    (when (= count 0)
      (cond ((null timeout-us)
             ;; Poll in bounded slices so worker threads process INTERRUPT-THREAD.
             (loop
               (let ((res (%primitive 'os-poll #() 50000)))
                 (when (and (integerp res) (< res 0))
                   (signal-os-socket-error res :operation "wait-for-input")))))
            ((> timeout-us 0)
             (let ((deadline (+ (get-internal-real-time) timeout-us)))
               (loop
                 (let ((rem (- deadline (get-internal-real-time))))
                   (when (<= rem 0)
                     (return))
                   (let ((res (%primitive 'os-poll #() (min rem 50000))))
                     (when (and (integerp res) (< res 0))
                       (signal-os-socket-error res :operation "wait-for-input"))))))))
      (return-from wait-for-input (values nil nil)))
    (dolist (sock list)
      (%check-socket sock))
    (let* ((fd-vec (make-array count))
           (buffered-vec (make-array count))
           (acquired (make-array count :initial-element nil))
           (acquired-count 0)
           (any-buffered nil)
           (start (get-internal-real-time))
           (deadline (and timeout-us (+ start timeout-us))))
      (unwind-protect
           (progn
             (loop :for sock :in list
                   :for i :from 0
                   :do (let ((fd (%acquire-fd sock "wait-for-input")))
                         ;; Preallocated vector slot: no allocation between acquire and record.
                         (setf (svref acquired acquired-count) (%socket-handle sock)
                               acquired-count (+ acquired-count 1)
                               (svref fd-vec i) fd)
                         (when (%socket-buffered-p sock)
                           (setf (svref buffered-vec i) t
                                 any-buffered t))))
             (labels ((check-live ()
                        (dolist (sock list)
                          (unless (%handle-live-p (%socket-handle sock))
                            (%closed-socket-error sock "wait-for-input"))))
                      (refresh-buffered ()
                        (let ((found nil))
                          (loop :for sock :in list
                                :for i :from 0
                                :when (and (not (svref buffered-vec i))
                                           (%socket-buffered-p sock))
                                  :do (setf (svref buffered-vec i) t
                                            found t))
                          found))
                      (poll-now ()
                        (let ((res (%primitive 'os-poll fd-vec 0)))
                          (check-live)
                          (when (and (integerp res) (< res 0))
                            (signal-os-socket-error res :operation "wait-for-input"))
                          res)))
               (let ((ready-vec
                       (cond (any-buffered (poll-now))
                             (t
                              (loop
                                (check-live)
                                (when (refresh-buffered)
                                  (return (poll-now)))
                                (let* ((rem (cond ((null timeout-us) 20000)
                                                  ((= timeout-us 0) 0)
                                                  (t (min 20000
                                                          (max 0 (- deadline (get-internal-real-time)))))))
                                       (res (%primitive 'os-poll fd-vec rem)))
                                  (check-live)
                                  (cond ((and (integerp res) (< res 0))
                                         (signal-os-socket-error res :operation "wait-for-input"))
                                        ((and res (%any-true-p res))
                                         (return res))
                                        ((refresh-buffered)
                                         (return res))
                                        ((and timeout-us
                                              (or (= timeout-us 0)
                                                  (>= (get-internal-real-time) deadline)))
                                         (return res)))))))))
                 (let ((ready '()))
                   (loop :for sock :in list
                         :for i :from 0
                         :when (or (svref buffered-vec i)
                                   (and ready-vec (svref ready-vec i)))
                           :do (push sock ready))
                   (let ((remaining (and deadline
                                         (let ((rem (- deadline (get-internal-real-time))))
                                           (and (> rem 0) (/ rem 1000000))))))
                     (values (nreverse ready) remaining))))))
        (dotimes (i acquired-count)
          (%release-fd (svref acquired i)))))))

(lock-package "MISER-SOCKET")
(provide "miser-socket")
(provide "MISER-SOCKET")
