(defpackage #:miser-internal/sockets/sockets
  (:use #:cl #:miser-internal/kernel/primitives)
  (:import-from #:miser-internal/kernel/early-macros #:parse-body)
  (:import-from #:miser-internal/kernel/strings #:ensure-simple-string)
  (:import-from #:miser-internal/streams/streams #:make-fd-stream #:fd-input-buffered-p)
  (:import-from #:miser-ext #:finalize #:cancel-finalization #:lock-package)
  (:import-from #:miser-internal/kernel/locks #:make-lock #:with-lock)
  (:import-from #:miser-internal/sockets/conditions
                #:signal-os-socket-error #:signal-socket-stream-error)
  (:import-from #:miser-internal/sockets/addresses
                #:check-family #:resolve-address-list #:resolve-single-address #:family-wildcard)
  (:import-from #:miser-socket
                #:address-family
                #:socket #:socketp
                #:tcp-socket #:tcp-socket-p
                #:tcp-listener #:tcp-listener-p
                #:udp-socket #:udp-socket-p
                #:socket-open-p #:socket-family
                #:with-socket-descriptor
                #:acquire-socket-descriptor
                #:release-socket-descriptor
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

;;;; Option and error constants (must match src/layout.lisp; tape headers enforce MISER_ABI_FINGERPRINT)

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

(defconstant +err-timeout+ 18)
(defconstant +err-would-block+ 19)

;;;; World generation tracking

;;; Every saved world restart increments *GENERATION* via *SYSTEM-INIT-FUNCTIONS*.
;;; Handles created in an earlier process have a stale generation and are treated
;;; as already closed without touching their old OS descriptor numbers.
(defvar *generation* 0)

;;; Handles whose descriptor is held by ACQUIRE-SOCKET-DESCRIPTOR. The list
;;; keeps such a handle reachable, so its finalizer cannot close a descriptor
;;; that foreign code still uses after the program dropped the socket. Both the
;;; list and the PINS count of a handle are guarded by *PINNED-HANDLES-LOCK*.
(defvar *pinned-handles* '())

(defvar *pinned-handles-lock* (make-lock))

(defun %advance-generation ()
  (setq *generation* (+ *generation* 1)
        *pinned-handles* '()))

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
  (pins 0)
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
        (setf (%handle-fd handle) nil
              (car (%handle-box handle)) nil)
        (cancel-finalization handle)))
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

(defun %close-handle (handle)
  "Mark HANDLE closed and close its OS descriptor once no operations reference
it. If operations are active, hold a temporary reference while calling
OS-SHUTDOWN to unblock them and let the last %RELEASE-FD perform OS-CLOSE.
Return T if this call transitioned the handle from open to closed, else NIL."
  (let ((close-fd nil)
        (wake-fd nil)
        (closed-now nil))
    (with-lock ((%handle-lock handle))
      (cond ((not (eql (%handle-generation handle) *generation*))
             ;; Stale handle from a saved world: never close its old OS fd.
             (setf (%handle-closed-p handle) t
                   (%handle-fd handle) nil
                   (car (%handle-box handle)) nil))
            ((not (%handle-closed-p handle))
             (setf (%handle-closed-p handle) t
                   closed-now t)
             (let ((fd (%handle-fd handle)))
               (when fd
                 (cond ((= (%handle-refs handle) 0)
                        (setq close-fd fd)
                        (setf (%handle-fd handle) nil
                              (car (%handle-box handle)) nil)
                        (cancel-finalization handle))
                       (t
                        ;; Pin the descriptor across OS-SHUTDOWN so %RELEASE-FD cannot
                        ;; close and recycle it before OS-SHUTDOWN executes.
                        (setf (%handle-refs handle) (+ (%handle-refs handle) 1))
                        (setq wake-fd fd))))))))
    (%finish-close-handle handle close-fd wake-fd closed-now)))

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

(defun %u8-vector-p (object)
  (typep object '(simple-array (unsigned-byte 8) (*))))

(defun %check-bounds (length start end)
  (let ((end (or end length)))
    (unless (and (integerp start) (<= 0 start length))
      (error 'type-error :datum start :expected-type `(integer 0 ,length)))
    (unless (and (integerp end) (<= start end length))
      (error 'type-error :datum end :expected-type `(integer ,start ,length)))
    (values start end)))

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
             (let ((fd (and (%handle-live-p handle) (%handle-fd handle))))
               (cond ((null fd) (setq problem ':closed) nil)
                     ((%handle-stream handle) (setq problem ':exists) nil)
                     ((> (%handle-refs handle) 0) (setq problem ':busy) nil)
                     (t
                      (let* ((owner (vector
                                     (lambda () (%handle-open-p handle))
                                     (lambda (st) (%acquire-stream-fd handle st socket))
                                     (lambda () (%release-fd handle))
                                     (lambda () (%claim-stream-close handle))))
                             (s (make-fd-stream fd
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
                        s)))))))
    (cond ((eq problem ':closed)
           (%closed-socket-error socket "make-socket-stream"))
          ((eq problem ':exists)
           (%invalid-argument-error "make-socket-stream"
                                    (format nil "~S already has an attached stream." socket)
                                    socket))
          ((eq problem ':busy)
           (%invalid-argument-error "make-socket-stream"
                                    (format nil "~S has an active raw socket operation in progress." socket)
                                    socket))
          (t stream))))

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
    (with-lock ((%handle-lock handle))
      (cond ((not (eql (%handle-generation handle) *generation*))
             (setf (%handle-closed-p handle) t
                   (%handle-fd handle) nil
                   (car (%handle-box handle)) nil))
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
             (setf (%handle-closed-p handle) t
                   closed-now t)
             (let ((fd (%handle-fd handle)))
               (when fd
                 (cond ((= (%handle-refs handle) 0)
                        (setq close-fd fd)
                        (setf (%handle-fd handle) nil
                              (car (%handle-box handle)) nil)
                        (cancel-finalization handle))
                       (t
                        (setf (%handle-refs handle) (+ (%handle-refs handle) 1))
                        (setq wake-fd fd))))))))
    (cond (stream
           (close stream :abort nil)
           t)
          (t
           (%finish-close-handle handle close-fd wake-fd closed-now)
           (when aborted-stream
             (close aborted-stream :abort t))
           closed-now))))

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

(defun %native-descriptor (fd socket operation)
  (let ((result (%primitive 'os-native-handle fd)))
    (when (< result 0)
      (signal-os-socket-error result :socket socket :operation operation))
    result))

(defun %call-with-socket-descriptor (function socket)
  (%check-socket socket)
  (%with-socket-fd (fd socket "with-socket-descriptor")
    (funcall function (%native-descriptor fd socket "with-socket-descriptor"))))

(defmacro with-socket-descriptor ((variable socket) &body body)
  "Evaluate BODY with VARIABLE bound to the operating system's descriptor for
SOCKET, an integer: the file descriptor on POSIX, the SOCKET handle on Windows.
Use it to call the system's socket functions through MISER-FFI. The descriptor
stays open and is not reused until BODY exits, even if SOCKET is closed or
becomes garbage meanwhile: SOCKET-CLOSE then shuts the connection down and the
descriptor is closed on exit. SOCKET still owns the descriptor: do not close
it, and do not use it after BODY exits. Restore whatever BODY changed, such as
non-blocking mode, before using SOCKET through MISER-SOCKET again. Signal
SOCKET-ERROR if SOCKET is closed. For a use that does not fit a lexical scope,
see ACQUIRE-SOCKET-DESCRIPTOR."
  `(%call-with-socket-descriptor (lambda (,variable) ,@body) ,socket))

(defun acquire-socket-descriptor (socket)
  "Return the operating system's descriptor for SOCKET, as
WITH-SOCKET-DESCRIPTOR binds it, and hold it until a matching
RELEASE-SOCKET-DESCRIPTOR. Use the pair where the descriptor is registered
with an event loop in one place and removed in another. While it is held the
descriptor stays open and is not reused, even if SOCKET is closed or becomes
garbage: SOCKET-CLOSE shuts the connection down, which wakes a poller, and the
descriptor is closed by the last release. Each call needs its own release.
Signal SOCKET-ERROR if SOCKET is closed."
  (%check-socket socket)
  (let* ((handle (%socket-handle socket))
         (fd (%acquire-fd socket "acquire-socket-descriptor"))
         (held nil))
    (unwind-protect
         (let ((descriptor (%native-descriptor fd socket "acquire-socket-descriptor")))
           (with-lock (*pinned-handles-lock*)
             (when (= (%handle-pins handle) 0)
               (push handle *pinned-handles*))
             (setf (%handle-pins handle) (+ (%handle-pins handle) 1)))
           (setq held t)
           descriptor)
      (unless held
        (%release-fd handle)))))

(defun release-socket-descriptor (socket)
  "Release one hold that ACQUIRE-SOCKET-DESCRIPTOR took on the descriptor of
SOCKET and return NIL. Stop all foreign use of the descriptor first. SOCKET
may already be closed: the last release then closes the descriptor. Signal
SOCKET-ERROR if SOCKET has no hold to release."
  (%check-socket socket)
  (let ((handle (%socket-handle socket))
        (held nil))
    (with-lock (*pinned-handles-lock*)
      (when (> (%handle-pins handle) 0)
        (setq held t)
        (setf (%handle-pins handle) (- (%handle-pins handle) 1))
        (when (= (%handle-pins handle) 0)
          (setq *pinned-handles* (delete handle *pinned-handles* :test #'eq)))))
    (unless held
      (%invalid-argument-error
       "release-socket-descriptor"
       (format nil "~S has no acquired descriptor to release." socket)
       socket))
    (%release-fd handle)
    nil))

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
         (local-candidates (and local-host (resolve-address-list local-host :family family)))
         (remote-candidates (resolve-address-list host :family family))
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
             (addr-family (address-family remote))
             (fd (%primitive 'os-socket (%family-number addr-family) nil)))
        (when (< fd 0)
          (setq last-error fd))
        (when (>= fd 0)
          (let ((committed nil)
                (handle nil)
                (sock nil))
            (unwind-protect
                 (progn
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
                                     (setq handle (%new-handle fd)
                                           fd nil
                                           sock (%make-tcp-socket handle addr-family))
                                     (when element-type
                                       (make-socket-stream sock
                                                           :element-type element-type
                                                           :external-format external-format
                                                           :buffering buffering))
                                     (setq committed t)
                                     (return-from tcp-connect sock))
                                    (t
                                     (setq last-error code)
                                     (when (and timeout-us
                                                (or (= timeout-us 0)
                                                    (and deadline (>= (get-internal-real-time) deadline))))
                                       (return)))))))))
              (unless committed
                (cond (sock (socket-close sock :abort t))
                      (handle (%close-handle handle))
                      (fd (%primitive 'os-close fd)))))))))
    (signal-os-socket-error last-error :operation "connect")))

(defun %windows-p ()
  (and (member ':windows *features*) t))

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
         (addr-family (address-family bind-addr))
         (fd (%primitive 'os-socket (%family-number addr-family) nil)))
    (when (< fd 0)
      (signal-os-socket-error fd :operation "socket"))
    (let ((committed nil)
          (handle nil))
      (unwind-protect
           (progn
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
             (setq handle (%new-handle fd)
                   fd nil)
             (let ((listener (%make-tcp-listener handle addr-family)))
               (setq committed t)
               listener))
        (unless committed
          (cond (handle (%close-handle handle))
                (fd (%primitive 'os-close fd))))))))

(defun %accept-fd (listener timeout-us)
  "Accept one client descriptor from LISTENER using non-blocking accept and
bounded 50 ms poll slices for both timed and untimed calls, ensuring mixed
concurrent acceptors never see stale non-blocking mode and listener close or
thread interrupts cancel promptly on both POSIX and Windows."
  (let ((deadline (and timeout-us (+ (get-internal-real-time) timeout-us)))
        (handle (%socket-handle listener)))
    (loop
      (let ((res
              (%with-socket-fd (fd listener "accept")
                (let ((r (with-lock ((%listener-accept-lock listener))
                           (cond ((%handle-closed-p handle) ':closed)
                                 (t (%primitive 'os-accept-nonblocking fd))))))
                  (cond ((eq r ':closed) ':closed)
                        ((null r) ':interrupted)
                        ((>= r 0)
                         (cond ((%handle-closed-p handle)
                                (%primitive 'os-close r)
                                ':closed)
                               (t r)))
                        ((= (%primitive 'os-socket-error-kind r) +err-would-block+)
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

(defun tcp-accept (listener &key timeout (element-type 'character)
                     (external-format ':utf-8) (buffering ':full))
  "Accept the next incoming connection on LISTENER and return a TCP-SOCKET.
If TIMEOUT (nonnegative seconds) is given and no connection arrives in time,
signal SOCKET-TIMEOUT-ERROR. ELEMENT-TYPE, EXTERNAL-FORMAT, and BUFFERING
configure the attached stream as in TCP-CONNECT."
  (unless (tcp-listener-p listener)
    (error 'type-error :datum listener :expected-type 'tcp-listener))
  (let* ((timeout-us (%timeout-microseconds timeout))
         (client-fd (%accept-fd listener timeout-us))
         (committed nil)
         (handle nil)
         (sock nil))
    (unwind-protect
         (progn
           (setq handle (%new-handle client-fd)
                 client-fd nil
                 sock (%make-tcp-socket handle (%socket-family listener)))
           (when element-type
             (make-socket-stream sock
                                 :element-type element-type
                                 :external-format external-format
                                 :buffering buffering))
           (setq committed t)
           sock)
      (unless committed
        (cond (sock (socket-close sock :abort t))
              (handle (%close-handle handle))
              (client-fd (%primitive 'os-close client-fd)))))))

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
         (local-candidates (and local-host (resolve-address-list local-host :family family)))
         (remote-candidates (and host (resolve-address-list host :family family)))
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
                          ':ipv4))
         (fd (%primitive 'os-socket (%family-number sock-family) t)))
    (when (< fd 0)
      (signal-os-socket-error fd :operation "socket"))
    (let ((committed nil)
          (handle nil))
      (unwind-protect
           (progn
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
               (let ((code (%primitive 'os-connect fd remote-addr port)))
                 (when (< code 0)
                   (signal-os-socket-error code :operation "connect"))))
             (setq handle (%new-handle fd)
                   fd nil)
             (let ((sock (%make-udp-socket handle sock-family (and remote-addr port t))))
               (setq committed t)
               sock))
        (unless committed
          (cond (handle (%close-handle handle))
                (fd (%primitive 'os-close fd))))))))

(defun %send-bytes (buffer start end)
  "Return (values bytes-object byte-start byte-end) suitable for OS-SEND-TO or
%WRITE-BYTES from BUFFER[START..END)."
  (cond ((%u8-vector-p buffer)
         (multiple-value-bind (s e) (%check-bounds (length buffer) start end)
           (values buffer s e)))
        ((stringp buffer)
         (multiple-value-bind (s e) (%check-bounds (length buffer) start end)
           (let ((slice (cond ((and (= s 0) (= e (length buffer)) (simple-string-p buffer))
                               buffer)
                              (t (ensure-simple-string (subseq buffer s e))))))
             (values slice 0 (%byte-length slice)))))
        ((vectorp buffer)
         (multiple-value-bind (s e) (%check-bounds (length buffer) start end)
           (let* ((count (- e s))
                  (copy (make-array count :element-type '(unsigned-byte 8))))
             (dotimes (i count (values copy 0 count))
               (let ((b (aref buffer (+ s i))))
                 (unless (typep b '(unsigned-byte 8))
                   (error 'type-error :datum b :expected-type '(unsigned-byte 8)))
                 (setf (aref copy i) b))))))
        (t (error 'type-error :datum buffer :expected-type 'vector))))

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
               (sent
                 (cond ((and dest port)
                        (loop
                          (unless (%handle-live-p handle)
                            (%closed-socket-error socket "send"))
                          (let ((n (%primitive 'os-send-to fd bytes s e dest port)))
                            (when n
                              (return n)))))
                       ((udp-socket-p socket)
                        (loop
                          (unless (%handle-live-p handle)
                            (%closed-socket-error socket "send"))
                          (let ((n (%primitive 'os-send-to fd bytes s e nil nil)))
                            (when n
                              (return n)))))
                       (t
                        (loop
                          (unless (%handle-live-p handle)
                            (%closed-socket-error socket "send"))
                          (let ((n (%write-bytes fd bytes s e)))
                            (when n
                              (return n))))))))
          (when (< sent 0)
            (unless (%handle-live-p handle)
              (%closed-socket-error socket "send"))
            (signal-os-socket-error sent :socket socket :operation "send"))
          sent)))))

(defun %check-octet-destination (buffer)
  (unless (and (vectorp buffer)
               (or (%u8-vector-p buffer)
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
  (multiple-value-bind (s e) (%check-bounds (length buffer) start end)
    (let* ((direct (%u8-vector-p buffer))
           (target (cond (direct buffer)
                         (t (make-array (- e s) :element-type '(unsigned-byte 8)))))
           (ts (cond (direct s) (t 0)))
           (te (cond (direct e) (t (- e s)))))
      (%with-socket-fd (fd socket "receive" :allow-stream nil)
        (cond ((udp-socket-p socket)
               ;; Poll in bounded slices before recvfrom so closing an unconnected
               ;; UDP socket (which OS-SHUTDOWN cannot wake on Windows) cancels
               ;; promptly and never accepts datagrams after close.
               (let* ((handle (%socket-handle socket))
                      (rcvtimeo (%primitive 'os-get-socket-option fd +opt-receive-timeout+))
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
                 (let ((res (loop
                              (let ((r (%primitive 'os-receive-from fd target ts te)))
                                (when r
                                  (return r))))))
                   (unless (%handle-live-p handle)
                     (%closed-socket-error socket "receive"))
                   (when (and (integerp res) (< res 0))
                     (signal-os-socket-error res :socket socket :operation "receive"))
                   (let ((count (svref res 0)))
                     (unless direct
                       (dotimes (i count)
                         (setf (aref buffer (+ s i)) (aref target i))))
                     (values count (svref res 1) (svref res 2))))))
              (t
               (let* ((handle (%socket-handle socket))
                      (count (loop
                               (unless (%handle-live-p handle)
                                 (%closed-socket-error socket "receive"))
                               (let ((n (%read-bytes fd target ts te)))
                                 (when n
                                   (return n))))))
                 (unless (%handle-live-p handle)
                   (%closed-socket-error socket "receive"))
                 (when (< count 0)
                   (signal-os-socket-error count :socket socket :operation "receive"))
                 (unless direct
                   (dotimes (i count)
                     (setf (aref buffer (+ s i)) (aref target i))))
                 (values count nil nil))))))))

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
             (flet ((check-live ()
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
                        found)))
               (let ((ready-vec
                       (cond (any-buffered
                              (let ((res (%primitive 'os-poll fd-vec 0)))
                                (check-live)
                                (when (and (integerp res) (< res 0))
                                  (signal-os-socket-error res :operation "wait-for-input"))
                                res))
                             (t
                              (loop
                                (check-live)
                                (when (refresh-buffered)
                                  (let ((res (%primitive 'os-poll fd-vec 0)))
                                    (check-live)
                                    (when (and (integerp res) (< res 0))
                                      (signal-os-socket-error res :operation "wait-for-input"))
                                    (return res)))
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
