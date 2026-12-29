(defpackage #:miser-internal/tests/lisp/sockets
  (:use #:cl #:miser-internal/tests/lisp/harness)
  (:local-nicknames (#:ext #:miser-ext))
  (:documentation
   "Tests of MISER-SOCKET as a loadable module via REQUIRE: pre-require
absence, idempotent REQUIRE, package locking, symbol ownership and docstrings,
addresses, DNS, TCP IPv4/IPv6, duplex streams, UDP datagrams, options,
timeouts, readiness waiting, and conditions."))

(in-package #:miser-internal/tests/lisp/sockets)

(defun %socket-test-package (&key threads)
  "Return (creating after MISER-SOCKET is loaded) a package with local
nickname SOCK -> MISER-SOCKET, and TH -> MISER-THREAD when THREADS is true."
  (let ((pkg (or (find-package "MISER-INTERNAL/TESTS/LISP/SOCKETS-RUNTIME")
                 (let ((p (make-package "MISER-INTERNAL/TESTS/LISP/SOCKETS-RUNTIME"
                                        :use '("COMMON-LISP" "MISER-INTERNAL/TESTS/LISP/HARNESS"))))
                   (ext:add-package-local-nickname "SOCK" (find-package "MISER-SOCKET") p)
                   p))))
    (when threads
      (require "miser-thread")
      (unless (assoc "TH" (ext:package-local-nicknames pkg) :test 'string=)
        (ext:add-package-local-nickname "TH" (find-package "MISER-THREAD") pkg)))
    pkg))

(defun %eval-socket-forms (source &key threads)
  "Require MISER-SOCKET if needed, then read and evaluate all forms in SOURCE
in the runtime socket test package."
  (require ':miser-socket)
  (let ((*package* (%socket-test-package :threads threads)))
    (with-input-from-string (stream source)
      (loop
        (let ((form (read stream nil stream)))
          (when (eq form stream)
            (return))
          (eval form))))))

(defun %documentation-types (symbol)
  (append (and (fboundp symbol) '(function))
          (and (or (boundp symbol) (nth-value 1 (macroexpand-1 symbol))) '(variable))
          (and (find-class symbol nil) '(type))))

(deftest socket-module-loading
  ;; MISER-SOCKET is shipped as an on-demand module, not baked into the base world,
  ;; and uses kernel locks so loading it does not pull in MISER-THREAD.
  (check (null (find-package "MISER-SOCKET")))
  (let ((had-threads (and (find-package "MISER-THREAD") t)))
    (check (require "miser-socket"))
    (unless had-threads
      (check (null (find-package "MISER-THREAD")))))
  (let ((package (find-package "MISER-SOCKET"))
        (tape (probe-file "build/modules/miser-socket.tape"))
        (strays '())
        (missing-docs '()))
    (check (packagep package))
    ;; Providing both cases makes string, keyword, and symbol REQUIRE idempotent.
    (check (null (require "miser-socket")))
    (check (null (require "MISER-SOCKET")))
    (check (null (require ':miser-socket)))
    (check (null (require 'miser-socket)))
    (check (ext:package-locked-p package))
    ;; Explicit reload and mixed-case REQUIRE succeed and leave MISER-SOCKET locked.
    (when tape
      (check (load tape))
      (check (ext:package-locked-p package)))
    (check (require "Miser-Socket"))
    (check (ext:package-locked-p package))
    (check (equal (package-nicknames package) '()))
    (check (stringp (documentation package t)))
    (do-external-symbols (symbol package)
      (unless (eq (symbol-package symbol) package)
        (push symbol strays))
      (let ((types (%documentation-types symbol)))
        (when (null types)
          (push (list symbol ':undefined) missing-docs))
        (dolist (type types)
          (unless (documentation symbol type)
            (push (list symbol type) missing-docs)))))
    (check (null strays))
    (check (null missing-docs))))

(deftest socket-addresses
  (%eval-socket-forms "
  (let ((v4-loop (sock:parse-address \"127.0.0.1\"))
        (v4-any (sock:parse-address \"0.0.0.0\"))
        (v6-loop (sock:parse-address \"::1\"))
        (v6-any (sock:parse-address \"::\")))
    (check (sock:address-equal v4-loop \"127.0.0.1\"))
    (check (sock:address-equal v4-any #(0 0 0 0)))
    (check (sock:address-equal v6-loop \"::1\"))
    (check (sock:address-equal v6-any \"0:0:0:0:0:0:0:0\"))
    (check (eq (sock:address-family v4-loop) ':ipv4))
    (check (eq (sock:address-family v6-loop) ':ipv6))
    (check (string= (sock:format-address v4-loop) \"127.0.0.1\"))
    (check (string= (sock:format-address v6-loop) \"::1\"))
    (check (string= (sock:format-address v6-any) \"::\"))
    (check (string= (sock:format-address (sock:parse-address \"2001:0db8:0000:0000:0000:0000:0000:0001\"))
                    \"2001:db8::1\"))
    (check (string= (sock:format-address (sock:parse-address \"::ffff:192.0.2.1\"))
                    \"::ffff:c000:201\"))
    (check (not (sock:address-equal v4-loop v6-loop))))
  (dolist (bad '(\"\" \"256.0.0.1\" \"01.2.3.4\" \"1.2.3\" \"1.2.3.4.5\" \":\" \":::\" \"1::2::3\" \"1:2:3\"
                 \"12345::1\" \"g::1\" \"1:2:3:4:5:6:7:8:9\" \"1:2:3:4:5:6:7:\"))
    (check (null (sock:parse-address bad :errorp nil)))
    (check (handler-case (progn (sock:parse-address bad) nil)
             (sock:invalid-address-error (c)
               (and (typep c 'sock:socket-error)
                    (eq (sock:socket-error-kind c) ':invalid-address))))))"))

(deftest socket-dns
  (%eval-socket-forms "
  (check (stringp (sock:host-name)))
  (let ((addrs (sock:resolve-host \"127.0.0.1\")))
    (check (= (length addrs) 1))
    (check (sock:address-equal (first addrs) \"127.0.0.1\")))
  (let ((addrs (sock:resolve-host \"::1\" :family ':ipv6)))
    (check (= (length addrs) 1))
    (check (sock:address-equal (first addrs) \"::1\")))
  (check (handler-case (progn (sock:resolve-host \"127.0.0.1\" :family ':ipv6) nil)
           (sock:host-not-found-error (c)
             (and (typep c 'sock:socket-error)
                  (eq (sock:socket-error-kind c) ':host-not-found)
                  (equal (sock:name-resolution-error-host c) \"127.0.0.1\")))))
  (let ((local (sock:resolve-host \"localhost\")))
    (check (consp local))
    (check (some (lambda (a)
                   (or (sock:address-equal a \"127.0.0.1\")
                       (sock:address-equal a \"::1\")))
                 local)))
  (check (handler-case (progn (sock:resolve-host \"miser-no-such-host.invalid\") nil)
           (sock:host-not-found-error (c)
             (and (typep c 'sock:name-resolution-error)
                  (typep c 'sock:socket-error)
                  (eq (sock:socket-error-kind c) ':host-not-found)
                  (equal (sock:name-resolution-error-host c) \"miser-no-such-host.invalid\")))
           ;; Offline systems without a reachable resolver may report EAI_AGAIN.
           (sock:temporary-name-error (c)
             (and (typep c 'sock:name-resolution-error)
                  (typep c 'sock:socket-error)
                  (eq (sock:socket-error-kind c) ':try-again)
                  (equal (sock:name-resolution-error-host c) \"miser-no-such-host.invalid\")))))
  (check (handler-case (stringp (sock:reverse-lookup \"127.0.0.1\"))
           (sock:host-not-found-error () t)))"))

(deftest tcp-ipv4-loopback-and-streams
  (%eval-socket-forms "
  (sock:with-socket (listener (sock:tcp-listen \"127.0.0.1\" 0))
    (check (sock:socketp listener))
    (check (sock:tcp-listener-p listener))
    (check (sock:socket-open-p listener))
    (check (eq (sock:socket-family listener) ':ipv4))
    (multiple-value-bind (laddr lport) (sock:socket-local-address listener)
      (check (sock:address-equal laddr \"127.0.0.1\"))
      (check (and (integerp lport) (> lport 0)))
      (check (null (sock:wait-for-input listener :timeout 0)))
      (sock:with-socket (client (sock:tcp-connect \"127.0.0.1\" lport :nodelay t))
        (check (sock:tcp-socket-p client))
        (check (sock:socket-option client ':nodelay))
        (check (equal (sock:wait-for-input listener :timeout 2) (list listener)))
        (sock:with-socket (server (sock:tcp-accept listener :timeout 2))
          (multiple-value-bind (paddr pport) (sock:socket-peer-address server)
            (multiple-value-bind (caddr cport) (sock:socket-local-address client)
              (check (sock:address-equal paddr caddr))
              (check (= pport cport))))
          (let ((cs (sock:socket-stream client))
                (ss (sock:socket-stream server)))
            (check (streamp cs))
            (check (streamp ss))
            (write-line \"hello miser\" cs)
            (finish-output cs)
            (check (equal (sock:wait-for-input server :timeout 2) (list server)))
            (check (string= (read-line ss) \"hello miser\"))
            (write-line \"world\" ss)
            (finish-output ss)
            (check (string= (read-line cs) \"world\"))
            (sock:socket-shutdown client ':output)
            (check (eq (read-line ss nil ':eof) ':eof))
            (write-line \"final\" ss)
            (finish-output ss)
            (check (string= (read-line cs) \"final\"))
            (close cs)
            (check (not (sock:socket-open-p client)))
            (check (null (sock:socket-close client))))))
      (sock:with-socket (client (sock:tcp-connect \"127.0.0.1\" lport
                                                  :element-type '(unsigned-byte 8)))
        (sock:with-socket (server (sock:tcp-accept listener :element-type ':default))
          (let ((cs (sock:socket-stream client))
                (ss (sock:socket-stream server))
                (out (make-array 4 :element-type '(unsigned-byte 8)
                                   :initial-contents '(10 20 30 40)))
                (in (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0)))
            (write-sequence out cs)
            (finish-output cs)
            (check (= (read-sequence in ss) 4))
            (check (equalp in out))
            (write-string \"AB\" ss)
            (finish-output ss)
            (check (= (read-byte cs) (char-code #\\A)))
            (check (= (read-byte cs) (char-code #\\B))))))))"))

(deftest socket-descriptor
  (%eval-socket-forms "
  (require \"miser-ffi\")

  (defvar *native-functions* nil
    \"The system's getsockname and its function that closes a socket, each
followed by its signature; or NIL where the test cannot call them.\")

  (defun call-with-native-functions (function)
    \"Call FUNCTION with *NATIVE-FUNCTIONS* bound where shared libraries can be
opened and the two functions have the C calling convention, which they do not
on 32-bit Windows.\"
    (let* ((windows (member ':win32 *features*))
           (usable (and (member ':miser-ffi-libraries *features*)
                        (not (and windows (member ':x86 *features*)))))
           (library (and usable windows (miser-ffi:open-foreign-library \"ws2_32.dll\")))
           (descriptor (if windows ':uintptr-t ':int)))
      (unwind-protect
           (flet ((entry (name)
                    (if library
                        (miser-ffi:foreign-symbol-pointer name :library library)
                        (miser-ffi:foreign-symbol-pointer name))))
             (let ((*native-functions*
                     (and usable
                          (list (entry \"getsockname\")
                                (miser-ffi:make-foreign-signature
                                 ':int (list descriptor ':pointer ':pointer))
                                (entry (if windows \"closesocket\" \"close\"))
                                (miser-ffi:make-foreign-signature ':int (list descriptor))))))
               (funcall function)))
        (when library
          (miser-ffi:close-foreign-library library)))))

  (defun native-port (descriptor)
    \"Return the port that the operating system reports for DESCRIPTOR, or NIL
if that is not an open socket.\"
    (let ((address (make-array 28 :element-type '(unsigned-byte 8) :initial-element 0))
          (length (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0)))
      (setf (aref length 0) 28)
      (miser-ffi:with-vector-data-pointer (a address)
        (miser-ffi:with-vector-data-pointer (n length)
          (when (zerop (miser-ffi:foreign-call (first *native-functions*)
                                               (second *native-functions*)
                                               descriptor a n))
            (+ (* 256 (aref address 2)) (aref address 3)))))))

  (defun native-close (descriptor)
    (miser-ffi:foreign-call (third *native-functions*) (fourth *native-functions*) descriptor))

  (defvar *detaching* nil
    \"True in a thread while its catch of STOP around a detachment is active.\")

  (defun socket-descriptor-checks ()
    (flet ((descriptor (socket)
             (sock:with-socket-descriptor (d socket) d))
           (port (socket)
             (nth-value 1 (sock:socket-local-address socket)))
           (listener ()
             (sock:tcp-listen \"127.0.0.1\" 0))
           (error-kind (socket thunk)
             ;; The kind of the SOCKET-ERROR about SOCKET that THUNK signals.
             (handler-case (progn (funcall thunk) nil)
               (sock:socket-error (c)
                 (and (eq (sock:socket-error-socket c) socket)
                      (sock:socket-error-kind c)))))
           (type-error-p (datum thunk)
             (handler-case (progn (funcall thunk) nil)
               (type-error (c) (eql (type-error-datum c) datum)))))
      ;; Only a socket has a descriptor.
      (check (type-error-p 5 (lambda () (descriptor 5))))
      (check (type-error-p nil (lambda () (sock:detach-socket-descriptor nil))))
      ;; The descriptor is the one by which the operating system knows the
      ;; socket, for each kind of socket.
      (sock:with-socket (l (listener))
        (sock:with-socket (c (sock:tcp-connect \"127.0.0.1\" (port l) :element-type nil))
          (sock:with-socket (u (sock:udp-open :local-host \"127.0.0.1\"))
            (dolist (socket (list l c u))
              (sock:with-socket-descriptor (d socket)
                (check (and (integerp d) (>= d 0)))
                (check (eql d (descriptor socket)))
                (when *native-functions*
                  (check (eql (native-port d) (port socket))))))
            (check (/= (descriptor l) (descriptor c)))
            (check (/= (descriptor l) (descriptor u)))
            (dolist (socket (list c u l))
              (check (sock:socket-close socket))
              (check (eq (error-kind socket (lambda () (descriptor socket)))
                         ':bad-file-descriptor))))))
      (when *native-functions*
        ;; A borrowed descriptor outlives a collection, even of a socket that
        ;; nothing else refers to. Its finalizer closes that one.
        (let ((expected nil))
          (sock:with-socket-descriptor (d (let ((socket (listener)))
                                            (setq expected (port socket))
                                            socket))
            (miser-ext:gc :full t)
            (check (eql (native-port d) expected))))
        ;; Closed by another thread within nested borrows: the descriptor stays
        ;; until the last of them ends.
        (sock:with-socket (socket (listener))
          (let ((expected (port socket))
                (kept nil))
            (sock:with-socket-descriptor (outer socket)
              (setq kept outer)
              (sock:with-socket-descriptor (inner socket)
                (check (eql inner outer))
                (th:join-thread (th:make-thread (lambda () (sock:socket-close socket))))
                (check (not (sock:socket-open-p socket)))
                (check (eql (native-port inner) expected)))
              (check (eql (native-port outer) expected))
              (check (eq (error-kind socket (lambda () (descriptor socket)))
                         ':bad-file-descriptor)))
            (check (null (native-port kept)))))
        ;; A nonlocal exit ends a borrow.
        (sock:with-socket (socket (listener))
          (let ((expected (port socket))
                (kept nil))
            (catch 'out
              (sock:with-socket-descriptor (d socket)
                (setq kept d)
                (throw 'out nil)))
            (check (sock:socket-open-p socket))
            (check (eql (native-port kept) expected))
            (catch 'out
              (sock:with-socket-descriptor (d socket)
                (sock:socket-close socket)
                (check (eql (native-port d) expected))
                (throw 'out nil)))
            (check (null (native-port kept)))))
        ;; Detaching leaves the descriptor open and makes the socket and its
        ;; copies closed. Neither closing them nor collecting them touches the
        ;; descriptor, which the test then closes as its owner.
        (sock:with-socket (l (listener))
          (dolist (make (list #'listener
                              (lambda ()
                                (sock:tcp-connect \"127.0.0.1\" (port l) :element-type nil))
                              (lambda () (sock:udp-open :local-host \"127.0.0.1\"))))
            (let* ((socket (funcall make))
                   (copy (copy-structure socket))
                   (expected (port socket))
                   (d (descriptor socket))
                   (owned nil))
              (unwind-protect
                   (progn
                     (check (eql d (sock:detach-socket-descriptor socket)))
                     (setq owned t)
                     (check (not (sock:socket-open-p socket)))
                     (check (not (sock:socket-open-p copy)))
                     (check (eq (error-kind copy (lambda () (descriptor copy)))
                                ':bad-file-descriptor))
                     (check (eq (error-kind copy (lambda () (sock:detach-socket-descriptor copy)))
                                ':bad-file-descriptor))
                     (check (null (sock:socket-close socket)))
                     (check (null (sock:socket-close copy)))
                     (setq socket nil copy nil)
                     (miser-ext:gc :full t)
                     (check (eql (native-port d) expected))
                     (setq owned nil)
                     (check (zerop (native-close d)))
                     (check (null (native-port d))))
                (cond (owned (native-close d))
                      (socket (sock:socket-close socket)))))))
        ;; Once its owner has closed a detached descriptor, new sockets can get
        ;; its number; the detached socket has nothing to do with them.
        (sock:with-socket (old (listener))
          (let ((d (sock:detach-socket-descriptor old))
                (new '()))
            (check (zerop (native-close d)))
            (unwind-protect
                 (progn
                   (dotimes (i 4)
                     (push (listener) new))
                   (when (member ':unix *features*)
                     (check (member d (mapcar #'descriptor new))))
                   (check (null (sock:socket-close old)))
                   (setq old nil)
                   (miser-ext:gc :full t)
                   (dolist (socket new)
                     (check (eql (native-port (descriptor socket)) (port socket)))))
              (dolist (socket new)
                (sock:socket-close socket)))))
        ;; An interrupt that unwinds a detachment does so before the transfer,
        ;; and the socket is open and keeps the descriptor, or after the caller
        ;; has the descriptor: it is never left with neither.
        (let* ((lost 0)
               (done nil)
               (stop nil)
               (pending nil)
               (native *native-functions*)
               (worker
                 (th:make-thread
                  (lambda ()
                    (unwind-protect
                         (dotimes (i 200)
                           (when stop
                             (return))
                           (sock:with-socket (socket (listener))
                             (let ((*native-functions* native)
                                   (expected (port socket))
                                   (before (descriptor socket))
                                   (d nil))
                               (catch 'stop
                                 (let ((*detaching* t))
                                   (setq d (sock:detach-socket-descriptor socket))))
                               (unless (cond ((sock:socket-open-p socket)
                                              (and (null d)
                                                   (eql (native-port before) expected)
                                                   (sock:socket-close socket)
                                                   (null (native-port before))))
                                             (t
                                              (let ((ok (and (eql d before)
                                                             (eql (native-port before) expected))))
                                                (and (zerop (native-close before)) ok))))
                                 (setq lost (+ lost 1))))))
                      (setq done t))))))
          (unwind-protect
               (loop
                 (when done
                   (return))
                 ;; One interrupt at a time, so that their handlers do not nest.
                 (cond (pending
                        (th:thread-yield))
                       (t
                        (setq pending t)
                        (ignore-errors
                         (th:interrupt-thread worker (lambda ()
                                                       (setq pending nil)
                                                       (when *detaching*
                                                         (throw 'stop nil))))))))
            (setq stop t)
            (th:join-thread worker))
          (check (zerop lost))))
      ;; A socket with an attached stream, with an operation in progress, or
      ;; closed is not detached, and stays as it was.
      (sock:with-socket (l (listener))
        (sock:with-socket (c (sock:tcp-connect \"127.0.0.1\" (port l)))
          (check (eq (error-kind c (lambda () (sock:detach-socket-descriptor c)))
                     ':invalid-argument))
          (check (sock:socket-open-p c))
          (check (open-stream-p (sock:socket-stream c)))
          (sock:with-socket-descriptor (d l)
            (check (eq (error-kind l (lambda () (sock:detach-socket-descriptor l)))
                       ':invalid-argument))
            (check (eql d (descriptor l))))
          (check (sock:socket-open-p l))
          (sock:with-socket (accepted (sock:tcp-accept l))
            (check (sock:socket-open-p accepted)))
          (check (sock:socket-close c)))
        (check (sock:socket-close l))
        (check (eq (error-kind l (lambda () (sock:detach-socket-descriptor l)))
                   ':bad-file-descriptor))
        (check (null (sock:socket-close l))))))

  (call-with-native-functions #'socket-descriptor-checks)"
                      :threads t))

(deftest tcp-ipv6-loopback
  (%eval-socket-forms "
  (let ((listener (handler-case (sock:tcp-listen \"::1\" 0 :ipv6-only t)
                    (sock:socket-error () nil))))
    (when listener
      (sock:with-socket (l listener)
        (check (eq (sock:socket-family l) ':ipv6))
        (check (sock:socket-option l ':ipv6-only))
        (multiple-value-bind (addr port) (sock:socket-local-address l)
          (check (sock:address-equal addr \"::1\"))
          (sock:with-socket (client (sock:tcp-connect \"::1\" port :timeout 2))
            (sock:with-socket (server (sock:tcp-accept l :timeout 2))
              (write-line \"v6\" (sock:socket-stream client))
              (finish-output (sock:socket-stream client))
              (check (string= (read-line (sock:socket-stream server)) \"v6\"))))))))"))

(deftest tcp-concurrent-duplex-stream
  (%eval-socket-forms "
  (sock:with-socket (listener (sock:tcp-listen \"127.0.0.1\" 0))
    (let ((port (nth-value 1 (sock:socket-local-address listener))))
      (sock:with-socket (client (sock:tcp-connect \"127.0.0.1\" port))
        (sock:with-socket (server (sock:tcp-accept listener :timeout 2))
          (let* ((cs (sock:socket-stream client))
                 (ss (sock:socket-stream server))
                 (reader (th:make-thread
                          (lambda ()
                            (loop :repeat 50 :collect (read-line ss))))))
            (let ((server-writer (th:make-thread
                                  (lambda ()
                                    (dotimes (i 50)
                                      (format ss \"s-~D~%\" i))
                                    (finish-output ss)))))
              (dotimes (i 50)
                (format cs \"c-~D~%\" i))
              (finish-output cs)
              (let ((got-client (loop :repeat 50 :collect (read-line cs)))
                    (got-server (th:join-thread reader)))
                (th:join-thread server-writer)
                (check (= (length got-client) 50))
                (check (= (length got-server) 50))
                (check (string= (first got-client) \"s-0\"))
                (check (string= (car (last got-client)) \"s-49\"))
                (check (string= (first got-server) \"c-0\"))
                (check (string= (car (last got-server)) \"c-49\")))))))))"
   :threads t))

(deftest socket-options-and-timeouts
  (%eval-socket-forms "
  (sock:with-socket (listener (sock:tcp-listen \"127.0.0.1\" 0 :reuse-address t))
    (check (sock:socket-option listener ':reuse-address))
    (let ((port (nth-value 1 (sock:socket-local-address listener))))
      (check (handler-case (progn (sock:tcp-accept listener :timeout 0.05) nil)
               (sock:socket-timeout-error (c)
                 (and (eq (sock:socket-error-socket c) listener)
                      (eq (sock:socket-error-kind c) ':timeout)))))
      (sock:with-socket (client (sock:tcp-connect \"127.0.0.1\" port
                                                  :element-type '(unsigned-byte 8)
                                                  :keepalive t))
        (sock:with-socket (server (sock:tcp-accept listener :timeout 2
                                                   :element-type '(unsigned-byte 8)))
          (check (sock:socket-option client ':keepalive))
          (setf (sock:socket-option client ':nodelay) t)
          (check (sock:socket-option client ':nodelay))
          (setf (sock:socket-option client ':nodelay) nil)
          (check (not (sock:socket-option client ':nodelay)))
          (check (plusp (sock:socket-option client ':receive-buffer)))
          (check (plusp (sock:socket-option client ':send-buffer)))
          (setf (sock:socket-option client ':receive-timeout) 0.1)
          (check (and (numberp (sock:socket-option client ':receive-timeout))
                      (>= (sock:socket-option client ':receive-timeout) 0.05)))
          (let ((buf (make-array 4 :element-type '(unsigned-byte 8)))
                (cs (sock:socket-stream client)))
            (check (handler-case (progn (read-sequence buf cs) nil)
                     (sock:socket-timeout-error (c)
                       (and (typep c 'stream-error)
                            (typep c 'sock:socket-stream-error)
                            (eq (stream-error-stream c) cs)
                            (eq (sock:socket-error-socket c) client)
                            (eq (sock:socket-error-kind c) ':timeout))))))
          (setf (sock:socket-option client ':receive-timeout) nil)
          (check (null (sock:socket-option client ':receive-timeout)))
          (check (sock:socket-open-p server))))))"))

(deftest udp-datagrams
  (%eval-socket-forms "
  (sock:with-socket (server (sock:udp-open :local-host \"127.0.0.1\" :local-port 0))
    (check (sock:udp-socket-p server))
    (check (not (sock:udp-connected-p server)))
    (let ((port (nth-value 1 (sock:socket-local-address server)))
          (recv (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)))
      (sock:with-socket (client (sock:udp-open :broadcast t))
        (check (sock:socket-option client ':broadcast))
        (let ((payload (make-array 6 :initial-contents '(9 1 2 3 4 9))))
          (check (= (sock:socket-send client payload :start 1 :end 5
                                      :host \"127.0.0.1\" :port port)
                    4)))
        (check (equal (sock:wait-for-input server :timeout 2) (list server)))
        (multiple-value-bind (count raddr rport) (sock:socket-receive server recv)
          (check (= count 4))
          (check (sock:address-equal raddr \"127.0.0.1\"))
          (check (plusp rport))
          (check (equalp (subseq recv 0 4) #(1 2 3 4)))))
      (sock:with-socket (client (sock:udp-open :host \"127.0.0.1\" :port port))
        (check (sock:udp-connected-p client))
        (multiple-value-bind (paddr pport) (sock:socket-peer-address client)
          (check (sock:address-equal paddr \"127.0.0.1\"))
          (check (= pport port)))
        (check (= (sock:socket-send client \"ping\") 4))
        (multiple-value-bind (count raddr rport) (sock:socket-receive server recv :end 16)
          (check (= count 4))
          (check (sock:address-equal raddr \"127.0.0.1\"))
          (check (plusp rport))
          (check (= (aref recv 0) (char-code #\\p)))
          (check (= (aref recv 3) (char-code #\\g))))
        ;; Send a string while another thread changes its byte length.
        (let* ((cell (vector (make-string 28 :initial-element #\\a) t))
               (writer (th:make-thread
                        (lambda ()
                          (loop :while (svref cell 1)
                                :do (let ((s (make-string 28 :initial-element #\\a)))
                                      (setf (svref cell 0) s
                                            (schar s 25) (code-char 233)
                                            (schar s 26) (code-char 233)
                                            (schar s 25) #\\a)))))))
          (unwind-protect
               (check (loop :repeat 20000
                            :always (handler-case
                                        (<= 28 (sock:socket-send client (svref cell 0)) 30)
                                      (sock:socket-error () t)
                                      (type-error () nil))))
            (setf (svref cell 1) nil)
            (th:join-thread writer))))))" :threads t))

(deftest socket-wait-and-errors
  (%eval-socket-forms "
  (check (null (sock:wait-for-input '() :timeout 0)))
  (check (null (sock:wait-for-input '() :timeout 0.02)))
  (sock:with-socket (listener (sock:tcp-listen \"127.0.0.1\" 0))
    (let ((port (nth-value 1 (sock:socket-local-address listener))))
      (sock:with-socket (client (sock:tcp-connect \"127.0.0.1\" port))
        (sock:with-socket (server (sock:tcp-accept listener :timeout 2))
          (let ((cs (sock:socket-stream client))
                (ss (sock:socket-stream server)))
            (write-string (format nil \"line1~%line2~%\") ss)
            (finish-output ss)
            (check (string= (read-line cs) \"line1\"))
            (multiple-value-bind (ready rem)
                (sock:wait-for-input (list listener client) :timeout 1)
              (check (equal ready (list client)))
              (check (and (numberp rem) (> rem 0))))
            (check (string= (read-line cs) \"line2\"))))))
    (let ((closed (sock:udp-open)))
      (sock:socket-close closed)
      (check (handler-case (progn (sock:wait-for-input closed :timeout 0) nil)
               (sock:socket-error (c)
                 (and (eq (sock:socket-error-kind c) ':bad-file-descriptor)
                      (eq (sock:socket-error-socket c) closed)))))
      (check (handler-case (progn (sock:socket-option closed ':broadcast) nil)
               (sock:socket-error (c)
                 (eq (sock:socket-error-kind c) ':bad-file-descriptor))))))
  (let* ((probe (sock:tcp-listen \"127.0.0.1\" 0))
         (unused-port (nth-value 1 (sock:socket-local-address probe))))
    (sock:socket-close probe)
    (check (handler-case (progn (sock:tcp-connect \"127.0.0.1\" unused-port :timeout 2) nil)
             (sock:connection-refused-error (c)
               (eq (sock:socket-error-kind c) ':connection-refused))
             (sock:socket-timeout-error () t))))"))

(deftest socket-edge-cases-and-concurrency
  (%eval-socket-forms "
  (defun signal-until (donep thread condition)
    \"Interrupt THREAD to signal CONDITION until DONEP returns true. Wait for
each interrupt to end before the next: interrupts can nest without a bound.\"
    (let ((ended t))
      (loop :until (funcall donep) :do
        (when ended
          (setq ended nil)
          (ignore-errors
            (th:interrupt-thread thread (lambda ()
                                          (unwind-protect (signal condition)
                                            (setq ended t))))))
        (th:thread-yield))))
  (check (handler-case (progn (sock:resolve-host \"fe80::1%1\") nil)
           (sock:invalid-address-error () t)))
  (check (handler-case (progn (sock:udp-open :family ':bogus) nil)
           (type-error () t)))
  (let* ((orig (sock:udp-open))
         (dup (copy-structure orig)))
    (check (sock:socket-open-p dup))
    (check (sock:socket-close orig))
    (check (not (sock:socket-open-p dup)))
    (check (null (sock:socket-close dup))))
  (sock:with-socket (server (sock:udp-open :local-host \"127.0.0.1\" :local-port 0))
    (let ((port (nth-value 1 (sock:socket-local-address server))))
      (sock:with-socket (client (sock:udp-open))
        (sock:socket-send client \"hi\" :host \"127.0.0.1\" :port port)
        (check (equal (sock:wait-for-input server :timeout 2) (list server)))
        (check (handler-case (progn (sock:socket-receive server (make-string 4)) nil)
                 (type-error () t)))
        (let ((buf (make-array 4 :element-type '(unsigned-byte 8))))
          (check (= (sock:socket-receive server buf) 2))
          (check (and (= (aref buf 0) (char-code #\\h)) (= (aref buf 1) (char-code #\\i))))))))
  (sock:with-socket (listener (sock:tcp-listen \"127.0.0.1\" 0))
    (let ((port (nth-value 1 (sock:socket-local-address listener))))
      (check (handler-case
                 (sock:with-socket (dup (sock:tcp-listen \"127.0.0.1\" port
                                                         :reuse-address nil))
                   nil)
               (sock:address-in-use-error () t)
               (sock:socket-error (c)
                 (eq (sock:socket-error-kind c) ':operation-not-permitted))))
      (sock:with-socket (client (sock:tcp-connect \"127.0.0.1\" port :local-host \"localhost\"))
        (sock:with-socket (server (sock:tcp-accept listener :timeout 2))
          (check (handler-case (progn (sock:socket-send client \"x\") nil)
                   (sock:socket-error (c)
                     (eq (sock:socket-error-kind c) ':invalid-argument))))
          (check (handler-case (progn (sock:socket-receive client (make-array 4 :element-type '(unsigned-byte 8))) nil)
                   (sock:socket-error (c)
                     (eq (sock:socket-error-kind c) ':invalid-argument))))
          (check (sock:socket-open-p server))))
      (check (handler-case (progn (sock:tcp-connect \"127.0.0.1\" port :element-type 'float) nil)
               (error (c) (not (typep c 'sock:socket-error)))))
      (let ((extra (handler-case (sock:tcp-accept listener :timeout 0.05)
                     (sock:socket-timeout-error () nil))))
        (when extra (sock:socket-close extra)))
      (sock:with-socket (raw-client (sock:tcp-connect \"127.0.0.1\" port :element-type nil))
        (sock:with-socket (server (sock:tcp-accept listener :timeout 2 :element-type nil))
          (check (null (sock:socket-stream raw-client)))
          (check (= (sock:socket-send raw-client \"raw\") 3))
          (let ((buf (make-array 8 :element-type '(unsigned-byte 8))))
            (check (= (sock:socket-receive server buf) 3))
            (check (= (aref buf 0) (char-code #\\r))))))
      (sock:with-socket (client (sock:tcp-connect \"127.0.0.1\" port :element-type 'character
                                                  :receive-timeout 2))
        (sock:with-socket (server (sock:tcp-accept listener :timeout 2
                                                   :element-type '(unsigned-byte 8)))
          (let ((cs (sock:socket-stream client))
                (ss (sock:socket-stream server)))
            (write-byte #xC3 ss)
            (finish-output ss)
            (sock:wait-for-input client :timeout 2)
            (check (null (listen cs)))
            (check (null (read-char-no-hang cs nil ':eof)))
            (write-byte #xA9 ss)
            (finish-output ss)
            (sock:wait-for-input client :timeout 2)
            (check (eql (read-char-no-hang cs nil ':eof) (code-char #xE9)))
            (sock:socket-shutdown server ':output)
            (sock:wait-for-input client :timeout 2)
            (check (eq (read-char-no-hang cs nil ':eof) ':eof)))))
      (let* ((start (get-internal-real-time))
             (r1 nil)
             (r2 nil)
             (t1 (th:make-thread
                  (lambda ()
                    (setq r1 (handler-case
                                 (let ((s (sock:tcp-accept listener :timeout 0.15)))
                                   (sock:socket-close s)
                                   ':accepted)
                               (sock:socket-timeout-error () ':timeout))))))
             (t2 (th:make-thread
                  (lambda ()
                    (setq r2 (handler-case
                                 (let ((s (sock:tcp-accept listener :timeout 0.15)))
                                   (sock:socket-close s)
                                   ':accepted)
                               (sock:socket-timeout-error () ':timeout)))))))
        (sleep 0.03)
        (sock:with-socket (c (sock:tcp-connect \"127.0.0.1\" port :timeout 2))
          (th:join-thread t1)
          (th:join-thread t2))
        (let ((elapsed (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
          (check (or (and (eq r1 ':accepted) (eq r2 ':timeout))
                     (and (eq r1 ':timeout) (eq r2 ':accepted))))
          (check (< elapsed 1.0))))
      (sock:with-socket (client (sock:tcp-connect \"127.0.0.1\" port :element-type 'character
                                                  :external-format '(:utf-8 :newline :crlf)
                                                  :receive-timeout 2))
        (sock:with-socket (server (sock:tcp-accept listener :timeout 2
                                                   :element-type '(unsigned-byte 8)))
          (let ((cs (sock:socket-stream client))
                (ss (sock:socket-stream server)))
            (write-byte 13 ss)
            (finish-output ss)
            (sock:wait-for-input client :timeout 2)
            (check (null (listen cs)))
            (check (null (read-char-no-hang cs nil ':eof)))
            (write-byte 10 ss)
            (finish-output ss)
            (sock:wait-for-input client :timeout 2)
            (check (eql (read-char-no-hang cs nil ':eof) #\\Newline))
            (check (null (read-char-no-hang cs nil ':eof)))
            (write-byte (char-code #\\Z) ss)
            (finish-output ss)
            (check (eql (read-char cs) #\\Z))
            (check (null (listen cs)))
            (unread-char #\\Z cs)
            (check (eql (read-char cs) #\\Z))
            (let ((dup (copy-structure cs)))
              (write-char #\\X cs)
              (finish-output cs)
              ;; Closing a stream alias after flush must not duplicate X.
              (close dup)
              (check (not (open-stream-p cs)))
              (check (not (sock:socket-open-p client)))
              (check (= (read-byte ss) (char-code #\\X)))
              (check (eq (read-byte ss nil ':eof) ':eof))
              ;; Writing/flushing a closed socket stream signals socket-stream-error.
              (check (handler-case (progn (write-char #\\Y cs) nil)
                       (stream-error () t)))
              (check (handler-case (progn (miser-internal/sockets/sockets::%acquire-stream-fd
                                           (miser-internal/sockets/sockets::%socket-handle client)
                                           cs client)
                                          nil)
                       (sock:socket-stream-error (c)
                         (and (eq (stream-error-stream c) cs)
                              (eq (sock:socket-error-socket c) client)
                              (eq (sock:socket-error-kind c) ':bad-file-descriptor)))))))))
      (sock:with-socket (client (sock:tcp-connect \"127.0.0.1\" port :element-type 'character
                                                  :external-format '(:utf-8 :replacement \"\")
                                                  :receive-timeout 2))
        (sock:with-socket (server (sock:tcp-accept listener :timeout 2
                                                   :element-type '(unsigned-byte 8)))
          (let ((cs (sock:socket-stream client))
                (ss (sock:socket-stream server)))
            (write-byte #xFF ss)
            (finish-output ss)
            (sock:wait-for-input client :timeout 2)
            (check (null (listen cs)))
            (check (null (read-char-no-hang cs nil ':eof)))
            ;; Skipping malformed bytes with :replacement \"\" must rescan buffered bytes.
            (write-byte #xFF ss)
            (write-byte (char-code #\\A) ss)
            (write-byte #xFF ss)
            (write-byte (char-code #\\B) ss)
            (finish-output ss)
            (sock:wait-for-input client :timeout 2)
            (check (listen cs))
            (check (eql (read-char-no-hang cs nil ':eof) #\\A))
            (check (eql (read-char-no-hang cs nil ':eof) #\\B))
            (sock:socket-shutdown server ':output)
            (sock:wait-for-input client :timeout 2)
            (check (eq (read-char-no-hang cs nil ':eof) ':eof)))))
      (sock:with-socket (client (sock:tcp-connect \"127.0.0.1\" port
                                                  :element-type '(unsigned-byte 16)
                                                  :receive-timeout 2))
        (sock:with-socket (server (sock:tcp-accept listener :timeout 2
                                                   :element-type '(unsigned-byte 8)))
          (let ((cs (sock:socket-stream client))
                (ss (sock:socket-stream server)))
            (write-byte #x34 ss)
            (finish-output ss)
            (sock:wait-for-input client :timeout 2)
            (check (null (listen cs)))
            (write-byte #x12 ss)
            (finish-output ss)
            (sock:wait-for-input client :timeout 2)
            (check (listen cs))
            (check (= (read-byte cs) #x1234)))))))
  (let* ((listener (sock:tcp-listen \"127.0.0.1\" 0))
         (result nil)
         (worker (th:make-thread
                  (lambda ()
                    (setq result (handler-case
                                     (let ((s (sock:tcp-accept listener)))
                                       (sock:socket-close s)
                                       ':accepted)
                                   (sock:socket-error (c)
                                     (cond ((eq (sock:socket-error-kind c) ':bad-file-descriptor)
                                            ':closed)
                                           (t (sock:socket-error-kind c))))))))))
    (sleep 0.04)
    (check (sock:socket-close listener))
    (th:join-thread worker)
    (check (eq result ':closed)))
  (let* ((interrupted nil)
         (worker (th:make-thread
                  (lambda ()
                    (catch 'stop
                      (sock:wait-for-input '() :timeout nil))
                    (setq interrupted t)))))
    (sleep 0.04)
    (th:interrupt-thread worker (lambda () (throw 'stop nil)))
    (th:join-thread worker)
    (check interrupted))
  ;; Closing an unconnected UDP socket wakes blocked receive and wait-for-input promptly.
  (let* ((udp (sock:udp-open :local-host \"127.0.0.1\" :local-port 0))
         (recv-result nil)
         (wait-result nil)
         (t-recv (th:make-thread
                  (lambda ()
                    (setq recv-result
                          (handler-case
                              (let ((buf (make-array 8 :element-type '(unsigned-byte 8))))
                                (sock:socket-receive udp buf)
                                ':received)
                            (sock:socket-error (c)
                              (cond ((eq (sock:socket-error-kind c) ':bad-file-descriptor)
                                     ':closed)
                                    (t (sock:socket-error-kind c)))))))))
         (t-wait (th:make-thread
                  (lambda ()
                    (setq wait-result
                          (handler-case
                              (progn (sock:wait-for-input udp :timeout 5) ':returned)
                            (sock:socket-error (c)
                              (cond ((eq (sock:socket-error-kind c) ':bad-file-descriptor)
                                     ':closed)
                                    (t (sock:socket-error-kind c))))))))))
    (sleep 0.04)
    (check (sock:socket-close udp))
    (th:join-thread t-recv)
    (th:join-thread t-wait)
    (check (eq recv-result ':closed))
    (check (eq wait-result ':closed)))
  ;; Unconnected UDP ignores ICMP port-unreachable from a closed loopback port.
  (let ((closed-port (sock:with-socket (tmp (sock:udp-open :local-host \"127.0.0.1\"
                                                           :local-port 0))
                       (nth-value 1 (sock:socket-local-address tmp)))))
    (sock:with-socket (srv (sock:udp-open :local-host \"127.0.0.1\" :local-port 0
                                          :receive-timeout 0.1))
      (sock:with-socket (peer (sock:udp-open :local-host \"127.0.0.1\" :local-port 0))
        (let ((srv-port (nth-value 1 (sock:socket-local-address srv)))
              (buf (make-array 16 :element-type '(unsigned-byte 8))))
          (sock:socket-send srv \"ping\" :host \"127.0.0.1\" :port closed-port)
          (sleep 0.03)
          ;; Must time out rather than signal connection-reset-error on Windows.
          (check (handler-case (progn (sock:socket-receive srv buf) nil)
                   (sock:socket-timeout-error () t)))
          ;; Subsequent datagrams from live peers still arrive intact.
          (sock:socket-send peer \"ok\" :host \"127.0.0.1\" :port srv-port)
          (multiple-value-bind (n addr port) (sock:socket-receive srv buf)
            (declare (ignore addr port))
            (check (= n 2))
            (check (= (aref buf 0) (char-code #\\o)))
            (check (= (aref buf 1) (char-code #\\k))))))))
  ;; Closing a TCP socket wakes blocked raw socket-receive and stream read-line.
  (sock:with-socket (listener (sock:tcp-listen \"127.0.0.1\" 0))
    (let ((port (nth-value 1 (sock:socket-local-address listener))))
      (let* ((client (sock:tcp-connect \"127.0.0.1\" port :element-type nil))
             (server (sock:tcp-accept listener :timeout 2 :element-type nil))
             (recv-result nil)
             (worker (th:make-thread
                      (lambda ()
                        (setq recv-result
                              (handler-case
                                  (let ((buf (make-array 16 :element-type '(unsigned-byte 8))))
                                    (sock:socket-receive client buf)
                                    ':returned)
                                (sock:socket-error (c)
                                  (cond ((eq (sock:socket-error-kind c) ':bad-file-descriptor)
                                         ':closed)
                                        (t (sock:socket-error-kind c))))))))))
        (unwind-protect
             (progn
               (sleep 0.04)
               (check (sock:socket-close client))
               (th:join-thread worker)
               (check (eq recv-result ':closed))
               (check (not (sock:socket-open-p client))))
          (sock:socket-close client :abort t)
          (sock:socket-close server :abort t)))
      (let* ((client (sock:tcp-connect \"127.0.0.1\" port :element-type 'character))
             (server (sock:tcp-accept listener :timeout 2 :element-type nil))
             (cs (sock:socket-stream client))
             (read-result nil)
             (worker (th:make-thread
                      (lambda ()
                        (setq read-result
                              (handler-case
                                  (progn (read-line cs) ':returned)
                                (sock:socket-stream-error () ':closed)))))))
        (unwind-protect
             (progn
               (sleep 0.04)
               (check (sock:socket-close client :abort t))
               (th:join-thread worker)
               (check (eq read-result ':closed))
               (check (not (sock:socket-open-p client)))
               (check (not (open-stream-p cs))))
          (sock:socket-close client :abort t)
          (sock:socket-close server :abort t)))
      ;; interrupt-thread and with-timeout wake blocked TCP socket-stream reads
      ;; while leaving the stream open and usable afterwards.
      (sock:with-socket (client (sock:tcp-connect \"127.0.0.1\" port
                                                  :element-type '(unsigned-byte 8)))
        (sock:with-socket (server (sock:tcp-accept listener :timeout 2
                                                   :element-type '(unsigned-byte 8)))
          (let* ((cs (sock:socket-stream client))
                 (ss (sock:socket-stream server))
                 (interrupted nil)
                 (worker (th:make-thread
                          (lambda ()
                            (let ((buf (make-array 4 :element-type '(unsigned-byte 8))))
                              (setq interrupted
                                    (handler-case
                                        (progn (read-sequence buf cs) ':returned)
                                      (miser-sys:interactive-interrupt () ':interrupted))))))))
            (sleep 0.04)
            (th:interrupt-thread worker
                                 (lambda () (error 'miser-sys:interactive-interrupt)))
            (th:join-thread worker)
            (check (eq interrupted ':interrupted))
            ;; with-timeout must also wake a blocked socket-stream read promptly.
            (let ((timed-out
                    (handler-case
                        (th:with-timeout 0.08
                          (let ((buf (make-array 4 :element-type '(unsigned-byte 8))))
                            (read-sequence buf cs)
                            ':returned))
                      (th:timeout () ':timeout))))
              (check (eq timed-out ':timeout)))
            ;; The stream remains intact after both interruptions.
            (write-byte 42 ss)
            (finish-output ss)
            (check (= (read-byte cs) 42)))))
      ;; Concurrent readers on the same socket do not lose interruptibility or
      ;; block indefinitely past SO_RCVTIMEO when only 1 byte arrives.
      (sock:with-socket (client (sock:tcp-connect \"127.0.0.1\" port
                                                  :element-type '(unsigned-byte 8)
                                                  :receive-timeout 0.12))
        (sock:with-socket (server (sock:tcp-accept listener :timeout 2
                                                   :element-type '(unsigned-byte 8)))
          (let* ((cs (sock:socket-stream client))
                 (ss (sock:socket-stream server))
                 (r1 nil) (r2 nil)
                 (t0 (get-internal-real-time))
                 (th1 (th:make-thread
                       (lambda ()
                         (setq r1 (handler-case (read-byte cs)
                                    (sock:socket-timeout-error () ':timeout))))))
                 (th2 (th:make-thread
                       (lambda ()
                         (setq r2 (handler-case (read-byte cs)
                                    (sock:socket-timeout-error () ':timeout)))))))
            (sleep 0.02)
            (write-byte 77 ss)
            (finish-output ss)
            (th:join-thread th1)
            (th:join-thread th2)
            (check (or (and (eql r1 77) (eq r2 ':timeout))
                       (and (eql r2 77) (eq r1 ':timeout))))
            (check (< (/ (- (get-internal-real-time) t0) internal-time-units-per-second) 1.0))
            ;; Two bytes delivered to two concurrent stream readers must reach both without stranding.
            (let* ((a nil) (b nil)
                   (ta (th:make-thread (lambda () (setq a (read-byte cs)))))
                   (tb (th:make-thread (lambda () (setq b (read-byte cs))))))
              (sleep 0.02)
              (write-byte 17 ss)
              (write-byte 42 ss)
              (finish-output ss)
              (th:join-thread ta)
              (th:join-thread tb)
              (check (or (and (eql a 17) (eql b 42))
                         (and (eql a 42) (eql b 17))))))))
      ;; SO_RCVTIMEO deadline is preserved across returning interrupt handlers
      ;; even when handlers perform locally caught throws or duplex writes.
      (sock:with-socket (client (sock:tcp-connect \"127.0.0.1\" port
                                                  :element-type '(unsigned-byte 8)
                                                  :receive-timeout 0.15))
        (sock:with-socket (server (sock:tcp-accept listener :timeout 2
                                                   :element-type '(unsigned-byte 8)))
          (let* ((cs (sock:socket-stream client))
                 (outcome nil)
                 (irqs 0)
                 (t0 (get-internal-real-time))
                 (worker (th:make-thread
                          (lambda ()
                            (setq outcome
                                  (handler-case (progn (read-byte cs) ':data)
                                    (sock:socket-timeout-error () ':timeout)))))))
            (dotimes (i 6)
              (sleep 0.035)
              (when (th:thread-alive-p worker)
                (ignore-errors
                  (th:interrupt-thread worker
                                       (lambda ()
                                         (catch 'local (throw 'local nil))
                                         (write-byte 1 cs)
                                         (finish-output cs)
                                         (incf irqs))))))
            (th:join-thread worker)
            (check (eq outcome ':timeout))
            (check (> irqs 0))
            (check (< (/ (- (get-internal-real-time) t0) internal-time-units-per-second) 0.6)))))
      ;; wait-for-input with one shutdown-receive socket and one readable socket
      ;; reports BOTH sockets as ready.
      (sock:with-socket (c1 (sock:tcp-connect \"127.0.0.1\" port :element-type '(unsigned-byte 8)))
        (sock:with-socket (s1 (sock:tcp-accept listener :timeout 2 :element-type '(unsigned-byte 8)))
          (sock:with-socket (c2 (sock:tcp-connect \"127.0.0.1\" port :element-type '(unsigned-byte 8)))
            (sock:with-socket (s2 (sock:tcp-accept listener :timeout 2 :element-type '(unsigned-byte 8)))
              (sock:socket-shutdown c1 ':input)
              (write-byte 99 (sock:socket-stream s2))
              (finish-output (sock:socket-stream s2))
              (sleep 0.02)
              (let ((ready (sock:wait-for-input (list c1 c2) :timeout 1)))
                (check (member c1 ready))
                (check (member c2 ready)))))))
      ;; with-timeout interrupts blocking reads on subprocess stdout pipes.
      (let* ((cmd (if (member ':windows *features*)
                      \"ping -n 6 127.0.0.1 >nul\"
                      \"sleep 5\"))
             (proc (miser-sys:run-program cmd :output ':stream :wait nil)))
        (unwind-protect
             (let ((t0 (get-internal-real-time))
                   (res (handler-case
                            (th:with-timeout 0.1
                              (read-line (miser-sys:process-output proc) nil ':eof))
                          (th:timeout () ':timeout))))
               (check (eq res ':timeout))
               (check (< (/ (- (get-internal-real-time) t0) internal-time-units-per-second) 1.5)))
          (ignore-errors (miser-sys:process-kill proc))
          (ignore-errors (miser-sys:process-wait proc))
          (ignore-errors (miser-sys:process-close proc))))
      ;; Stop the idle timeout timer thread before later thread-snapshot tests.
      (when miser-internal/kernel/system:*other-threads-hook*
        (funcall miser-internal/kernel/system:*other-threads-hook*))
      ;; Nested clear-output / finish-output during %flush-buffer error handling
      ;; must not resurrect stale buffered bytes on unwind.
      (sock:with-socket (client (sock:tcp-connect \"127.0.0.1\" port
                                                  :element-type '(unsigned-byte 8)
                                                  :buffering ':full))
        (sock:with-socket (server (sock:tcp-accept listener :timeout 2
                                                   :element-type '(unsigned-byte 8)))
          (let ((cs (sock:socket-stream client))
                (ss (sock:socket-stream server))
                (filler (make-array 4096 :element-type '(unsigned-byte 8) :initial-element #x11))
                (seen-66 0)
                (seen-after-66 0)
                (drainer nil))
            (setf (sock:socket-option client ':send-buffer) 4096
                  (sock:socket-option server ':receive-buffer) 4096
                  (sock:socket-option client ':send-timeout) 0.03)
            (loop
              (unless (handler-case (progn (write-sequence filler cs) (finish-output cs) t)
                        (sock:socket-stream-error () nil))
                (return)))
            (clear-output cs)
            (dotimes (i 100)
              (write-byte #x5A cs))
            (let ((outcome
                    (block done
                      (handler-bind
                          ((sock:socket-stream-error
                             (lambda (c)
                               (declare (ignore c))
                               (setf (sock:socket-option client ':send-timeout) 5)
                               (setq drainer
                                     (th:make-thread
                                      (lambda ()
                                        (let ((buf (make-array 4096 :element-type '(unsigned-byte 8))))
                                          (loop
                                            (let ((n (read-sequence buf ss)))
                                              (when (= n 0) (return))
                                              (dotimes (i n)
                                                (let ((b (aref buf i)))
                                                  (cond ((= b #x66)
                                                         (setq seen-66 (+ seen-66 1)))
                                                        ((> seen-66 0)
                                                         (setq seen-after-66 (+ seen-after-66 1))))))))))))
                               (finish-output cs)
                               (dotimes (i 5)
                                 (write-byte #x66 cs))
                               (return-from done ':recovered))))
                        (finish-output cs)
                        ':direct))))
              (check (eq outcome ':recovered))
              (check (= (miser-internal/streams/fd::%out-fill cs) 5))
              (close cs)
              (th:join-thread drainer)
              (check (= seen-66 5))
              (check (= seen-after-66 0))))))
      ;; socket-close :abort t cancels a stalled CL:CLOSE flush on another thread.
      (let* ((client (sock:tcp-connect \"127.0.0.1\" port
                                       :element-type '(unsigned-byte 8)
                                       :buffering ':full))
             (server (sock:tcp-accept listener :timeout 2 :element-type '(unsigned-byte 8)))
             (cs (sock:socket-stream client))
             (filler (make-array 4096 :element-type '(unsigned-byte 8) :initial-element #x22))
             (close-result nil)
             (worker nil))
        (unwind-protect
             (progn
               (setf (sock:socket-option client ':send-buffer) 4096
                     (sock:socket-option server ':receive-buffer) 4096
                     (sock:socket-option client ':send-timeout) 0.03)
               (loop
                 (unless (handler-case (progn (write-sequence filler cs) (finish-output cs) t)
                           (sock:socket-stream-error () nil))
                   (return)))
               (clear-output cs)
               (setf (sock:socket-option client ':send-timeout) nil)
               (dotimes (i 2048)
                 (write-byte #x33 cs))
               (setq worker
                     (th:make-thread
                      (lambda ()
                        (setq close-result
                              (handler-case (progn (close cs) ':closed-ok)
                                (sock:socket-stream-error () ':aborted))))))
               (sleep 0.04)
               (check (sock:socket-close client :abort t))
               (check (not (sock:socket-open-p client)))
               (check (not (open-stream-p cs)))
               (th:join-thread worker)
               (check (eq close-result ':aborted)))
          (sock:socket-close client :abort t)
          (sock:socket-close server :abort t)))
      ;; Interrupting socket creation must not leak raw OS descriptors, and
      ;; interrupting (socket-close ... :abort t) must not wedge stream sockets.
      (let* ((irq (make-condition 'condition))
             (fd-before (sock:with-socket (probe (sock:udp-open))
                          (sock:with-socket-descriptor (d probe) d)))
             (done nil)
             (worker
               (th:make-thread
                (lambda ()
                  (unwind-protect
                       (dotimes (i 250)
                         (let ((s nil))
                           (unwind-protect
                                (handler-case (setq s (sock:udp-open))
                                  (condition (c)
                                    (unless (eq c irq)
                                      (error c))))
                             (when s (sock:socket-close s)))))
                    (setq done t))))))
        (signal-until (lambda () done) worker irq)
        (th:join-thread worker)
        (miser-ext:gc)
        (unless (member ':windows *features*)
          (let ((fd-after (sock:with-socket (probe (sock:udp-open))
                            (sock:with-socket-descriptor (d probe) d))))
            (check (<= fd-after fd-before)))))
      (let* ((irq (make-condition 'condition))
             (wedged 0)
             (done nil)
             (worker
               (th:make-thread
                (lambda ()
                  (unwind-protect
                       (dotimes (i 100)
                         (let* ((client (sock:tcp-connect \"127.0.0.1\" port))
                                (server (sock:tcp-accept listener :timeout 2 :element-type nil)))
                           (unwind-protect
                                (progn
                                  (handler-case (sock:socket-close client :abort t)
                                    (condition (c)
                                      (unless (eq c irq)
                                        (error c))))
                                  (when (sock:socket-open-p client)
                                    (unless (sock:socket-close client)
                                      (incf wedged))))
                             (sock:socket-close client :abort t)
                             (sock:socket-close server :abort t))))
                    (setq done t))))))
        (signal-until (lambda () done) worker irq)
        (th:join-thread worker)
        (check (= wedged 0)))
      ;; Interrupting tcp-accept must not leak accepted raw OS descriptors.
      (let* ((irq (make-condition 'condition))
             (fd-before (sock:with-socket (probe (sock:udp-open))
                          (sock:with-socket-descriptor (d probe) d)))
             (done nil)
             (connector
               (th:make-thread
                (lambda ()
                  (loop :until done :do
                    (handler-case
                        (let ((c (sock:tcp-connect \"127.0.0.1\" port :timeout 0.1 :element-type nil)))
                          (sock:socket-close c))
                      (sock:socket-error () nil))))))
             (acceptor
               (th:make-thread
                (lambda ()
                  (unwind-protect
                       (dotimes (i 120)
                         (let ((s nil))
                           (unwind-protect
                                (handler-case
                                    (setq s (sock:tcp-accept listener :timeout 0.5 :element-type nil))
                                  (sock:socket-timeout-error () nil)
                                  (condition (c)
                                    (unless (eq c irq)
                                      (error c))))
                             (when s (sock:socket-close s)))))
                    (setq done t))))))
        (signal-until (lambda () done) acceptor irq)
        (th:join-thread acceptor)
        (th:join-thread connector)
        (miser-ext:gc)
        (unless (member ':windows *features*)
          (let ((fd-after (sock:with-socket (probe (sock:udp-open))
                            (sock:with-socket-descriptor (d probe) d))))
            (check (<= fd-after fd-before)))))))" :threads t))
