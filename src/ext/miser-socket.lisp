(defpackage #:miser-socket
  (:use)
  (:export
   ;; Addresses and name resolution
   #:parse-address
   #:format-address
   #:address-family
   #:address-equal
   #:resolve-host
   #:reverse-lookup
   #:host-name

   ;; Socket types and lifecycle
   #:socket
   #:socketp
   #:tcp-socket
   #:tcp-socket-p
   #:tcp-listener
   #:tcp-listener-p
   #:udp-socket
   #:udp-socket-p
   #:socket-open-p
   #:socket-family
   #:with-socket-descriptor
   #:acquire-socket-descriptor
   #:release-socket-descriptor
   #:socket-stream
   #:make-socket-stream
   #:udp-connected-p
   #:socket-local-address
   #:socket-peer-address
   #:socket-close
   #:socket-shutdown
   #:with-socket

   ;; TCP, UDP, options, and readiness
   #:tcp-connect
   #:tcp-listen
   #:tcp-accept
   #:udp-open
   #:socket-send
   #:socket-receive
   #:socket-option
   #:wait-for-input

   ;; Conditions
   #:socket-error
   #:socket-error-socket
   #:socket-error-kind
   #:socket-error-code
   #:socket-stream-error
   #:socket-timeout-error
   #:connection-refused-error
   #:connection-reset-error
   #:address-in-use-error
   #:invalid-address-error
   #:name-resolution-error
   #:name-resolution-error-host
   #:host-not-found-error
   #:temporary-name-error)
  (:documentation
   "Miser's networking interface: IPv4 and IPv6 addresses (4- and 16-byte
octet vectors), DNS resolution, TCP clients and listeners, UDP datagrams,
duplex socket streams, socket options, readiness polling, and typed network
conditions.

Supported SOCKET-OPTION keywords (also used by TCP-CONNECT, TCP-LISTEN, and
UDP-OPEN):
  Booleans: :REUSE-ADDRESS :NODELAY :KEEPALIVE :BROADCAST :IPV6-ONLY
  Timeouts: :RECEIVE-TIMEOUT :SEND-TIMEOUT (nonnegative seconds, or NIL)
  Sizes:    :RECEIVE-BUFFER :SEND-BUFFER (positive byte counts)

SOCKET-ERROR-KIND returns a canonical keyword describing any SOCKET-ERROR,
including :ADDRESS-IN-USE :ADDRESS-NOT-AVAILABLE :ALREADY-SHUTDOWN
:BAD-FILE-DESCRIPTOR :CONNECTION-ABORTED :CONNECTION-REFUSED
:CONNECTION-RESET :HOST-DOWN :HOST-NOT-FOUND :HOST-UNREACHABLE
:IN-PROGRESS :INTERRUPTED :INVALID-ADDRESS :INVALID-ARGUMENT
:NETWORK-DOWN :NETWORK-RESET :NETWORK-UNREACHABLE :NO-BUFFERS :NO-RECOVERY
:NOT-CONNECTED :OPERATION-NOT-PERMITTED :OPERATION-NOT-SUPPORTED :OTHER
:OUT-OF-MEMORY :PROTOCOL-NOT-SUPPORTED :SOCKET-TYPE-NOT-SUPPORTED :TIMEOUT
:TRY-AGAIN.

Saving a world marks saved socket handles closed on restart without closing
descriptors in the new process; re-establish connections from
MISER-SYS:*INIT-HOOKS*."))
