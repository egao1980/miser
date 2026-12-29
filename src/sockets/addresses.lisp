(defpackage #:miser-internal/sockets/addresses
  (:use #:cl #:miser-internal/kernel/primitives)
  (:import-from #:miser-internal/kernel/strings #:ensure-simple-string)
  (:import-from #:miser-internal/sockets/conditions #:signal-name-resolution-error)
  (:import-from #:miser-socket
                #:parse-address #:format-address #:address-family #:address-equal
                #:resolve-host #:reverse-lookup #:host-name
                #:invalid-address-error #:host-not-found-error)
  (:export
   #:check-family
   #:u8-vector-p
   #:resolve-single-address
   #:family-wildcard)
  (:documentation
   "IPv4 and IPv6 address parsing, canonical formatting, validation, and DNS
forward and reverse resolution for MISER-SOCKET."))

(in-package #:miser-internal/sockets/addresses)

(defun %u8-vector (&rest octets)
  (let* ((n (length octets))
         (v (make-array n :element-type '(unsigned-byte 8))))
    (loop :for byte :in octets
          :for i :from 0
          :do (setf (aref v i) byte))
    v))

(defparameter *ipv4-any* (%u8-vector 0 0 0 0))
(defparameter *ipv6-any* (%u8-vector 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0))

(defun check-family (family)
  (unless (member family '(nil :ipv4 :ipv6))
    (error 'type-error :datum family :expected-type '(member nil :ipv4 :ipv6)))
  family)

(defun u8-vector-p (object)
  (typep object '(simple-array (unsigned-byte 8) (*))))

(defun coerce-address (address)
  "Return a 4- or 16-byte (simple-array (unsigned-byte 8) (*)) for ADDRESS,
which may be an octet vector or an IP literal string. Signal
INVALID-ADDRESS-ERROR if ADDRESS is not a valid address."
  (cond ((u8-vector-p address)
         (let ((len (length address)))
           (unless (or (= len 4) (= len 16))
             (error 'invalid-address-error
                    :detail (format nil "Address vector must have length 4 or 16, not ~D." len)))
           address))
        ((stringp address)
         (parse-address address :errorp t))
        ((vectorp address)
         (let ((len (length address)))
           (unless (or (= len 4) (= len 16))
             (error 'invalid-address-error
                    :detail (format nil "Address vector must have length 4 or 16, not ~D." len)))
           (let ((out (make-array len :element-type '(unsigned-byte 8))))
             (dotimes (i len out)
               (let ((octet (aref address i)))
                 (unless (typep octet '(unsigned-byte 8))
                   (error 'invalid-address-error
                          :detail (format nil "Invalid octet ~S in address vector." octet)))
                 (setf (aref out i) octet))))))
        (t (error 'invalid-address-error
                  :detail (format nil "~S is not a valid IP address." address)))))

(defun address-family (address)
  "Return :IPV4 for a 4-byte IPv4 address or :IPV6 for a 16-byte IPv6 address.
ADDRESS may be an octet vector or an IP literal string."
  (let ((bytes (coerce-address address)))
    (cond ((= (length bytes) 4) ':ipv4)
          (t ':ipv6))))

(defun address-equal (a b)
  "True if A and B denote the same IP address (octet vectors or literal strings)."
  (let ((va (coerce-address a))
        (vb (coerce-address b)))
    (and (= (length va) (length vb))
         (dotimes (i (length va) t)
           (unless (= (aref va i) (aref vb i))
             (return nil))))))

(defun family-wildcard (family)
  "Return the wildcard address for FAMILY (:IPV4 or :IPV6; NIL defaults to :IPV4)."
  (check-family family)
  (cond ((eq family ':ipv6) *ipv6-any*)
        (t *ipv4-any*)))

;;;; Literal IPv4 and IPv6 parsing (pure, no OS resolver calls)

(defun %parse-ipv4-slice (string start end)
  "Parse an IPv4 dotted-quad in STRING[START..END) into a 4-byte u8-vector, or
return NIL if invalid."
  (let ((out (make-array 4 :element-type '(unsigned-byte 8)))
        (pos start))
    (dotimes (octet-index 4)
      (when (>= pos end)
        (return-from %parse-ipv4-slice nil))
      (let ((value 0)
            (digits 0))
        (loop
          (when (>= pos end)
            (return))
          (let ((ch (char string pos)))
            (cond ((char<= #\0 ch #\9)
                   (when (and (= digits 1) (= value 0))
                     (return-from %parse-ipv4-slice nil))
                   (setq value (+ (* value 10) (- (char-code ch) (char-code #\0)))
                         digits (+ digits 1)
                         pos (+ pos 1))
                   (when (or (> digits 3) (> value 255))
                     (return-from %parse-ipv4-slice nil)))
                  (t (return)))))
        (when (= digits 0)
          (return-from %parse-ipv4-slice nil))
        (setf (aref out octet-index) value)
        (cond ((< octet-index 3)
               (unless (and (< pos end) (char= (char string pos) #\.))
                 (return-from %parse-ipv4-slice nil))
               (setq pos (+ pos 1)))
              ((/= pos end)
               (return-from %parse-ipv4-slice nil)))))
    out))

(defun %hex-value (ch)
  (cond ((char<= #\0 ch #\9) (- (char-code ch) (char-code #\0)))
        ((char<= #\a ch #\f) (+ 10 (- (char-code ch) (char-code #\a))))
        ((char<= #\A ch #\F) (+ 10 (- (char-code ch) (char-code #\A))))
        (t nil)))

(defun %parse-ipv6 (string)
  "Parse an IPv6 literal string (supporting :: compression and trailing IPv4
dotted-quad) into a 16-byte u8-vector, or return NIL if invalid."
  (let ((len (length string))
        (pos 0)
        (before '())
        (after '())
        (compressed nil))
    (when (< len 2)
      (return-from %parse-ipv6 nil))
    ;; Handle leading "::".
    (when (char= (char string 0) #\:)
      (unless (and (>= len 2) (char= (char string 1) #\:))
        (return-from %parse-ipv6 nil))
      (setq compressed t
            pos 2)
      (when (= pos len)
        (return-from %parse-ipv6 (make-array 16 :element-type '(unsigned-byte 8)
                                                :initial-element 0))))
    (loop
      (when (>= pos len)
        (return))
      ;; Check for an embedded trailing IPv4 literal (e.g., ::ffff:127.0.0.1).
      (let ((dot (position #\. string :start pos)))
        (when (and dot (not (position #\: string :start pos :end dot)))
          (let ((v4 (%parse-ipv4-slice string pos len)))
            (unless v4
              (return-from %parse-ipv6 nil))
            (let ((hi (logior (ash (aref v4 0) 8) (aref v4 1)))
                  (lo (logior (ash (aref v4 2) 8) (aref v4 3))))
              (cond (compressed
                     (push hi after)
                     (push lo after))
                    (t
                     (push hi before)
                     (push lo before))))
            (setq pos len)
            (return))))
      ;; Parse one 1-4 hex-digit group.
      (let ((word 0)
            (digits 0))
        (loop
          (when (>= pos len)
            (return))
          (let ((hex (%hex-value (char string pos))))
            (unless hex
              (return))
            (setq word (+ (* word 16) hex)
                  digits (+ digits 1)
                  pos (+ pos 1))
            (when (> digits 4)
              (return-from %parse-ipv6 nil))))
        (when (= digits 0)
          (return-from %parse-ipv6 nil))
        (cond (compressed (push word after))
              (t (push word before))))
      (when (= pos len)
        (return))
      (unless (char= (char string pos) #\:)
        (return-from %parse-ipv6 nil))
      (setq pos (+ pos 1))
      (when (= pos len)
        ;; Trailing single ":" is invalid.
        (return-from %parse-ipv6 nil))
      (when (char= (char string pos) #\:)
        (when compressed
          (return-from %parse-ipv6 nil))
        (setq compressed t
              pos (+ pos 1))
        (when (= pos len)
          (return))))
    (setq before (nreverse before)
          after (nreverse after))
    (let ((count (+ (length before) (length after))))
      (cond (compressed
             (when (>= count 8)
               (return-from %parse-ipv6 nil)))
            ((/= count 8)
             (return-from %parse-ipv6 nil)))
      (let ((out (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
            (idx 0))
        (dolist (w before)
          (setf (aref out idx) (ldb (byte 8 8) w)
                (aref out (+ idx 1)) (ldb (byte 8 0) w)
                idx (+ idx 2)))
        (setq idx (* 2 (- 8 (length after))))
        (dolist (w after)
          (setf (aref out idx) (ldb (byte 8 8) w)
                (aref out (+ idx 1)) (ldb (byte 8 0) w)
                idx (+ idx 2)))
        out))))

(defun parse-address (string &key (errorp t))
  "Parse the IPv4 or IPv6 address literal STRING into a 4- or 16-byte
(simple-array (unsigned-byte 8) (*)) without performing DNS lookup. If STRING
is not a valid IP literal, signal INVALID-ADDRESS-ERROR when ERRORP is true,
or return NIL."
  (unless (stringp string)
    (cond (errorp (error 'invalid-address-error
                         :detail (format nil "~S is not an address string." string)))
          (t (return-from parse-address nil))))
  (let ((parsed (cond ((find #\: string) (%parse-ipv6 string))
                      (t (%parse-ipv4-slice string 0 (length string))))))
    (cond (parsed parsed)
          (errorp (error 'invalid-address-error
                         :detail (format nil "~S is not a valid IPv4 or IPv6 address." string)))
          (t nil))))

;;;; Formatting

(defun %format-ipv6 (bytes)
  "Format a 16-byte IPv6 address in RFC 5952 canonical compressed lowercase hex."
  (let ((words (make-array 8))
        (best-start -1)
        (best-len 0)
        (cur-start -1)
        (cur-len 0))
    (dotimes (i 8)
      (let ((w (logior (ash (aref bytes (* 2 i)) 8) (aref bytes (+ (* 2 i) 1)))))
        (setf (svref words i) w)
        (cond ((= w 0)
               (when (< cur-start 0)
                 (setq cur-start i
                       cur-len 0))
               (setq cur-len (+ cur-len 1))
               (when (and (>= cur-len 2) (> cur-len best-len))
                 (setq best-start cur-start
                       best-len cur-len)))
              (t (setq cur-start -1
                       cur-len 0)))))
    (with-output-to-string (out)
      (let ((i 0))
        (loop
          (when (>= i 8)
            (return))
          (cond ((= i best-start)
                 (write-string "::" out)
                 (setq i (+ i best-len)))
                (t
                 (when (and (> i 0) (not (= i (+ best-start best-len))))
                   (write-char #\: out))
                 (format out "~(~X~)" (svref words i))
                 (setq i (+ i 1)))))))))

(defun format-address (address)
  "Format ADDRESS, a 4-byte IPv4 or 16-byte IPv6 address, as a canonical string."
  (let ((bytes (coerce-address address)))
    (cond ((= (length bytes) 4)
           (format nil "~D.~D.~D.~D"
                   (aref bytes 0) (aref bytes 1) (aref bytes 2) (aref bytes 3)))
          (t (%format-ipv6 bytes)))))

;;;; DNS resolution

(defun %filter-family (addresses family)
  (cond ((null family) addresses)
        (t (let ((want (cond ((eq family ':ipv6) 16) (t 4))))
             (remove-if-not (lambda (a) (= (length a) want)) addresses)))))

(defun %deduplicate-addresses (vector)
  (let ((result '()))
    (dotimes (i (length vector) (nreverse result))
      (let ((addr (svref vector i)))
        (unless (member addr result :test 'address-equal)
          (push addr result))))))

(defun resolve-host (host &key family)
  "Resolve HOST (a hostname string, IP literal string, or 4-/16-byte octet
vector) to a non-empty list of (simple-array (unsigned-byte 8) (*)) addresses.
FAMILY, if given, restricts results to :IPV4 or :IPV6. Signal a
NAME-RESOLUTION-ERROR (such as HOST-NOT-FOUND-ERROR) if resolution fails."
  (check-family family)
  (cond ((vectorp host)
         (cond ((stringp host)
                (when (find #\% host)
                  (error 'invalid-address-error
                         :detail (format nil "Scoped IPv6 address ~S is not supported." host)))
                (let ((literal (parse-address host :errorp nil)))
                  (cond (literal
                         (let ((filtered (%filter-family (list literal) family)))
                           (unless filtered
                             (error 'host-not-found-error :host host))
                           filtered))
                        (t
                         (let ((raw (%primitive 'os-lookup (ensure-simple-string host))))
                           (cond ((null raw)
                                  (error 'host-not-found-error :host host))
                                 ((and (integerp raw) (< raw 0))
                                  (signal-name-resolution-error host raw))
                                 (t
                                  (let ((filtered (%filter-family (%deduplicate-addresses raw) family)))
                                    (unless filtered
                                      (error 'host-not-found-error :host host))
                                    filtered))))))))
               (t
                (let* ((addr (coerce-address host))
                       (filtered (%filter-family (list addr) family)))
                  (unless filtered
                    (error 'host-not-found-error :host host))
                  filtered))))
        (t (error 'invalid-address-error
                  :detail (format nil "~S is not a host or address." host)))))

(defun resolve-single-address (host &key family)
  "Resolve HOST to a single address vector, or the wildcard for FAMILY if HOST is NIL."
  (cond ((null host) (family-wildcard family))
        (t (first (resolve-host host :family family)))))

(defun reverse-lookup (address)
  "Perform a reverse DNS lookup for ADDRESS (a 4- or 16-byte octet vector or IP
literal string) and return the resolved host name string. Signal a
NAME-RESOLUTION-ERROR if no name is found."
  (let* ((bytes (coerce-address address))
         (result (%primitive 'os-reverse-lookup bytes)))
    (cond ((stringp result) result)
          ((and (integerp result) (< result 0))
           (signal-name-resolution-error bytes result))
          (t (error 'host-not-found-error :host bytes)))))

(defun host-name ()
  "Return the host name of the local machine as a string."
  (machine-instance))
