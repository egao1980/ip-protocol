(in-package #:ip-protocol)

(defclass ip-address ()
  ((value :initarg :value :reader ip-integer)))

(defun ip-address-p (object)
  (typep object 'ip-address))

(defclass ipv4-address (ip-address) ())
(defclass ipv6-address (ip-address) ())

(defun ipv4-address-p (object)
  (typep object 'ipv4-address))

(defun ipv6-address-p (object)
  (typep object 'ipv6-address))

(defun ip-version (addr)
  (etypecase addr
    (ipv4-address 4)
    (ipv6-address 6)))

(defun ip-equal (a b)
  (and (ip-address-p a) (ip-address-p b)
       (eq (class-of a) (class-of b))
       (= (ip-integer a) (ip-integer b))))

(defun make-ip-address (integer &key (version 4))
  "The IPv4 (VERSION 4) or IPv6 (VERSION 6) address whose value is INTEGER.
An INTEGER out of range for VERSION, or another VERSION, signals IP-ERROR."
  (let ((bits (case version (4 32) (6 128)
                (t (error 'ip-error :message (format nil "no IP version ~S" version))))))
    (unless (typep integer `(unsigned-byte ,bits))
      (error 'ip-error :message (format nil "~S is not a ~D-bit IPv~D address" integer bits version)))
    (make-instance (if (= version 4) 'ipv4-address 'ipv6-address) :value integer)))

(defun ip-from-octets (octets)
  "The address in OCTETS, network order: 4 octets IPv4, 16 IPv6. Another
length, or an element that is not an octet, signals IP-ERROR."
  (let ((n (length octets)))
    (unless (and (member n '(4 16)) (every (lambda (o) (typep o '(unsigned-byte 8))) octets))
      (error 'ip-error :message (format nil "not 4 or 16 octets: ~S" octets)))
    (make-ip-address (reduce (lambda (v o) (logior (ash v 8) o)) octets :initial-value 0)
                     :version (if (= n 4) 4 6))))

(defun ip-octets (addr)
  "ADDR in network order: a fresh (UNSIGNED-BYTE 8) vector of 4 (IPv4) or 16
(IPv6) octets."
  (let* ((n (if (ipv4-address-p addr) 4 16))
         (v (ip-integer addr))
         (octets (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n octets)
      (setf (aref octets i) (ldb (byte 8 (* 8 (- n i 1))) v)))))

(defun %ascii-digit-p (c &optional (radix 10))
  "C is an ASCII digit in RADIX (10 or 16). DIGIT-CHAR-P alone takes any
Unicode Nd digit (Arabic-Indic, fullwidth, ...)."
  (or (char<= #\0 c #\9)
      (and (= radix 16) (find c "abcdefABCDEF") t)))

(defun %ascii-digits-p (s &optional (radix 10))
  (and (plusp (length s))
       (every (lambda (c) (%ascii-digit-p c radix)) s)))

(defun %parse-octet (s)
  (when (and (%ascii-digits-p s)
             (<= (length s) 3)
             (or (= (length s) 1) (char/= (char s 0) #\0)))
    (let ((n (parse-integer s)))
      (when (<= 0 n 255) n))))

(defun parse-ipv4 (string)
  (let ((parts (loop for start = 0 then (1+ pos)
                     for pos = (position #\. string :start start)
                     collect (subseq string start (or pos (length string)))
                     while pos)))
    (unless (= 4 (length parts))
      (error 'ip-parse-error :message (format nil "not IPv4: ~S" string)))
    (let ((octets (mapcar #'%parse-octet parts)))
      (unless (and (= 4 (length octets)) (every #'identity octets))
        (error 'ip-parse-error :message (format nil "not IPv4: ~S" string)))
      (make-instance 'ipv4-address
                     :value (logior (ash (first octets) 24)
                                    (ash (second octets) 16)
                                    (ash (third octets) 8)
                                    (fourth octets))))))

(defun %parse-hextet (s)
  (when (and (<= 1 (length s) 4) (%ascii-digits-p s 16))
    (parse-integer s :radix 16)))

(defun %split-colons (s)
  (if (zerop (length s))
      nil
      (loop for start = 0 then (1+ pos)
            for pos = (position #\: s :start start)
            collect (subseq s start (or pos (length s)))
            while pos)))

(defun %ipv4-tail-groups (part)
  "Two 16-bit groups for an embedded IPv4 tail (RFC 4291 2.2 form 3), or NIL."
  (let ((v4 (ignore-errors (parse-ipv4 part))))
    (when v4
      (let ((v (ip-integer v4)))
        (list (ldb (byte 16 16) v) (ldb (byte 16 0) v))))))

(defun parse-ipv6 (string)
  "Parse IPv6 text, with an optional dotted IPv4 tail (::ffff:192.0.2.1)."
  (flet ((fail () (error 'ip-parse-error :message (format nil "not IPv6: ~S" string))))
    (let* ((dbl (search "::" string))
           (left-parts (%split-colons (if dbl (subseq string 0 dbl) string)))
           (right-parts (when dbl (%split-colons (subseq string (+ dbl 2)))))
           ;; The tail is the last part of the whole text: none after a final ::.
           (tail (car (last (if dbl right-parts left-parts))))
           (tail-groups nil))
      ;; An IPv4 tail is only allowed as the last part.
      (when (and tail (find #\. tail))
        (setf tail-groups (or (%ipv4-tail-groups tail) (fail)))
        (if dbl
            (setf right-parts (butlast right-parts))
            (setf left-parts (butlast left-parts))))
      (let* ((left (mapcar #'%parse-hextet left-parts))
             (right (append (mapcar #'%parse-hextet right-parts) tail-groups))
             (n (+ (length left) (length right))))
        (when (if dbl (> n 7) (/= n 8))
          (fail))
        (let ((groups (append left
                              (make-list (if dbl (- 8 n) 0) :initial-element 0)
                              right)))
          (unless (every #'identity groups)
            (fail))
          (make-instance 'ipv6-address
                         :value (loop for g in groups
                                      for acc = g then (logior (ash acc 16) g)
                                      finally (return acc))))))))

(defun parse-ip (string)
  (unless (stringp string)
    (error 'ip-parse-error :message "parse-ip expects a string"))
  (if (find #\: string)
      (parse-ipv6 string)
      (parse-ipv4 string)))

(defun ipv4-mapped (addr)
  "The IPv4 address inside an IPv4-mapped IPv6 ADDR (::ffff:a.b.c.d), or NIL."
  (when (and (ipv6-address-p addr)
             (= (ash (ip-integer addr) -32) #xffff))
    (make-instance 'ipv4-address :value (ldb (byte 32 0) (ip-integer addr)))))

(defun normalize-ip (addr)
  "ADDR with an IPv4-mapped IPv6 address turned into its IPv4 address."
  (or (ipv4-mapped addr) addr))

(defun ip-string (addr)
  (etypecase addr
    (ipv4-address
     (let ((v (ip-integer addr)))
       (format nil "~D.~D.~D.~D"
               (ldb (byte 8 24) v) (ldb (byte 8 16) v)
               (ldb (byte 8 8) v) (ldb (byte 8 0) v))))
    (ipv6-address
     (%ipv6-text (let ((v (ip-integer addr)))
                   (loop for i from 7 downto 0
                         collect (ldb (byte 16 (* i 16)) v)))))))

(defun %longest-zero-run (groups)
  "Start and length of the first longest run of 2+ zero GROUPS, or NIL."
  (let ((best-start nil) (best-len 1) (start nil))
    (loop for i from 0 to (length groups)
          for g = (nth i groups)
          do (cond ((eql g 0) (unless start (setf start i)))
                   (start
                    (when (> (- i start) best-len)
                      (setf best-start start best-len (- i start)))
                    (setf start nil))))
    (and best-start (values best-start best-len))))

(defun %ipv6-text (groups)
  "RFC 5952 §4: the longest run of 2+ zero groups as ::, the first one on a
tie; lowercase hex, no leading zeros."
  (flet ((hex (gs) (format nil "~{~(~X~)~^:~}" gs)))
    (multiple-value-bind (start len) (%longest-zero-run groups)
      (if start
          (concatenate 'string
                       (hex (subseq groups 0 start))
                       "::"
                       (hex (subseq groups (+ start len))))
          (hex groups)))))

(defun %in-cidr-p (value prefix-addr prefix-len bits)
  (let ((mask (if (zerop prefix-len)
                  0
                  (ash (1- (ash 1 prefix-len)) (- bits prefix-len)))))
    (= (logand value mask) (logand prefix-addr mask))))

(defun ip-unspecified-p (addr)
  "0.0.0.0 or ::. An IPv4-mapped ADDR is judged as its IPv4 address."
  (zerop (ip-integer (normalize-ip addr))))

(defun ip-loopback-p (addr)
  "127.0.0.0/8 or ::1. An IPv4-mapped ADDR is judged as its IPv4 address."
  (let ((addr (normalize-ip addr)))
    (etypecase addr
      (ipv4-address (%in-cidr-p (ip-integer addr) (ash 127 24) 8 32))
      (ipv6-address (= (ip-integer addr) 1)))))

(defun ip-multicast-p (addr)
  "224.0.0.0/4 or ff00::/8. An IPv4-mapped ADDR is judged as its IPv4 address."
  (let ((addr (normalize-ip addr)))
    (etypecase addr
      (ipv4-address (%in-cidr-p (ip-integer addr) (ash 224 24) 4 32))
      (ipv6-address (%in-cidr-p (ip-integer addr) (ash #xff 120) 8 128)))))

(defun ip-link-local-p (addr)
  "169.254.0.0/16 or fe80::/10. An IPv4-mapped ADDR is judged as its IPv4
address."
  (let ((addr (normalize-ip addr)))
    (etypecase addr
      (ipv4-address (%in-cidr-p (ip-integer addr) (logior (ash 169 24) (ash 254 16)) 16 32))
      (ipv6-address (%in-cidr-p (ip-integer addr) (ash #xfe80 112) 10 128)))))

(defun ip-private-p (addr)
  "RFC 1918 (10/8, 172.16/12, 192.168/16) or unique local fc00::/7. An
IPv4-mapped ADDR is judged as its IPv4 address."
  (let ((addr (normalize-ip addr)))
    (etypecase addr
      (ipv4-address
       (let ((v (ip-integer addr)))
         (or (%in-cidr-p v (ash 10 24) 8 32)
             (%in-cidr-p v (logior (ash 172 24) (ash 16 16)) 12 32)
             (%in-cidr-p v (logior (ash 192 24) (ash 168 16)) 16 32))))
      (ipv6-address
       (%in-cidr-p (ip-integer addr) (ash #xfc 120) 7 128)))))
