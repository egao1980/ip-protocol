(in-package #:ip-protocol/tests)

(deftest ipv4-roundtrip
  (let ((a (parse-ip "192.168.1.10")))
    (ok (ipv4-address-p a))
    (ok (= 4 (ip-version a)))
    (ok (string= "192.168.1.10" (ip-string a)))
    (ok (ip-equal a (parse-ip "192.168.1.10")))))

(deftest ipv4-rejects-leading-zero
  (ok (signals (parse-ip "192.168.0.01") 'ip-parse-error)))

(deftest ipv4-predicates
  (ok (ip-loopback-p (parse-ip "127.0.0.1")))
  (ok (ip-unspecified-p (parse-ip "0.0.0.0")))
  (ok (ip-private-p (parse-ip "10.1.2.3")))
  (ok (ip-private-p (parse-ip "192.168.0.1")))
  (ok (ip-private-p (parse-ip "172.16.0.1")))
  (ng (ip-private-p (parse-ip "8.8.8.8")))
  (ok (ip-link-local-p (parse-ip "169.254.1.1")))
  (ok (ip-multicast-p (parse-ip "224.0.0.1"))))

(deftest ipv6-roundtrip
  (let ((a (parse-ip "2001:db8::1")))
    (ok (ipv6-address-p a))
    (ok (= 6 (ip-version a)))
    (ok (ip-equal a (parse-ip "2001:0db8:0000:0000:0000:0000:0000:0001")))))

(deftest ipv6-predicates
  (ok (ip-unspecified-p (parse-ip "::")))
  (ok (ip-loopback-p (parse-ip "::1")))
  (ok (ip-link-local-p (parse-ip "fe80::1")))
  (ok (ip-private-p (parse-ip "fc00::1")))
  (ok (ip-multicast-p (parse-ip "ff02::1"))))

;;; #3: RFC 5952 §4 text: longest run of 2+ zero groups → ::, first on a
;;; tie, one zero group stays 0, lowercase, no leading zeros.
(deftest-parametrize ipv6-rfc5952-string
    ((in out)
     ("::1" "::1")
     ("::" "::")
     ("2001:db8::1" "2001:db8::1")
     ("fd00::7" "fd00::7")
     ("2001:0DB8:0000:0000:0000:0000:0000:0001" "2001:db8::1")
     ("2001:db8:0:1:1:1:1:1" "2001:db8:0:1:1:1:1:1")
     ("2001:db8:0:0:1:0:0:1" "2001:db8::1:0:0:1")
     ("2001:0:0:1:0:0:0:1" "2001:0:0:1::1")
     ("1::" "1::")
     ("1:0:0:0:0:0:0:0" "1::")
     ("0:0:0:0:0:0:0:1" "::1")
     ("fe80::1:2:3:4:5:6" "fe80:0:1:2:3:4:5:6")
     ("1:2:3:4:5:6:7:0" "1:2:3:4:5:6:7:0"))
  (ok (string= out (ip-string (parse-ip in)))))

;;; #2, #5: only ASCII digits (digit-char-p takes any Unicode Nd).
(deftest-parametrize non-ascii-digits-refused
    ((text)
     ((format nil "~C~C7.0.0.1" (code-char #x661) (code-char #x662)))
     ((format nil "1~C7.0.0.1" (code-char #x9e8)))
     ((format nil "~C~C~C.168.1.1" (code-char #xff11) (code-char #xff19) (code-char #xff12)))
     ((format nil "~C92.168.1.1" (code-char #x1d7cf)))
     ((format nil "1:2:3:4:5:6:7:~C" (code-char #x9ea)))
     ("1:2:3:4:5:6:7:8 ")
     ("1.2.3.4 ")
     ("+1.2.3.4"))
  (ok (signals (parse-ip text) 'ip-parse-error)))

;;; #2, #5: RFC 4291 2.2 form 3, an IPv4 tail on IPv6 text.
(deftest-parametrize ipv6-ipv4-tail
    ((text hex)
     ("::ffff:192.168.0.1" "::ffff:c0a8:1")
     ("1::d6:192.168.0.1" "1::d6:c0a8:1")
     ("1:2::192.168.0.1" "1:2::c0a8:1")
     ("1000:1000:1000:1000:1000:1000:255.255.255.255" "1000:1000:1000:1000:1000:1000:ffff:ffff")
     ("::1:2:3:4:5:1.2.3.4" "0:1:2:3:4:5:102:304")
     ("::1.2.3.4" "::102:304"))
  (ok (ip-equal (parse-ip text) (parse-ip hex))))

(deftest-parametrize ipv6-bad-ipv4-tail
    ((text)
     ("1.2.3.4::")
     ("1.2.3.4::1")
     ("::ffff:1.2.3")
     ("::ffff:256.1.1.1")
     ("::ffff:01.2.3.4")
     ("1:2:3:4:5:6:7:1.2.3.4")
     ("1:2:3:4:5:6:7::1.2.3.4"))
  (ok (signals (parse-ip text) 'ip-parse-error)))

(deftest ipv4-mapped-unmaps
  (let ((m (parse-ip "::ffff:203.0.113.7")))
    (ok (ip-equal (parse-ip "203.0.113.7") (ipv4-mapped m)))
    (ok (ip-equal (parse-ip "203.0.113.7") (normalize-ip m)))
    (ng (ipv4-mapped (parse-ip "::1")))
    (ng (ipv4-mapped (parse-ip "1.2.3.4")))
    (ok (ip-equal (parse-ip "::1") (normalize-ip (parse-ip "::1"))))))
