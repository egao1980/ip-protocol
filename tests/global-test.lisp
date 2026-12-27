(in-package #:ip-protocol/tests)

;;; IP-GLOBAL-P (#9) against tests/fixtures/global.sexp: the edges of every
;;; block of IANA's special-purpose registries, and those IPv4 addresses again
;;; as mapped, NAT64, IPv4-compatible and 6to4 IPv6 addresses.

(defun %global-rows ()
  (with-open-file (in (asdf:system-relative-pathname "ip-protocol" "tests/fixtures/global.sexp"))
    (let ((*read-eval* nil)
          (*package* (find-package '#:ip-protocol/tests)))
      (loop for row = (read in nil) while row collect row))))

(defun %global-text-p (text)
  (ip-global-p (parse-ip text)))

(defun %in-any-p (text networks)
  (some (lambda (network) (ip-contains-p (parse-network network) (parse-ip text))) networks))

(defun %embedded-in (text)
  "The IPv4 address in the last 32 bits of TEXT."
  (make-ip-address (ldb (byte 32 0) (ip-integer (parse-ip text)))))

(deftest ip-global-p-follows-iana
  (let ((rows (%global-rows)))
    (ok (< 500 (length rows)))
    (ok (null (loop for (text nil iana) in rows
                    when (and (%global-text-p text) (not (member iana '(t :none)))
                              (not (ipv4-mapped (parse-ip text))))
                      collect text))
        "no address of a block that is not globally reachable, or N/A, is global")
    (ok (null (loop for (text nil iana) in rows
                    unless (or (not (eq iana t)) (%global-text-p text)
                               (%in-any-p text '("64:ff9b::/96")))
                      collect text))
        "every address of a globally reachable block is, NAT64 aside")))

(deftest ip-global-p-against-python
  ;; Python 3.14 is the reference; these are all the differences.
  (let ((rows (%global-rows)))
    (ok (equal '("2001:1::3")
               (loop for (text python) in rows
                     when (and (%global-text-p text) (not python)) collect text))
        "global here only: an anycast address IANA added in 2024")
    (ok (null (loop for (text python) in rows
                    unless (or (%global-text-p text) (not python)
                               ;; relay anycast, N/A in the registry; multicast
                               (%in-any-p text '("192.88.99.0/24" "224.0.0.0/4"))
                               ;; NAT64 around an address that is not global
                               (and (%in-any-p text '("64:ff9b::/96"))
                                    (not (ip-global-p (%embedded-in text))))
                               ;; IPv6 outside 2000::/3, the only global unicast space
                               (and (ipv6-address-p (normalize-ip (parse-ip text)))
                                    (not (%in-any-p text '("2000::/3" "64:ff9b::/96")))))
                      collect text))
        "refused here only: for a reason listed")))

(deftest no-ipv6-form-hides-an-ipv4-address
  (dolist (inner '("127.0.0.1" "10.0.0.1" "172.16.0.1" "192.168.1.1" "169.254.169.254"
                   "0.0.0.0" "100.64.0.1" "192.0.0.1" "198.18.0.1" "224.0.0.1" "255.255.255.255"))
    (let ((v (ip-integer (parse-ip inner))))
      (ng (%global-text-p inner) inner)
      (loop for (form base shift) in `(("mapped" ,(ash #xffff 32) 0)
                                       ("NAT64" ,(ash #x64ff9b 96) 0)
                                       ("local NAT64" ,(ash #x64ff9b0001 80) 0)
                                       ("compatible" 0 0)
                                       ("translated" ,(ash #xffff 48) 0)
                                       ("6to4" ,(ash #x2002 112) 80)
                                       ("Teredo" ,(ash #x20010000 96) 0))
            for address = (make-ip-address (logior base (ash v shift)) :version 6)
            do (ng (ip-global-p address)
                   (format nil "~A ~A: ~A" form inner (ip-string address)))))))

(deftest-parametrize ip-global-p-examples
    ((text global)
     :rows '(("8.8.8.8" t) ("2606:4700:4700::1111" t)
             ("::ffff:8.8.8.8" t) ("64:ff9b::8.8.8.8" t)
             ;; 6to4 and IPv4-compatible: refused whatever they carry
             ("2002:808:808::1" nil) ("::8.8.8.8" nil)
             ;; more specific blocks of 192.0.0.0/24 and 2001::/23
             ("192.0.0.9" t) ("192.0.0.8" nil) ("192.0.0.11" nil)
             ("2001:20::1" t) ("2001:10::1" nil) ("2001:2::1" nil)
             ("fd00:ec2::254" nil) ("fec0::1" nil) ("ff0e::1" nil) ("4000::1" nil)
             ("5f00::1" nil)))
  (ok (eq global (%global-text-p text))))

(deftest ip-global-p-takes-an-address
  (ok (signals (ip-global-p "8.8.8.8") 'type-error))
  (ok (signals (ip-global-p nil) 'type-error)))
