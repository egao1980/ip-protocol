(in-package #:ip-protocol)

;;; Globally reachable addresses, from IANA's special-purpose registries:
;;; https://www.iana.org/assignments/iana-ipv4-special-registry/
;;; https://www.iana.org/assignments/iana-ipv6-special-registry/
;;; (read 2026-12-27; tests/fixtures/gen-global.py reads them again).

(defun %networks (&rest texts)
  (mapcar #'parse-network texts))

(defparameter *global-special-networks*
  (%networks "192.0.0.9/32" "192.0.0.10/32"
             "2001:1::1/128" "2001:1::2/128" "2001:1::3/128"
             "2001:3::/32" "2001:4:112::/48" "2001:20::/28" "2001:30::/28")
  "Registry blocks that are globally reachable inside one that is not.")

(defparameter *non-global-networks*
  (%networks "0.0.0.0/8" "10.0.0.0/8" "100.64.0.0/10" "127.0.0.0/8" "169.254.0.0/16"
             "172.16.0.0/12" "192.0.0.0/24" "192.0.2.0/24" "192.88.99.0/24"
             "192.168.0.0/16" "198.18.0.0/15" "198.51.100.0/24" "203.0.113.0/24"
             "224.0.0.0/4"              ; multicast
             "240.0.0.0/4"
             ;; inside 2000::/3
             "2001::/23" "2001:db8::/32" "2002::/16" "3fff::/20")
  "Registry blocks that are not globally reachable, or for which IANA says N/A.")

(defparameter *global-unicast-network* (parse-network "2000::/3")
  "The only IPv6 unicast space IANA has assigned from.")

(defparameter *nat64-network* (parse-network "64:ff9b::/96"))

(defun ip-global-p (addr)
  "ADDR is a unicast address of the public Internet, by IANA's special-purpose
registries. Anything else is NIL: private, shared, loopback, link-local,
documentation, benchmarking, multicast, reserved, and what IANA leaves open.

No IPv6 form hides an IPv4 address: mapped (::ffff:a.b.c.d) and NAT64
(64:ff9b::/96) addresses are judged as the IPv4 address they carry; 6to4,
Teredo, IPv4-compatible and local-use NAT64 addresses are never global."
  (check-type addr ip-address)
  (let ((addr (normalize-ip addr)))
    (flet ((in-p (networks)
             (some (lambda (network) (ip-contains-p network addr)) networks)))
      (cond ((ip-contains-p *nat64-network* addr)
             (ip-global-p (make-ip-address (ldb (byte 32 0) (ip-integer addr)))))
            ((and (ipv6-address-p addr)
                  (not (ip-contains-p *global-unicast-network* addr)))
             nil)
            (t (or (in-p *global-special-networks*)
                   (not (in-p *non-global-networks*))))))))
