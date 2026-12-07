# ip-protocol

IPv4 / IPv6 addresses and CIDR networks for [cl-stack](https://github.com/egao1980/cl-stack). Pure Lisp. No IPv4-mapped IPv6 in 0.1.0.

```lisp
(asdf:load-system "ip-protocol")

(let ((net (stack-ip:parse-network "192.168.0.0/24"))
      (addr (stack-ip:parse-ip "192.168.0.10")))
  (stack-ip:ip-contains-p net addr)
  (stack-ip:ip-private-p addr))
```

`ip-string` writes IPv6 in RFC 5952 short form: `::1`, `2001:db8::1`, `fe80:0:1:2:3:4:5:6` (a single zero group stays).

## Changes

- 0.1.1: `ip-string` IPv6 in RFC 5952 §4 form (#3).

## License

MIT — see [LICENSE](LICENSE).
