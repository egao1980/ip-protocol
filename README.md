# ip-protocol

IPv4 / IPv6 addresses and CIDR networks for [cl-stack](https://github.com/egao1980/cl-stack). Pure Lisp.

```lisp
(asdf:load-system "ip-protocol")

(let ((net (stack-ip:parse-network "192.168.0.0/24"))
      (addr (stack-ip:parse-ip "192.168.0.10")))
  (stack-ip:ip-contains-p net addr)
  (stack-ip:ip-private-p addr))
```

`ip-string` writes IPv6 in RFC 5952 short form: `::1`, `2001:db8::1`, `fe80:0:1:2:3:4:5:6` (a single zero group stays).

IPv6 text may end in an IPv4 tail (`::ffff:192.0.2.1`, RFC 4291 2.2). `ipv4-mapped` / `normalize-ip` unmap `::ffff:a.b.c.d`, and an IPv4 network contains the mapped form of its addresses, so an IPv4 trusted-proxy list matches a dual-stack peer. Only ASCII digits parse.

`ip-loopback-p`, `ip-private-p`, `ip-link-local-p`, `ip-unspecified-p` and `ip-multicast-p` judge a mapped address as its IPv4 address: `::ffff:127.0.0.1` is loopback (as in Python `ipaddress` and Java `InetAddress`). IPv4-compatible `::a.b.c.d`, NAT64 `64:ff9b::/96` and 6to4 `2002::/16` are not unwrapped.

## Global addresses

`ip-global-p` is one check for "a unicast address of the public Internet", from IANA's [IPv4](https://www.iana.org/assignments/iana-ipv4-special-registry/) and [IPv6](https://www.iana.org/assignments/iana-ipv6-special-registry/) special-purpose registries. Use it for request forgery (SSRF) checks instead of a list of your own:

```lisp
(stack-ip:ip-global-p (stack-ip:parse-ip "8.8.8.8"))                 ; → T
(stack-ip:ip-global-p (stack-ip:parse-ip "::ffff:169.254.169.254"))  ; → NIL
(stack-ip:ip-global-p (stack-ip:parse-ip "64:ff9b::10.0.0.1"))       ; → NIL
```

No IPv6 form hides an IPv4 address:

| Form | Answer |
|------|--------|
| mapped `::ffff:a.b.c.d` | that of the IPv4 address |
| NAT64 `64:ff9b::/96` | that of the IPv4 address |
| 6to4 `2002::/16`, Teredo `2001::/32`, IPv4-compatible `::/96`, local-use NAT64 `64:ff9b:1::/48` | always NIL |

What IANA marks N/A is NIL too. Differences from Python 3.14 `ipaddress.is_global` (`tests/fixtures/global.sexp`, 627 addresses):

| Address | here | Python | Why |
|---------|------|--------|-----|
| `64:ff9b::/96` around a special IPv4 address | NIL | True | a NAT64 gateway would deliver to it |
| `::/96`, `fec0::/10`, `5f00::/16`, `4000::/3`, … | NIL | True | outside `2000::/3`, the only space IANA assigns global unicast from |
| multicast `224.0.0.0/4`, `ff00::/8` | NIL | True | not unicast |
| `192.88.99.0/24` | NIL | True | deprecated 6to4 relays, N/A in the registry |
| `2001:1::3` | T | False | anycast address registered in 2024 |

What it cannot see: a NAT64 prefix of a network's own, or ISATAP, inside a normal global prefix. And check the address you connect to, not only the one a name resolved to earlier.

## Build an address

From its value or its wire octets (network order):

```lisp
(stack-ip:make-ip-address #xC0000201)              ; 192.0.2.1
(stack-ip:make-ip-address 1 :version 6)            ; ::1
(stack-ip:ip-from-octets #(192 0 2 1))             ; 4 octets IPv4, 16 IPv6
(stack-ip:ip-octets (stack-ip:parse-ip "::1"))     ; → 16 octets
```

Out of range or a wrong length signals `ip-error`.

## Changes

- 0.4.0: `ip-global-p` (#9).
- 0.3.0: `make-ip-address`, `ip-from-octets`, `ip-octets` (#10).
- 0.2.1: the predicates unmap IPv4-mapped addresses first (#7).

- 0.2.0: IPv4 tail in IPv6 text; `ipv4-mapped`, `normalize-ip`; IPv4 networks contain mapped addresses; ASCII digits only in addresses and prefixes (#2, #5).
- 0.1.1: `ip-string` IPv6 in RFC 5952 §4 form (#3).

## License

MIT — see [LICENSE](LICENSE).
