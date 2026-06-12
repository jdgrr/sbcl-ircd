# sbcl-ircd

Small IRC daemon written in Common Lisp. It uses one reader thread per connection and a shared writer pool for lock-free async output. The target is about 1000 concurrent clients, not C10k.

## Features

- Core IRC: `NICK`, `USER`, `CAP`, `PING`, `PONG`, `JOIN`, `PART`, `PRIVMSG`, `KICK`, `INVITE`, `MODE`, `TOPIC`, `NAMES`, `WHO`, `WHOIS`, `AWAY`, `QUIT`.
- Operator services: `OPER`, `KILL`, `ZLINE`, `GAG`, `SAJOIN`, `SAPART`, `SAMODE`, `SANICK`, `CHGHOST`.
- Channel modes: `+b`, `+e`, `+I`, `+i`, `+m`, `+n`, `+o`, `+t`, `+v`; channels default to `+nt`.
- User modes: `+o` oper, `+x` cloaked host, `+g` caller-id; clients are auto-cloaked on connect.
- Abuse controls: per-IP connection rate limit, per-client message fakelag (a flooder is throttled, not disconnected), server-side liveness PING with ping-timeout, slow-consumer write deadline, Z-lines, cloak-aware bans.
- HAProxy PROXY protocol v1: real client IPs behind stunnel (or any TLS terminator) drive cloaks, Z-lines, and rate limits.
- Runtime: synchronized hash registries, copy-on-write channel member vectors, cached logging stream, cached coarse clock.

## Requirements

- SBCL with `sb-bsd-sockets`, `sb-concurrency`, and `sb-md5`.
- Optional TLS wrapper: `stunnel` plus `openssl` for `secure-run.sh`.

## Build And Test

```sh
sbcl --non-interactive --eval '(require :asdf)' \
  --eval '(asdf:load-asd "sbcl-ircd.asd")' \
  --eval '(asdf:load-system :sbcl-ircd :force t)'

sbcl --non-interactive --eval '(require :asdf)' \
  --eval '(asdf:load-asd "sbcl-ircd.asd")' \
  --eval '(asdf:test-system :sbcl-ircd)'

sbcl --non-interactive --load test/integration.lisp        # core protocol
sbcl --non-interactive --load test/usermode-integration.lisp  # +x cloak, +g caller-id
sbcl --non-interactive --load test/oper-integration.lisp   # operator services
sbcl --non-interactive --load test/proxy-integration.lisp  # PROXY protocol (stunnel real IPs)
```

## Run

```sh
# Plain IRC. Args are optional: PORT HOST.
sbcl --script run.lisp 6667 0.0.0.0

# Standalone executable.
./build.lisp
./sbcl-ircd 6667 0.0.0.0

# TLS via stunnel: public 6697 -> loopback 6667.
./secure-run.sh
```

From Lisp:

```lisp
(asdf:load-system :sbcl-ircd)
(sbcl-ircd:start-server :port 6667 :host "127.0.0.1")
(sbcl-ircd:stop-server)
```

## Configuration

Set these before `start-server`:

- Identity: `*server-name*`, `*server-version*`, `*creation-date*`, `*motd*`.
- Limits: `*max-connections*`, `*max-message-length*`, `*max-nick-length*`, `*max-channel-length*`, `*max-channels-per-client*`.
- Abuse controls: `*connection-timeout*`, `*ping-interval*`, `*write-deadline*`, `*message-rate-limit*`, `*connection-rate-limit*`.
- Performance: `*gc-nursery-bytes*` (GC nursery size; bigger trades memory for fewer GC pauses, `nil` keeps SBCL's default).
- Logging: `*enable-logging*`, `*log-file*`.
- Operators: `*oper-credentials*`, an alist of `(name . password)`.
- Proxying: `*proxy-protocol-sources*`, peer IPs that must send a PROXY v1 header (your TLS terminator).

## Layout

- `src/package.lisp`: package and public exports.
- `src/state.lisp`: classes, global registries, locks, validation, ban matching, logging.
- `src/cloak.lisp`: host-cloak subsystem (per-server secret, structure-preserving IPv4 cloak).
- `src/protocol.lisp`: IRC parse/format and numeric-reply table.
- `src/commands.lisp`: command handlers and dispatch.
- `src/server.lisp`: sockets, listener, writer pool, lifecycle.
- `src/main.lisp`: CLI entry point and signal handling.
- `test/`: unit tests plus live socket smoke tests.

## TLS

`secure-run.sh` generates `cert.pem`/`key.pem` if missing, starts sbcl-ircd on `127.0.0.1:6667` with `*proxy-protocol-sources*` set to `("127.0.0.1")`, then starts stunnel on `0.0.0.0:6697` using `stunnel.conf`.

`stunnel.conf` sets `protocol = proxy`, so stunnel prefixes each forwarded connection with a HAProxy PROXY protocol v1 header carrying the real client IP. The ircd requires that header from every listed source (missing or malformed means the connection is dropped, so it cannot be spoofed by omission) and uses the forwarded IP for cloaks, Z-lines, and per-IP rate limits. Note that with this enabled, direct plaintext connections from a listed address (e.g. local loopback clients) must speak PROXY too; for local testing leave `*proxy-protocol-sources*` unset.

## License

MIT
