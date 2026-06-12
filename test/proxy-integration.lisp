;;;; Live-socket smoke test for HAProxy PROXY protocol v1 support: stunnel
;;;; (protocol = proxy) forwards the real client IP, which must replace the
;;;; loopback peer address for cloaks, Z-lines and rate limiting, and must be
;;;; REQUIRED from listed sources so it can never be spoofed by omission.
;;;; Run standalone:
;;;;   sbcl --non-interactive --load test/proxy-integration.lisp
(require :asdf)
(asdf:load-asd (merge-pathnames "../sbcl-ircd.asd" *load-pathname*))
(asdf:load-system :sbcl-ircd)
(in-package :sbcl-ircd)
(load (merge-pathnames "smoke-common.lisp" *load-pathname*))

(setf *enable-logging* nil
      *oper-credentials* '(("god" . "secret"))
      *proxy-protocol-sources* '("127.0.0.1")
      *smoke-port* 6695)

(defun proxy-connect (fake-ip)
  "Connect and immediately present a PROXY v1 header claiming FAKE-IP."
  (let ((s (smoke-connect)))
    (smoke-send s (format nil "PROXY TCP4 ~A 127.0.0.1 40000 6697" fake-ip))
    s))

(defun whois-host (stream target)
  "The host field of the 311 reply for TARGET, as seen on STREAM."
  (smoke-send stream (format nil "WHOIS ~A" target))
  (let ((l (smoke-numeric-line (smoke-drain stream) "311")))
    (and l (nth 3 (third (parse-irc-message l))))))

(with-smoke-checks (fails)
    (start-server :port *smoke-port* :host "127.0.0.1")
    (sleep 0.3)
    (let ((a (proxy-connect "203.0.113.7"))
          (b (proxy-connect "198.51.100.9")))
      (smoke-register a "alice")
      (smoke-register b "bob")
      (check "proxied client registers normally" (and (find-client "alice") t))
      (let ((ha (whois-host a "alice"))
            (hb (whois-host b "bob")))
        (check "forwarded IP is adopted (host is per-user, not the proxy's)"
               (and ha hb (not (string= ha hb))))
        (check "forwarded IP itself is cloaked, not shown"
               (and ha (not (search "203.0.113.7" ha))))
        (check "real client-host is the forwarded IP (Z-line identity)"
               (let ((c (find-client "alice")))
                 (and c (string= (client-host c) "203.0.113.7")))))

      ;; A connection from a listed source WITHOUT the header is dropped:
      ;; its first line is consumed as a (failed) header, never as IRC.
      (let ((n (smoke-connect)))
        (smoke-send n "NICK mallory") (smoke-send n "USER mallory 0 * :m")
        (check "missing PROXY header drops the connection"
               (not (smoke-has-numeric (smoke-drain n 400) "001")))
        (ignore-errors (close n)))

      ;; Malformed headers are rejected too.
      (let ((m (smoke-connect)))
        (smoke-send m "PROXY TCP4 999.999.1.1 127.0.0.1 1 2")
        (smoke-send m "NICK mallory2") (smoke-send m "USER mallory2 0 * :m")
        (check "malformed PROXY header drops the connection"
               (not (smoke-has-numeric (smoke-drain m 400) "001")))
        (ignore-errors (close m)))

      ;; PROXY UNKNOWN keeps the socket peer address and proceeds.
      (let ((u (smoke-connect)))
        (smoke-send u "PROXY UNKNOWN")
        (smoke-register u "uka")
        (check "PROXY UNKNOWN still registers (peer address kept)"
               (and (find-client "uka") t))
        (ignore-errors (close u)))

      ;; Z-lines fire on the FORWARDED address: both for connected clients
      ;; and - via the post-header re-check - for new proxied connections
      ;; (the accept-time check only ever sees the proxy's loopback).
      (let ((op (proxy-connect "192.0.2.50")))
        (smoke-register op "oper")
        (smoke-send op "OPER god secret") (smoke-drain op)
        (smoke-send op "ZLINE 203.0.113.* :begone") (smoke-drain op)
        (sleep 0.3)
        (check "ZLINE disconnects the proxied client by forwarded IP"
               (null (find-client "alice")))
        (let ((z (proxy-connect "203.0.113.99")))
          (smoke-send z "NICK zed") (smoke-send z "USER zed 0 * :z")
          (check "ZLINE refuses a new proxied connection by forwarded IP"
                 (not (smoke-has-numeric (smoke-drain z 400) "001")))
          (ignore-errors (close z)))
        (ignore-errors (close op)))
      (ignore-errors (close a)) (ignore-errors (close b)))
    (stop-server)
    (sleep 0.2)
    (smoke-finish fails "PROXY"))
