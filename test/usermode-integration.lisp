;;;; Live-socket smoke test for user modes and host privacy - features every
;;;; client gets, none of which require operator status:
;;;;   +x  host cloak (auto-on at connect), and cloak-aware channel bans,
;;;;   +g  caller-id + ACCEPT.
;;;; (An operator appears only to prove the +g *operator bypass* rule, which is
;;;; part of the +g feature, not an operator service.)  Run standalone:
;;;;   sbcl --non-interactive --load test/usermode-integration.lisp
(require :asdf)
(asdf:load-asd (merge-pathnames "../sbcl-ircd.asd" *load-pathname*))
(asdf:load-system :sbcl-ircd)
(in-package :sbcl-ircd)
(load (merge-pathnames "smoke-common.lisp" *load-pathname*))

(setf *enable-logging* nil
      *oper-credentials* '(("god" . "secret"))
      *message-rate-limit* 1000
      *smoke-port* 6696)

(with-smoke-checks (fails)
    (start-server :port *smoke-port* :host "127.0.0.1")
    (sleep 0.3)
    (let ((al (smoke-connect)) (bo (smoke-connect)) (op (smoke-connect)))
      (smoke-register al "alice")
      (let ((rb (smoke-register bo "bob")))
        (check "registration announces the +x cloak umode via MODE"
               (some (lambda (l) (and (search "MODE" l) (search "+x" l))) rb)))
      (smoke-register op "oper")
      (smoke-send op "OPER god secret") (smoke-drain op)

      ;; --- +x: auto-cloak on connect.  Even a regular user is masked, and the
      ;;     real loopback IP never appears in the host field. ---
      (smoke-send al "WHOIS bob")
      (let ((line (smoke-numeric-line (smoke-drain al) "311")))
        (check "regular user is auto-cloaked in WHOIS (.ip cloak)"
               (and line (search ".ip" line)))
        (check "real IP 127.0.0.1 is never leaked"
               (and line (not (search "127.0.0.1" line)))))

      ;; --- +x: a chanop bans the cloaked host it actually sees, and the rejoin
      ;;     is blocked (474) - range bans survive cloaking. ---
      (smoke-send al "JOIN #bantest") (smoke-drain al)              ; alice joins first -> chanop
      (smoke-send bo "JOIN #bantest")
      (let* ((jline (find-if (lambda (l) (search "JOIN" l)) (smoke-drain al)))
             (prefix (and jline (first (parse-irc-message jline))))
             (host (and prefix (find #\@ prefix)
                        (subseq prefix (1+ (position #\@ prefix))))))
        (check "alice sees bob's cloaked JOIN prefix"
               (and host (search ".ip" host) (not (search "127.0.0.1" host))))
        (smoke-send al (format nil "MODE #bantest +b *!*@~A" host)) (smoke-drain al) (smoke-drain bo)
        (smoke-send bo "PART #bantest") (smoke-drain bo) (smoke-drain al)
        (smoke-send bo "JOIN #bantest")
        (check "ban on the cloaked host blocks rejoin (474)"
               (smoke-numeric-line (smoke-drain bo) "474")))

      ;; --- +g caller-id + ACCEPT ---
      (smoke-send al "MODE alice +g") (smoke-drain al)
      (smoke-send bo "PRIVMSG alice :BLOCKEDMSG")
      (check "sender of +g target gets 716" (smoke-numeric-line (smoke-drain bo) "716"))
      (let ((r (smoke-drain al)))
        (check "+g target gets 718 notify" (smoke-numeric-line r "718"))
        (check "+g blocks the actual message" (not (smoke-has r "BLOCKEDMSG"))))
      (smoke-send op "PRIVMSG alice :OPERBYPASS")
      (check "operator bypasses +g" (smoke-has (smoke-drain al) "OPERBYPASS"))
      (smoke-send al "ACCEPT bob") (smoke-drain al)
      (smoke-send bo "PRIVMSG alice :ALLOWEDMSG")
      (check "ACCEPTed sender reaches +g target" (smoke-has (smoke-drain al) "ALLOWEDMSG"))

      (ignore-errors (close al)) (ignore-errors (close bo)) (ignore-errors (close op)))
    (stop-server)
    (sleep 0.2)
    (smoke-finish fails "USERMODE"))
