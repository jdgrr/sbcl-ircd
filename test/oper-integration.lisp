;;;; Live-socket smoke test for the operator-services layer:
;;;;   OPER, the non-oper privilege guard, GAG, KILL, ZLINE, SAJOIN, SAPART,
;;;;   SAMODE.  User modes +x (host cloak) and +g (caller-id) are NOT operator
;;;;   features and are exercised in usermode-integration.lisp.  Run standalone:
;;;;   sbcl --non-interactive --load test/oper-integration.lisp
;;;; Drives the server with real sockets and exits non-zero on any failure.
(require :asdf)
(asdf:load-asd (merge-pathnames "../sbcl-ircd.asd" *load-pathname*))
(asdf:load-system :sbcl-ircd)
(in-package :sbcl-ircd)
(load (merge-pathnames "smoke-common.lisp" *load-pathname*))

(setf *enable-logging* nil
      *oper-credentials* '(("god" . "secret"))
      *message-rate-limit* 1000
      *smoke-port* 6698)

(with-smoke-checks (fails)
    (start-server :port *smoke-port* :host "127.0.0.1")
    (sleep 0.3)
    (let ((al (smoke-connect)) (bo (smoke-connect)) (op (smoke-connect)))
      (smoke-register al "alice")
      (smoke-register bo "bob")
      (smoke-register op "oper")

      ;; --- OPER ---
      (smoke-send op "OPER god wrongpass")
      (check "OPER bad password -> 464" (smoke-numeric-line (smoke-drain op) "464"))
      (smoke-send op "OPER god secret")
      (let ((r (smoke-drain op)))
        (check "OPER success -> 381" (smoke-numeric-line r "381"))
        (check "OPER echoes umode +o" (smoke-has r "MODE")))

      ;; --- non-oper cannot use oper commands -> 481 ---
      (smoke-send bo "KILL alice :nope")
      (check "non-oper KILL -> 481" (smoke-numeric-line (smoke-drain bo) "481"))

      ;; --- SAJOIN / SAPART ---
      (smoke-send op "SAJOIN bob #forced")
      (check "SAJOIN forces bob into #forced" (smoke-has (smoke-drain bo) "#forced"))
      (smoke-send op "SAPART bob #forced")
      (check "SAPART forces bob out of #forced"
             (let ((r (smoke-drain bo))) (and (smoke-has r "PART") (smoke-has r "#forced"))))

      ;; --- SAMODE: oper not on channel grants +o bypassing chanop check ---
      (smoke-send bo "JOIN #samode") (smoke-drain bo)
      (smoke-send op "SAMODE #samode -o bob") (smoke-drain bo)
      (smoke-send op "SAMODE #samode +o bob")
      (check "SAMODE +o delivered to bob"
             (let ((r (smoke-drain bo))) (and (smoke-has r "MODE") (smoke-has r "+o"))))

      ;; --- SANICK: forced rename, broadcast exactly like a self-rename ---
      (smoke-send op "SANICK bob bobby")
      (check "SANICK target sees the NICK line" (smoke-has (smoke-drain bo) "bobby"))
      (check "SANICK frees the old nick" (null (find-client "bob")))
      (check "SANICK re-keys the new nick" (and (find-client "bobby") t))
      (smoke-send op "SANICK bobby alice")
      (check "SANICK onto an in-use nick -> 433"
             (smoke-numeric-line (smoke-drain op) "433"))
      (smoke-send op "SANICK bobby bob") (smoke-drain bo) (smoke-drain op)

      ;; --- CHGHOST: visible host (vhost) changes; real host stays internal ---
      (smoke-send op "CHGHOST bob staff.example.org") (smoke-drain op)
      (smoke-send al "WHOIS bob")
      (check "CHGHOST vhost shows in WHOIS 311"
             (let ((l (smoke-numeric-line (smoke-drain al) "311")))
               (and l (search "staff.example.org" l))))
      (smoke-send op "CHGHOST bob bad@host")
      (check "CHGHOST rejects host with @"
             (smoke-has (smoke-drain op) "invalid host"))

      ;; --- GAG: gagged user's channel message is silently dropped ---
      (smoke-send bo "JOIN #gag") (smoke-send op "SAJOIN oper #gag") (smoke-drain bo) (smoke-drain op)
      (smoke-send op "GAG bob") (smoke-drain op) (smoke-drain bo)
      (smoke-send bo "PRIVMSG #gag :GAGGEDTEXT")
      (check "gagged bob's message is dropped" (not (smoke-has (smoke-drain op) "GAGGEDTEXT")))
      (check "gagged bob receives no error" (null (smoke-drain bo 150)))
      ;; --- GAG also covers TOPIC, AWAY text, and PART reasons ---
      (smoke-send bo "TOPIC #gag :SPAMTOPIC")
      (check "gagged TOPIC is echoed to the gagged user" (smoke-has (smoke-drain bo) "SPAMTOPIC"))
      (check "gagged TOPIC does not reach the channel" (not (smoke-has (smoke-drain op) "SPAMTOPIC")))
      (smoke-send op "TOPIC #gag")
      (check "gagged TOPIC did not change the topic (331)"
             (smoke-has-numeric (smoke-drain op) "331"))
      (smoke-send bo "AWAY :SECRETAWAY") (smoke-drain bo)
      (smoke-send op "PRIVMSG bob :ping")
      (check "gagged user's away text never shown (no 301 leak)"
             (not (smoke-has (smoke-drain op) "SECRETAWAY")))
      (smoke-drain bo)
      (smoke-send bo "PART #gag :SPAMPART")
      (let ((r (smoke-drain op)))
        (check "gagged PART reason is stripped"
               (and (smoke-has r "PART") (not (smoke-has r "SPAMPART")))))
      (smoke-drain bo)
      (smoke-send bo "JOIN #gag") (smoke-drain bo) (smoke-drain op)
      (smoke-send op "GAG bob OFF") (smoke-drain op)
      (smoke-send bo "PRIVMSG #gag :UNGAGTEXT")
      (check "ungagged bob's message flows again" (smoke-has (smoke-drain op) "UNGAGTEXT"))

      ;; --- KILL: forced disconnect, witnessed QUIT carries the reason ---
      (smoke-send al "JOIN #room") (smoke-send bo "JOIN #room") (smoke-drain al) (smoke-drain bo)
      (smoke-send op "KILL alice :badbehaviour")
      (let ((r (smoke-drain bo 500)))
        (check "channel peer sees KILLed user QUIT" (smoke-has r "QUIT"))
        (check "QUIT reason reflects KILL" (smoke-has r "Killed by")))
      (sleep 0.2)
      (check "killed client is unregistered" (null (find-client "alice")))

      ;; --- ZLINE (last: it kills every loopback client, op included) ---
      (smoke-send op "ZLINE 127.0.0.1 :go away")
      (sleep 0.2)
      (check "ZLINE disconnects matching connected client" (null (find-client "bob")))
      (let ((late (smoke-connect)))
        (smoke-send late "NICK late") (smoke-send late "USER late 0 * :late")
        (check "ZLINE refuses new matching connection"
               (null (smoke-numeric-line (smoke-drain late 400) "001")))
        (ignore-errors (close late)))
      (ignore-errors (close al)) (ignore-errors (close bo)) (ignore-errors (close op)))
    (stop-server)
    (sleep 0.2)
    (smoke-finish fails "OPER"))
