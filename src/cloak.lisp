(in-package #:sbcl-ircd)

;; Per-server cloak secret, regenerated each START-SERVER: cloaks are stable
;; within a run but not reversible across runs.  Without the secret an attacker
;; can't precompute the (small) IPv4 -> cloak table; MD5 is only a mixer here.
(defvar *cloak-secret* nil "Per-server random secret salting host cloaks.")

(defun make-cloak-secret ()
  "Fresh 128-bit random hex secret."
  (let ((rs (make-random-state t)))
    (with-output-to-string (s)
      (dotimes (i 16) (format s "~2,'0x" (random 256 rs))))))

(defun ensure-cloak-secret ()
  "Return the cloak secret, lazily generating one if START-SERVER hasn't."
  (or *cloak-secret* (setf *cloak-secret* (make-cloak-secret))))

(defun cloak-segment (label)
  "Base-36 token from the first 4 bytes of MD5(secret:LABEL).  The same LABEL
gives the same token, so shared network prefixes line up; non-reversible
without the secret."
  (let ((d (sb-md5:md5sum-string (concatenate 'string (ensure-cloak-secret) ":" label))))
    (format nil "~(~36r~)"
            (logior (ash (aref d 0) 24) (ash (aref d 1) 16)
                    (ash (aref d 2) 8) (aref d 3)))))

(defun ipv4-octets (host)
  "Return the four octet strings of HOST when it is a dotted-decimal IPv4
literal, else NIL."
  (let ((parts (split-string #\. host)))
    (when (and (= (length parts) 4)
               (every (lambda (p)
                        (and (<= 1 (length p) 3)
                             (every #'digit-char-p p)
                             (<= 0 (parse-integer p) 255)))
                      parts))
      parts)))

(defun compute-cloak (host)
  "Stable, non-reversible cloak for HOST.  An IPv4 A.B.C.D becomes low.mid.high.ip
(LOW per address, MID per /24, HIGH per /16), hiding the octets yet keeping range
bans via left-wildcards (*!*@*.mid.high.ip = /24).  Other hosts get a flat cloak."
  (let ((octets (ipv4-octets host)))
    (if octets
        (let ((a (first octets))
              (b (second octets))
              (c (third octets)))
          (format nil "~a.~a.~a.ip"
                  (cloak-segment host)
                  (cloak-segment (format nil "~a.~a.~a" a b c))
                  (cloak-segment (format nil "~a.~a" a b))))
        (format nil "cloak-~a.~a" (cloak-segment host) *server-name*))))

(defun client-host-display (client)
  "Host shown in CLIENT's prefix and WHO/WHOIS: the +x cloak when set, else the
real host.  Ban matching always uses the real CLIENT-HOST, never this."
  (if (umode-set-p client #\x)
      (or (client-cloak client) (client-host client))
      (client-host client)))
