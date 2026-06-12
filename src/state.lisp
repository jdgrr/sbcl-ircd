(in-package #:sbcl-ircd)

;; --- data model ------------------------------------------------------------

(defclass client ()
  ((socket :initarg :socket :accessor client-socket)
   (stream :initarg :stream :accessor client-stream)
   (host :initarg :host :initform "127.0.0.1" :accessor client-host)
   (nick :initform nil :accessor client-nick)
   (user :initform nil :accessor client-user)
   (realname :initform nil :accessor client-realname)
   (registered :initform nil :accessor client-registered)
   (channels :initform nil :accessor client-channels)
   (thread :initarg :thread :initform nil :accessor client-thread)
   (last-activity :initform (get-universal-time) :type fixnum :accessor client-last-activity)
   (message-count :initform 0 :type fixnum :accessor client-message-count)
   (message-window-start :initform (get-universal-time) :type fixnum :accessor client-message-window-start)
   ;; LOCK guards compound mutations of CLIENT-CHANNELS; the output path never
   ;; takes it.
   (lock :initform (make-mutex :name "client-lock") :accessor client-lock)
   ;; WRITE-MUTEX serialises the writer pool's stream writes for one client;
   ;; SEND-RAW never takes it - it only enqueues on a lock-free queue.
   (write-mutex :initform (make-mutex :name "client-write")
                :accessor client-write-mutex)
   (message-queue :initform (sb-concurrency:make-queue :name "client-msgs")
                  :accessor client-message-queue)
   ;; WRITE-QUEUED-P: CASable "already in the writer mailbox" flag, so a burst
   ;; makes one wake-up.  No accessor - COMPARE-AND-SWAP needs a SLOT-VALUE place.
   (write-queued-p :initform nil)
   ;; UMODES: char list (o oper, x cloak, g caller-id) mutated only by the owning
   ;; thread, so reads are lock-free.  GAGGED is a hidden oper flag that silently
   ;; drops outbound messages.  ACCEPTS is the +g allow list, CLOAK the +x host,
   ;; QUIT-MESSAGE the reason CLEANUP-CLIENT-CONNECTION broadcasts.
   (umodes :initform nil :accessor client-umodes)
   (gagged :initform nil :accessor client-gagged)
   (accepts :initform nil :accessor client-accepts)
   (cloak :initform nil :accessor client-cloak)
   ;; AWAY: the away message (NIL = present).  Shown in WHO (G/H) and WHOIS, and
   ;; replied as RPL_AWAY (301) to anyone who messages the user.
   (away :initform nil :accessor client-away)
   ;; AWAITING-PONG: set when the cleanup thread sends a liveness PING, cleared
   ;; once the client is active again.  Written only by the cleanup thread.
   (awaiting-pong :initform nil :accessor client-awaiting-pong)
   (quit-message :initform "Connection closed" :accessor client-quit-message)))

(defclass channel ()
  ((name :initarg :name :accessor channel-name)
   (topic :initform "" :accessor channel-topic)
   ;; Who set the topic, and when (Unix time), for RPL_TOPICWHOTIME (333).
   (topic-setter :initform "" :accessor channel-topic-setter)
   (topic-time :initform 0 :accessor channel-topic-time)
   (operators :initform nil :accessor channel-operators)
   (voiced :initform nil :accessor channel-voiced)
   (bans :initform nil :accessor channel-bans)
   (ban-exceptions :initform nil :accessor channel-ban-exceptions)
   (invites :initform nil :accessor channel-invites)
   (invite-exceptions :initform nil :accessor channel-invite-exceptions)
   ;; Fresh mutable list per channel; default +nt.
   (modes :initform (list #\n #\t) :accessor channel-modes)
   (creation-time :initform (universal-to-unix (get-universal-time)) :accessor channel-creation-time)
   (member-vector :initform #() :type simple-vector :accessor channel-member-vector)
   (client-set :initform (make-hash-table :test 'eq :synchronized t) :accessor channel-client-set)
   (lock :initform (make-mutex :name "channel-lock") :accessor channel-lock)))

;; Typed view of the member vector for the broadcast fan-out hot path.  The CLOS
;; reader is a generic function deriving (FUNCTION (T) *), so its result type
;; can't be narrowed without a style-warning and the slot :type doesn't reach
;; call sites; this inline wrapper puts the SIMPLE-VECTOR assertion at the use
;; site so ACROSS loops compile to tight SVREF (confirmed by the speed-note audit).
(declaim (inline channel-members))
(defun channel-members (channel)
  (the simple-vector (channel-member-vector channel)))

;; --- configuration ---------------------------------------------------------
(defparameter *max-connections* 1000 "Maximum number of concurrent client connections")
(defparameter *max-message-length* 512 "Maximum IRC message length per RFC 1459")
(defparameter *max-nick-length* 30 "Maximum nickname length")
(defparameter *max-channel-length* 50 "Maximum channel name length")
(defparameter *max-channels-per-client* 20 "Maximum channels a client can join")
(defparameter *max-topic-length* 200 "Maximum channel topic length")
(defparameter *max-realname-length* 50 "Maximum GECOS/realname length")
(defparameter *max-reason-length* 100 "Maximum PART/KICK/QUIT reason length")
(defparameter *max-text-length* 400 "Maximum PRIVMSG text payload length")
(defparameter *max-mask-length* 100 "Maximum ban/exception mask length")
(defparameter *connection-timeout* 300 "Connection timeout in seconds (5 minutes)")
(defparameter *ping-interval* 120
  "Idle seconds before the server sends a liveness PING.  A client that stays
idle past *CONNECTION-TIMEOUT* without answering is dropped (ping timeout).")
(defparameter *write-deadline* 5
  "Seconds one output flush batch may block before the writer drops the client
(SB-SYS:WITH-DEADLINE around the batch in FLUSH-CLIENT-QUEUE).  Enforced by the
writer thread itself, so a stalled socket frees its shared writer the moment
the deadline fires instead of pinning it.  A healthy peer never blocks a write
this long - a write only blocks at all once the peer's TCP buffer is full.")

;; GC: the server's allocation is dominated by short-lived per-message garbage
;; (parse/format strings, quickly-drained queue nodes) - the textbook
;; generational-GC sweet spot, so a larger nursery means fewer, less frequent
;; gen-0 pauses (collection cost scales with survivors, not nursery size).  The
;; cost is more transient memory held between collections; NIL keeps SBCL's
;; default (~5% of the dynamic space, ~51 MB on a 1 GB heap).
(defparameter *gc-nursery-bytes* (* 128 1024 1024)
  "Bytes allocated between GCs (SB-EXT:BYTES-CONSED-BETWEEN-GCS), applied in
START-SERVER; NIL leaves SBCL's default.  Bigger trades memory for fewer pauses.")
(defparameter *invite-timeout* 300 "Invite expiration time in seconds (5 minutes)")
(declaim (type fixnum *message-rate-limit*))
(defparameter *message-rate-limit* 10 "Maximum messages per second per client")
(defparameter *connection-rate-limit* 10 "Maximum connections per second per IP")
(defparameter *enable-logging* t "Enable logging")
(defparameter *log-file* "ircd.log" "Log file path")

(defparameter *oper-credentials* nil
  "Alist of (NAME . PASSWORD) accepted by OPER; empty disables it.  Compared as
plaintext, so treat it as sensitive.  Populate before START-SERVER.")

(defparameter *proxy-protocol-sources* nil
  "Peer IPs (exact strings, e.g. (\"127.0.0.1\")) whose connections MUST begin
with a HAProxy PROXY protocol v1 header; the forwarded source IP then replaces
the socket peer address for cloaks, Z-lines and the per-IP rate limit.  Point
stunnel at the server with 'protocol = proxy' and list its address here.  The
header is REQUIRED from these sources (a missing/malformed one drops the
connection), so untrusted peers can never spoof an address; NIL disables.")

(defparameter *default-port* 6667 "Default IRC port")
(defparameter *default-host* "0.0.0.0" "Default bind address")

;; Server identity, shown in numeric replies and as the source prefix.
(defparameter *server-name* "sbcl-ircd.local"
  "Hostname used as the source prefix in all server-originated IRC messages.
Must not contain spaces.")
(defparameter *server-version* "sbcl-ircd-1.2"
  "Version string advertised in RPL_YOURHOST and RPL_MYINFO.")
(defparameter *creation-date* "2026-05-25"
  "Creation date string advertised in RPL_CREATED.")
(defparameter *motd* '("Welcome to sbcl-ircd!")
  "Lines shown between RPL_MOTDSTART (375) and RPL_ENDOFMOTD (376).")

;; --- mode tables: single source of truth -----------------------------------
;; The MODE dispatcher (APPLY-CHANNEL-MODES), MYINFO (004) and ISUPPORT (005) all
;; derive their mode sets from these lists, so the advertised capabilities can't
;; silently drift from what the server actually implements.
(defparameter *channel-list-modes* '(#\b #\e #\I)
  "Type-A list modes (ban / ban-exception / invite-exception); CHANMODES group A.")
(defparameter *channel-flag-modes* '(#\i #\m #\n #\t)
  "Type-D parameterless flag modes; CHANMODES group D.")
(defparameter *channel-prefix-modes* '((#\o . #\@) (#\v . #\+))
  "Membership modes in rank order as (CHAR . PREFIX); advertised via ISUPPORT PREFIX.")
(defparameter *user-modes* '(#\o #\x #\g)
  "User modes advertised in MYINFO (004): oper, host-cloak, caller-id.")

(defparameter *isupport-chanmodes*
  (format nil "~{~A~},,,~{~A~}" *channel-list-modes* *channel-flag-modes*)
  "ISUPPORT CHANMODES value; only the A (list) and D (flag) groups are used.")
(defparameter *isupport-prefix*
  (format nil "(~{~A~})~{~A~}"
          (mapcar #'car *channel-prefix-modes*) (mapcar #'cdr *channel-prefix-modes*))
  "ISUPPORT PREFIX value, e.g. (ov)@+.")
(defparameter *myinfo-chanmodes*
  (coerce (append *channel-list-modes*
                  (mapcar #'car *channel-prefix-modes*)
                  *channel-flag-modes*)
          'string)
  "Channel-mode letters advertised in MYINFO (004).")
(defparameter *myinfo-usermodes* (coerce *user-modes* 'string)
  "User-mode letters advertised in MYINFO (004).")

;; --- registries, locks, and shared state -----------------------------------

;; The four registries are :SYNCHRONIZED hash tables: single GETHASH / (SETF
;; GETHASH) / REMHASH are atomic, so only compound ops (find-or-create,
;; check-then-set) need WITH-LOCKED-HASH-TABLE, which borrows the table's lock.
(defvar *clients*
  (make-hash-table :test 'equalp :size 1024 :synchronized t)
  "Registered nickname (case-insensitive string) -> CLIENT.")
(defvar *channels*
  (make-hash-table :test 'equalp :size 256 :synchronized t)
  "Channel name (case-insensitive string) -> CHANNEL.")
(defvar *connections*
  (make-hash-table :test 'eq :size 1024 :synchronized t)
  "Active CLIENT objects, including unregistered ones.")
(defvar *ip-connection-history*
  (make-hash-table :test 'equalp :size 256 :synchronized t)
  "IP -> (CONS COUNT TIMESTAMP) for connection rate limiting.")

;; DEFGLOBAL + FIXNUM lets SB-EXT:ATOMIC-INCF/DECF update this without a mutex.
(declaim (type fixnum *connection-count*))
(sb-ext:defglobal *connection-count* 0
  "Current number of active connections.  Mutated only via atomic ops.")

;; CL universal time is 1900-based; IRC timestamps are Unix (1970-based).
(defconstant +unix-epoch+
  (encode-universal-time 0 0 0 1 1 1970 0)
  "CL universal-time of the Unix epoch (1970-01-01T00:00:00Z).")

(defun universal-to-unix (universal-time)
  "Convert a CL universal-time integer to a Unix timestamp integer."
  (declare (type integer universal-time))
  (- universal-time +unix-epoch+))

;; Coarse ~1 s clock refreshed each second by the cleanup thread, so the hot
;; path reads a FIXNUM instead of calling GET-UNIVERSAL-TIME per line.
(declaim (type fixnum *current-time*))
(sb-ext:defglobal *current-time* (get-universal-time)
  "Cached GET-UNIVERSAL-TIME value at ~1 s resolution.")

(defmacro with-clients-lock (&body body)
  `(sb-ext:with-locked-hash-table (*clients*)
     ,@body))

(defmacro with-channels-lock (&body body)
  `(sb-ext:with-locked-hash-table (*channels*)
     ,@body))

(defmacro with-connections-lock (&body body)
  `(sb-ext:with-locked-hash-table (*connections*)
     ,@body))

(defmacro with-client-lock ((client) &body body)
  `(with-mutex ((client-lock ,client))
     ,@body))

(defmacro with-channel-lock ((channel) &body body)
  `(with-mutex ((channel-lock ,channel))
     ,@body))

(declaim (inline find-client find-channel add-active-client remove-active-client))

(defun find-client (nick)
  (gethash nick *clients*))

(defun find-channel (name)
  (gethash name *channels*))

(defun add-active-client (client)
  (setf (gethash client *connections*) t))

(defun remove-active-client (client)
  (remhash client *connections*))

(defun active-clients ()
  ;; Lock for a consistent snapshot.
  (with-connections-lock
    (loop for client being the hash-keys of *connections*
          collect client)))

(defun maybe-prune-empty-channel (channel)
  "Atomically REMHASH CHANNEL from the global registry if it currently has no
members.  Both *CHANNELS* and CHANNEL's own lock are taken so the check
cannot race a concurrent JOIN."
  (with-channels-lock
    (with-channel-lock (channel)
      (when (zerop (length (channel-member-vector channel)))
        (remhash (channel-name channel) *channels*)))))

(declaim (inline channel-operator-p has-voice-p on-channel-p))

(defun channel-operator-p (client channel)
  (member client (channel-operators channel)))

(defun has-voice-p (client channel)
  (member client (channel-voiced channel)))

(defun on-channel-p (client channel)
  (gethash client (channel-client-set channel)))

(declaim (inline umode-set-p client-oper-p))

(defun umode-set-p (client char)
  "True if user mode CHAR is set on CLIENT."
  (and (member char (client-umodes client)) t))

(defun client-oper-p (client)
  "True if CLIENT has successfully OPERed (umode +o)."
  (umode-set-p client #\o))

(defun split-string (char string)
  "Split STRING by CHAR, returning empty fields as empty strings."
  (loop with start = 0
        for pos = (position char string :start start)
        collect (subseq string start pos)
        while pos
        do (setf start (1+ pos))))

(defun close-client-io (client)
  "Force-close CLIENT's socket and stream.  :ABORT discards any unflushed output
rather than draining it, so a client whose TCP buffer is full can't wedge the
caller inside SOCKET-CLOSE's FINISH-OUTPUT (this also unblocks a writer pinned on
that socket).  Lives here, not in server.lisp, so KILL/ZLINE can disconnect
without depending on the server."
  (handler-case
      (socket-close (client-socket client) :abort t)
    (error () nil)))

(defun client-channel-names (client)
  "Return a fresh list snapshot of the channels CLIENT has joined."
  (with-client-lock (client)
    (copy-list (client-channels client))))

(defun client-log-name (client)
  "CLIENT's nick for log lines, or \"unregistered\" before it has one."
  (or (client-nick client) "unregistered"))

(defun comma-separated-values (string)
  "Return non-empty comma-separated fields from STRING."
  (delete "" (split-string #\, string) :test #'string=))

;; The counter is a DEFGLOBAL FIXNUM, so ATOMIC-INCF/DECF need no mutex.  The
;; unlocked limit check can be stale by at most one connection, which is fine.
(declaim (inline increment-connection-count
                 decrement-connection-count
                 check-connection-limit))

(defun increment-connection-count ()
  (sb-ext:atomic-incf *connection-count*))

(defun decrement-connection-count ()
  (sb-ext:atomic-decf *connection-count*))

(defun check-connection-limit ()
  (< *connection-count* *max-connections*))

(defun check-ip-rate-limit (ip)
  "T if a connection from IP is within the per-second budget, counting this one.
Bucket is (COUNT . TIMESTAMP), updated under the table's lock."
  (let ((now (get-universal-time)))
    (sb-ext:with-locked-hash-table (*ip-connection-history*)
      (let* ((bucket (gethash ip *ip-connection-history*))
             (count (if bucket (car bucket) 0))
             (timestamp (if bucket (cdr bucket) 0)))
        (cond
          ((>= (- now timestamp) 1)
           (setf (gethash ip *ip-connection-history*) (cons 1 now))
           t)
          ((< count *connection-rate-limit*)
           (setf (gethash ip *ip-connection-history*) (cons (1+ count) now))
           t))))))

(defun prune-ip-history ()
  "Drop expired rate-limit buckets so *IP-CONNECTION-HISTORY* stays bounded; a
pruned IP just starts a fresh window.  Called by the cleanup thread."
  (let ((now (get-universal-time))
        (stale nil))
    (sb-ext:with-locked-hash-table (*ip-connection-history*)
      (maphash (lambda (ip bucket)
                 (when (>= (- now (cdr bucket)) 2)
                   (push ip stale)))
               *ip-connection-history*)
      (dolist (ip stale)
        (remhash ip *ip-connection-history*)))))

(defun check-client-message-rate (client)
  "T if CLIENT is under the per-second message budget, counting this one.  Called
only by the client's own reader thread, so the slots need no lock."
  (let ((now *current-time*)
        (count (the fixnum (client-message-count client))))
    (when (>= (- now (the fixnum (client-message-window-start client))) 1)
      (setf count 0
            (client-message-window-start client) now))
    (when (< count *message-rate-limit*)
      (setf (client-message-count client) (the fixnum (1+ count)))
      t)))

(defun update-client-activity (client)
  (setf (client-last-activity client) *current-time*))

(defun client-liveness-action (client now)
  "Decide how the cleanup thread should treat CLIENT at time NOW, purely from its
idle time and AWAITING-PONG flag (no I/O, no mutation):
  :CLOSE   idle past *CONNECTION-TIMEOUT* - drop it (ping timeout),
  :PING    idle past *PING-INTERVAL* and not yet pinged - send a liveness PING,
  :WAIT    pinged already, still inside the timeout - do nothing,
  :RECOVER active again - clear the pending-PING flag."
  (let ((idle (- now (client-last-activity client))))
    (cond
      ((> idle *connection-timeout*) :close)
      ((<= idle *ping-interval*) :recover)
      ((client-awaiting-pong client) :wait)
      (t :ping))))

;; --- input validation ------------------------------------------------------

;; ASCII-strict predicates, not ALPHA-CHAR-P / ALPHANUMERICP, which also accept
;; Unicode; IRC nick and channel grammars are ASCII-only.
(declaim (inline ascii-letter-p ascii-digit-p nick-special-char-p))

(defun ascii-letter-p (char)
  (or (<= (char-code #\A) (char-code char) (char-code #\Z))
      (<= (char-code #\a) (char-code char) (char-code #\z))))

(defun ascii-digit-p (char)
  (<= (char-code #\0) (char-code char) (char-code #\9)))

(defun nick-special-char-p (char)
  (and (find char "[]\\`_^{|}") t))

(defun valid-nick-p (nick)
  "Return T if NICK matches RFC 1459's ASCII nick grammar."
  (and (stringp nick)
       (<= 1 (length nick) *max-nick-length*)
       (let ((c (char nick 0)))
         (or (ascii-letter-p c) (nick-special-char-p c)))
       (every (lambda (c)
                (or (ascii-letter-p c)
                    (ascii-digit-p c)
                    (nick-special-char-p c)
                    (char= c #\-)))
              nick)))

(declaim (inline valid-username-char-p))
(defun valid-username-char-p (char)
  (or (ascii-letter-p char)
      (ascii-digit-p char)
      (nick-special-char-p char)
      (char= char #\-)
      (char= char #\.)
      (char= char #\~)))

(defun valid-username-p (user)
  "T if USER is a safe ident for the nick!user@host prefix: 1..*MAX-NICK-LENGTH*
chars from the nick alphabet plus '.' and '~'.  Critically excludes '@', '!' and
':', which would corrupt prefix/param parsing on every client that receives a
message carrying this username."
  (and (stringp user)
       (<= 1 (length user) *max-nick-length*)
       (every #'valid-username-char-p user)))

(defun valid-vhost-p (host)
  "T if HOST is safe to show as a vhost in the nick!user@host prefix (CHGHOST):
1..64 chars of [A-Za-z0-9.-], starting alphanumeric.  Excludes '@'/'!'/':' and
spaces, which would corrupt prefix/param parsing on receiving clients."
  (and (stringp host)
       (<= 1 (length host) 64)
       (let ((c (char host 0)))
         (or (ascii-letter-p c) (ascii-digit-p c)))
       (every (lambda (c)
                (or (ascii-letter-p c)
                    (ascii-digit-p c)
                    (char= c #\.)
                    (char= c #\-)))
              host)))

(defun valid-channel-name-p (name)
  "Return T if NAME is a syntactically valid channel name (#[A-Za-z0-9_-]+
up to *MAX-CHANNEL-LENGTH*).  Restricted to ASCII to match VALID-NICK-P."
  (and (stringp name)
       (<= 2 (length name) *max-channel-length*)
       (char= (char name 0) #\#)
       (loop for i from 1 below (length name)
             for c = (char name i)
             always (or (ascii-letter-p c)
                        (ascii-digit-p c)
                        (char= c #\-)
                        (char= c #\_)))))

(defun utf8-octet-length (string)
  "UTF-8 byte length of STRING without allocating.  The TYPECASE names the two
concrete specialised string types so each hot branch compiles a typed, bounds-
check-free loop; the general arm is the fallback for non-simple strings."
  (declare (type string string) (optimize (speed 3) (safety 0)))
  (macrolet ((count-octets (s)
               `(let ((n 0))
                  (declare (type fixnum n))
                  (loop for ch across ,s
                        for code of-type fixnum = (char-code ch)
                        do (incf n (cond ((< code #x80) 1)
                                         ((< code #x800) 2)
                                         ((< code #x10000) 3)
                                         (t 4))))
                  n)))
    (typecase string
      ((simple-array character (*)) (count-octets string))
      ;; base-char in SBCL is 7-bit ASCII (code <= 127), so every char is 1 octet.
      ((simple-array base-char (*)) (length string))
      (t (count-octets string)))))

(defun irc-message-octet-length (message)
  "Return the UTF-8 wire length including the CRLF (or LF if CR present)."
  (+ (utf8-octet-length message)
     (if (and (plusp (length message))
              (char= (char message (1- (length message))) #\Return))
         1
         2)))

(defun valid-irc-message-p (message)
  "Validate IRC message format and the RFC 512-octet wire length limit."
  (and (stringp message)
       (<= (irc-message-octet-length message) *max-message-length*)
       (not (find #\Null message))
       (not (find #\Newline message))
       (let ((return-pos (position #\Return message)))
         (or (null return-pos)
             (= return-pos (1- (length message)))))))

(defun constant-time-string= (a b)
  "String equality whose runtime does not depend on the position of the first
mismatch (length may still leak).  Use for comparing secrets, e.g. OPER
passwords, where STRING='s early exit is a timing oracle."
  (declare (type string a) (type string b))
  (let ((la (length a))
        (lb (length b)))
    (if (zerop lb)
        (zerop la)
        (let ((acc (if (= la lb) 0 1)))
          (declare (type fixnum acc))
          (dotimes (i la (zerop acc))
            (setf acc (logior acc (logxor (char-code (char a i))
                                          (char-code (char b (mod i lb)))))))))))

(defun sanitize-string (str max-length)
  "Return STR with NUL/CR/LF removed and length capped at MAX-LENGTH.
Returns NIL if STR is not a string.  Fast path: a string already clean and within
MAX-LENGTH is returned as-is with no allocation - the common case, since inbound
params are CR/LF/NUL-free once VALID-IRC-MESSAGE-P has passed."
  (when (stringp str)
    (flet ((badp (c) (or (char= c #\Return) (char= c #\Newline) (char= c #\Null))))
      (if (and (<= (length str) max-length) (not (find-if #'badp str)))
          str
          (let ((stripped (remove-if #'badp str)))
            (if (> (length stripped) max-length)
                (subseq stripped 0 max-length)
                stripped))))))

;; --- ban matching and Z-lines ----------------------------------------------
(defun wildcard-match (pattern string)
  "T if STRING matches glob PATTERN ('*' any run, '?' any char).  Iterative
backtracking on '*', O(|pattern|*|string|); case-insensitive (ASCII casemap)."
  (let ((p-len (length pattern))
        (s-len (length string))
        (p 0)
        (s 0)
        (star-idx nil)
        (match 0))
    (loop while (< s s-len) do
      (cond
        ((and (< p p-len)
              (or (char= (char pattern p) #\?)
                  (char-equal (char pattern p) (char string s))))
         (incf p)
         (incf s))
        ((and (< p p-len) (char= (char pattern p) #\*))
         (setf star-idx p match s)
         (incf p))
        (star-idx
         (incf match)
         (setf p (1+ star-idx) s match))
        (t (return-from wildcard-match nil))))
    (loop while (and (< p p-len) (char= (char pattern p) #\*))
          do (incf p))
    (= p p-len)))

(defun user-matches-ban (client ban-mask)
  "T if CLIENT's nick!user@host matches BAN-MASK (with * and ?).  The host
pattern is tested against both the real host and the cloak, so a cloak ban and
an operator IP ban both fire."
  (let* ((bang (position #\! ban-mask))
         (nick-pattern (if bang (subseq ban-mask 0 bang) ban-mask))
         (user-host (if bang (subseq ban-mask (1+ bang)) "*@*"))
         (at (position #\@ user-host))
         (user-pattern (if at (subseq user-host 0 at) user-host))
         (host-pattern (if at (subseq user-host (1+ at)) "*")))
    (and (wildcard-match nick-pattern (or (client-nick client) "*"))
         (wildcard-match user-pattern (or (client-user client) "*"))
         (or (wildcard-match host-pattern (client-host client))
             (let ((cloak (client-cloak client)))
               (and cloak (wildcard-match host-pattern cloak)))))))

;; Operator IP bans, checked at accept time and when one is added.  A single
;; mutex guards the list - a low-frequency path, so a plain lock is fine.
(defvar *zlines* nil "List of (IP-MASK . REASON); connections from matching IPs are refused.")
(defvar *server-bans-lock* (make-mutex :name "server-bans-lock"))

(defun add-zline (mask reason)
  "Record a Z-line for glob IP-MASK with REASON (idempotent on MASK)."
  (with-mutex (*server-bans-lock*)
    (pushnew (cons mask reason) *zlines* :test #'string= :key #'car)))

(defun zline-match (ip)
  "Return the matching (MASK . REASON) cons for IP, or NIL."
  (with-mutex (*server-bans-lock*)
    (find ip *zlines* :test (lambda (i z) (wildcard-match (car z) i)))))

(defun cleanup-expired-invites (chan)
  "Drop any expired invites from CHAN.  Caller holds (WITH-CHANNEL-LOCK CHAN)."
  (let ((now *current-time*))
    (setf (channel-invites chan)
          (delete-if (lambda (invite)
                       (>= (- now (second invite)) *invite-timeout*))
                     (channel-invites chan)))))

;; Mailbox written by SEND-RAW (commands.lisp) and drained by the writer pool
;; (server.lisp).  Defined here because commands.lisp loads before server.lisp.
(defvar *ready-mailbox* nil
  "SB-CONCURRENCY:MAILBOX of CLIENTs that have pending output to flush.")

;; --- logging ---------------------------------------------------------------

;; One mutex serialises log writers so lines don't interleave; the file handle
;; is cached, so a log call is write/flush, not open/write/close.
(defvar *log-lock* (make-mutex :name "log-lock"))
(defvar *log-stream* nil "Cached append stream to *LOG-FILE*, or NIL.")
(defvar *log-stream-path* nil "Pathname *LOG-STREAM* is currently open on.")

(defun close-log-stream ()
  "Close and forget the cached log stream, if any."
  (with-mutex (*log-lock*)
    (when (and *log-stream* (open-stream-p *log-stream*))
      (ignore-errors (close *log-stream*)))
    (setf *log-stream* nil *log-stream-path* nil)))

(defun ensure-log-stream ()
  "Return the cached append stream to *LOG-FILE*, (re)opening it if the path
changed or the handle was closed.  Caller must hold *LOG-LOCK*."
  (unless (and *log-stream*
               (open-stream-p *log-stream*)
               (equal *log-stream-path* *log-file*))
    (when (and *log-stream* (open-stream-p *log-stream*))
      (ignore-errors (close *log-stream*)))
    (setf *log-stream* (open *log-file* :direction :output
                                        :if-exists :append
                                        :if-does-not-exist :create)
          *log-stream-path* *log-file*))
  *log-stream*)

(defun log-message (level message)
  "Write MESSAGE at severity LEVEL to standard output and *LOG-FILE*."
  (when *enable-logging*
    (let ((entry (format nil "[~A] [~A] ~A~%" (get-universal-time) level message)))
      (with-mutex (*log-lock*)
        (write-string entry *standard-output*)
        (force-output *standard-output*)
        (handler-case
            (let ((stream (ensure-log-stream)))
              (write-string entry stream)
              (finish-output stream))
          (error ()
            ;; Drop the bad handle so the next call retries with a fresh open.
            (when *log-stream* (ignore-errors (close *log-stream*)))
            (setf *log-stream* nil *log-stream-path* nil)))))))

(defun log-info (message)     (log-message "INFO" message))
(defun log-warning (message)  (log-message "WARN" message))
(defun log-error (message)    (log-message "ERROR" message))
(defun log-security (message) (log-message "SECURITY" message))
