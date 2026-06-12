(in-package #:sbcl-ircd)

;; --- IRC reply plumbing ----------------------------------------------------

(defun send-raw (client line)
  "Queue LINE for the writer pool.  Only the producer that flips WRITE-QUEUED-P
nil->t enqueues the client, so a burst coalesces into one writer wake-up."
  (sb-concurrency:enqueue line (client-message-queue client))
  (when (null (sb-ext:compare-and-swap
               (slot-value client 'write-queued-p) nil t))
    (let ((mailbox *ready-mailbox*))
      (if mailbox
          (sb-concurrency:send-message mailbox client)
          ;; Shutdown race: the writer pool is gone, so nothing will flush this.
          ;; Un-mark so the client object stays consistent; the line is dropped
          ;; with the connection.
          (setf (slot-value client 'write-queued-p) nil)))))

(defun send-reply (client prefix command params &key (force-trailing t))
  (send-raw client
            (format-irc-message prefix command params
                                :force-trailing force-trailing)))

(declaim (inline send-numeric client-nick*))
(defun send-numeric (client code params &key (force-trailing t))
  (send-reply client *server-name* code params :force-trailing force-trailing))

(defun client-nick* (client)
  "CLIENT's nick for the leading target field of a numeric reply, or \"*\" when
the client has not registered one yet."
  (or (client-nick client) "*"))

;; Each numeric-error helper derives the leading target field from the recipient
;; CLIENT (always its own nick), so callers never thread the nick separately.
(defun send-needmoreparams (client command)
  (send-numeric client *err-needmoreparams*
              (list (client-nick* client) command "Not enough parameters")))

(defmacro require-params (params client command block &key (min 1))
  "Return from BLOCK after ERR_NEEDMOREPARAMS unless PARAMS has MIN entries."
  `(when (< (length ,params) ,min)
     (send-needmoreparams ,client ,command)
     (return-from ,block)))

(defun optional-reason (params index default)
  "Sanitized reason at INDEX in PARAMS, or DEFAULT when that param is absent."
  (let ((raw (nth index params)))
    (if raw (sanitize-string raw *max-reason-length*) default)))

(defun send-server-notice (client nick text)
  "Server-originated NOTICE to CLIENT; feedback channel for oper commands."
  (send-reply client *server-name* "NOTICE" (list nick text) :force-trailing t))

(defun send-no-such-nick (client target)
  (send-numeric client *err-nosuchnick*
              (list (client-nick* client) (or target "") "No such nick/channel")))

(defun send-no-such-channel (client target)
  (send-numeric client *err-nosuchchannel*
              (list (client-nick* client) (or target "") "No such channel")))

(defun send-not-on-channel (client target &optional (text "You're not on that channel"))
  (send-numeric client *err-notonchannel* (list (client-nick* client) target text)))

(defun send-chanop-required (client target)
  (send-numeric client *err-chanoprisneeded*
              (list (client-nick* client) target "You're not channel operator")))

(defun find-joined-channel (client chan-name)
  "Resolve CHAN-NAME and require CLIENT be on it.  Returns the channel, or NIL
after sending ERR_NOSUCHCHANNEL / ERR_NOTONCHANNEL."
  (let ((chan (find-channel chan-name)))
    (cond ((null chan) (send-no-such-channel client chan-name) nil)
          ((not (on-channel-p client chan)) (send-not-on-channel client chan-name) nil)
          (t chan))))

(defun client-full-prefix (client)
  "Return CLIENT's IRC source prefix: nick!user@host."
  (format nil "~A!~A@~A"
          (or (client-nick client) "*")
          (or (client-user client) "*")
          (client-host-display client)))

(defun broadcast-to-channel (channel message)
  (loop for member across (channel-members channel)
        do (send-raw member message)))

(defun broadcast-to-peers (client message &key include-self)
  "Send MESSAGE once to each client sharing a channel with CLIENT (deduped via an
EQ set), plus CLIENT itself when INCLUDE-SELF.  Used for NICK and QUIT fan-out."
  (let ((recipients (make-hash-table :test 'eq)))
    (when include-self
      (setf (gethash client recipients) t))
    (dolist (chan-name (client-channel-names client))
      (let ((chan (find-channel chan-name)))
        (when chan
          (loop for c across (channel-members chan)
                do (setf (gethash c recipients) t)))))
    (loop for c being the hash-keys of recipients
          do (send-raw c message))))

(defun send-isupport (client nick)
  "Advertise capabilities and enforced limits (RPL_ISUPPORT, 005)."
  (send-numeric client *rpl-isupport*
                (list nick
                      "CHANTYPES=#"
                      (format nil "CHANMODES=~A" *isupport-chanmodes*)
                      (format nil "PREFIX=~A" *isupport-prefix*)
                      "MODES=4"
                      (format nil "NICKLEN=~D" *max-nick-length*)
                      (format nil "CHANNELLEN=~D" *max-channel-length*)
                      (format nil "TOPICLEN=~D" *max-topic-length*)
                      (format nil "CHANLIMIT=#:~D" *max-channels-per-client*)
                      "CASEMAPPING=ascii"
                      "are supported by this server")))

(defun send-motd (client nick)
  "Send the MOTD; the closing 376 marks the end of registration."
  (send-numeric client *rpl-motdstart*
              (list nick (format nil "- ~A Message of the day -" *server-name*)))
  (dolist (line *motd*)
    (send-numeric client *rpl-motd* (list nick (format nil "- ~A" line))))
  (send-numeric client *rpl-endofmotd*
              (list nick "End of /MOTD command")))

(defun umode-string (client)
  "CLIENT's user modes as a \"+...\" token (\"+\" when none are set)."
  (format nil "+~{~A~}" (client-umodes client)))

(defun try-register (client)
  "Complete registration once both NICK and USER have been received."
  (when (and (client-nick client)
             (client-user client)
             (not (client-registered client)))
    (setf (client-registered client) t)
    (let ((nick (client-nick client)))
      (send-numeric client *rpl-welcome*
                    (list nick (format nil "Welcome to the Internet Relay Network ~A"
                                       (client-full-prefix client))))
      (send-numeric client *rpl-yourhost*
                    (list nick (format nil "Your host is ~A, running version ~A"
                                       *server-name* *server-version*)))
      (send-numeric client *rpl-created*
                    (list nick (format nil "This server was created ~A" *creation-date*)))
      (send-numeric client *rpl-myinfo*
                    (list nick *server-name* *server-version*
                          *myinfo-usermodes* *myinfo-chanmodes*)
                    :force-trailing nil)
      (send-isupport client nick)
      (send-motd client nick)
      ;; Echo the connect-time modes (the +x cloak): clients learn their modes
      ;; from MODE messages, not from the cloaked prefix.
      (when (client-umodes client)
        (send-reply client nick "MODE" (list nick (umode-string client))
                    :force-trailing nil)))))

(defmacro toggle-membership (adding item place &key (test '(function eql)))
  "Add ITEM to PLACE when ADDING is true, else remove it.  Return true only
when PLACE changed; caller holds the relevant lock."
  (let ((value (gensym "ITEM-"))
        (present (gensym "PRESENT-")))
    `(let* ((,value ,item)
            (,present (member ,value ,place :test ,test)))
       (cond
         ((and ,adding (not ,present))
          (push ,value ,place)
          t)
         ((and (not ,adding) ,present)
          (setf ,place (remove ,value ,place :test ,test))
          t)))))

(declaim (inline mode-flag-string))
(defun mode-flag-string (adding char)
  "Two-character mode token: \"+x\" when ADDING, \"-x\" otherwise."
  (let ((s (make-string 2)))
    (setf (char s 0) (if adding #\+ #\-)
          (char s 1) char)
    s))

(defun broadcast-channel-mode (client channel target mode-args)
  "Broadcast CLIENT's MODE change (TARGET + MODE-ARGS) to CHANNEL."
  (broadcast-to-channel channel
    (format-irc-message (client-full-prefix client) "MODE" (cons target mode-args)
                        :force-trailing nil)))

;; --- user modes ------------------------------------------------------------

(defun apply-user-modes (client mode-changes)
  "Apply MODE-CHANGES to CLIENT, returning the (ADDING . CHAR) changes that took
effect.  Users may set g/x but not +o (that needs OPER); +x builds the cloak."
  (let ((adding t) (applied nil))
    (loop for ch across mode-changes do
      (case ch
        (#\+ (setf adding t))
        (#\- (setf adding nil))
        ((#\g #\x)
         (when (if adding (not (umode-set-p client ch)) (umode-set-p client ch))
           (cond
             (adding
              (when (and (char= ch #\x) (null (client-cloak client)))
                (setf (client-cloak client) (compute-cloak (client-host client))))
              (pushnew ch (client-umodes client)))
             (t (setf (client-umodes client) (remove ch (client-umodes client)))))
           (push (cons adding ch) applied)))
        (#\o
         ;; +o cannot be self-granted (use OPER); -o self-deop is allowed.
         (when (and (not adding) (umode-set-p client #\o))
           (setf (client-umodes client) (remove #\o (client-umodes client)))
           (push (cons nil #\o) applied)))))
    (nreverse applied)))

(defun broadcast-umode-change (client applied)
  "Echo the APPLIED (ADDING . CHAR) umode changes back to CLIENT as a MODE line,
collapsing runs of the same sign (e.g. \"+ox\", \"+x-g\")."
  (when applied
    (let ((s (with-output-to-string (out)
               (let ((sign nil))
                 (dolist (chg applied)
                   (let ((want (if (car chg) #\+ #\-)))
                     (unless (eql sign want)
                       (write-char want out)
                       (setf sign want))
                     (write-char (cdr chg) out)))))))
      (send-reply client (client-nick client) "MODE"
                  (list (client-nick client) s) :force-trailing nil))))

(defun rekey-nick (client new-nick &optional old-nick)
  "Reserve NEW-NICK for CLIENT under the registry lock, releasing OLD-NICK if
given.  Returns NIL if another client already holds NEW-NICK."
  (with-clients-lock
    (let ((existing (gethash new-nick *clients*)))
      (cond
        ((and existing (not (eq existing client))) nil)
        (t (when old-nick (remhash old-nick *clients*))
           (setf (client-nick client) new-nick
                 (gethash new-nick *clients*) client)
           t)))))

(defun perform-nick-change (client new-nick)
  "Re-key CLIENT to NEW-NICK (caller validates it) and broadcast the rename -
with the OLD prefix, captured before the re-key - to CLIENT and everyone
sharing a channel.  A first claim (no old nick yet) is silent.  Returns NIL
when NEW-NICK is held by another client.  Shared by NICK and oper SANICK."
  (let* ((old-nick (client-nick client))
         (old-prefix (and old-nick (client-full-prefix client))))
    (when (rekey-nick client new-nick old-nick)
      (when old-nick
        (broadcast-to-peers client
                            (format-irc-message old-prefix "NICK" (list new-nick))
                            :include-self t))
      t)))

(defun handle-nick (client params)
  "Set or change nickname.  A rename is broadcast to the neighbourhood and echoed
to CLIENT; a first claim is silent (see PERFORM-NICK-CHANGE)."
  (require-params params client "NICK" handle-nick)
  (let ((new-nick (sanitize-string (car params) *max-nick-length*)))
    (cond
      ((or (null new-nick) (not (valid-nick-p new-nick)))
       (send-numeric client *err-erroneousnickname*
                   (list (client-nick* client) (or new-nick "") "Erroneous nickname")))
      ((not (perform-nick-change client new-nick))
       (send-numeric client *err-nicknameinuse*
                     (list (client-nick* client) new-nick "Nickname is already in use")))
      (t
       (try-register client)))))

(defun handle-user (client params)
  (require-params params client "USER" handle-user :min 4)
  (when (client-registered client)
    (send-numeric client *err-alreadyregistered* (list (client-nick client) "Unauthorized command (already registered)"))
    (return-from handle-user))
  (let ((username (sanitize-string (car params) *max-nick-length*)))
    ;; A username containing '@' or '!' would corrupt the nick!user@host
    ;; prefix every other client parses; refuse the connection (like
    ;; mainstream ircds) rather than silently rewriting identity data.
    (unless (valid-username-p username)
      (send-reply client nil "ERROR" (list "Closing Link: Invalid username")
                  :force-trailing t)
      (return-from handle-user 'quit-connection))
    (setf (client-user     client) username
          (client-realname client) (sanitize-string (nth 3 params) *max-realname-length*))
    (try-register client)))

(defun handle-ping (client params)
  (require-params params client "PING" handle-ping)
  (send-reply client nil "PONG" (list *server-name* (car params)) :force-trailing t))

(defun handle-pong (client params)
  "PONG: the client's reply to a server liveness PING.  Receiving any line has
already refreshed CLIENT's activity clock, so this only exists to keep PONG from
drawing ERR_UNKNOWNCOMMAND."
  (declare (ignore client params))
  nil)

(defun handle-join (client params)
  (require-params params client "JOIN" handle-join)
  (let ((nick (client-nick client)))
    (dolist (raw-chan-name (comma-separated-values (car params)))
      (let* ((chan-name (sanitize-string raw-chan-name *max-channel-length*))
             (existing (and chan-name (find-channel chan-name))))
        (cond
          ((or (null chan-name) (not (valid-channel-name-p chan-name)))
           (send-no-such-channel client chan-name))
          ((and (not (and existing (on-channel-p client existing)))
                (>= (length (client-channel-names client)) *max-channels-per-client*))
           (send-numeric client *err-toomanychannels* (list nick chan-name "You have joined too many channels")))
          (t
           (join-channel client chan-name nick)))))))

(defun attach-client-to-channel (client channel nick)
  "Add CLIENT to CHANNEL under the caller-held channel lock."
  (unless (on-channel-p client channel)
    (let ((is-first (zerop (length (channel-member-vector channel)))))
      (setf (channel-member-vector channel)
            (concatenate 'simple-vector (channel-member-vector channel)
                         (vector client)))
      (setf (gethash client (channel-client-set channel)) t)
      (when is-first
        (push client (channel-operators channel)))
      (setf (channel-invites channel)
            (remove-if (lambda (invite) (string= (car invite) nick))
                       (channel-invites channel)))
      t)))

(defun join-channel (client chan-name nick &optional force)
  "Join CHAN-NAME, creating it if new.  Membership in the channel's member
vector and CHAN-NAME in CLIENT-CHANNELS are committed together under the
client lock -> *CHANNELS* table lock -> channel lock (the documented order), so
a concurrent PART/KICK - which detaches under the same client lock - cannot
interleave between the two and strand half of the pair.  Holding the table
lock across the find-or-create also means a concurrent prune cannot remove the
channel between resolving it and attaching.  A client already past its
connection teardown (gone from *CONNECTIONS*) is refused, so an oper SAJOIN
racing a disconnect cannot create a ghost member.  FORCE (operator SAJOIN)
skips the ban / invite-only checks."
  (let ((chan nil)
        (added nil)
        (error-code nil)
        (error-text nil))
    (with-client-lock (client)
      (when (gethash client *connections*)
        (with-channels-lock
          (setf chan (or (gethash chan-name *channels*)
                         (setf (gethash chan-name *channels*)
                               (make-instance 'channel :name chan-name))))
          (with-channel-lock (chan)
            (unless (on-channel-p client chan)
              (when (and (not force) (plusp (length (channel-member-vector chan))))
                (cond
                  ((some (lambda (ban) (user-matches-ban client ban)) (channel-bans chan))
                   (setf error-code *err-bannedfromchan*
                         error-text "Cannot join channel (banned)"))
                  ((member #\i (channel-modes chan))
                   (cleanup-expired-invites chan)
                   (unless (or (some (lambda (inv) (string= (car inv) nick)) (channel-invites chan))
                               (some (lambda (ex) (user-matches-ban client ex)) (channel-invite-exceptions chan)))
                     (setf error-code *err-inviteonlychan*
                           error-text "Cannot join channel (invite-only)")))))
              (unless error-code
                (setf added (attach-client-to-channel client chan nick))
                (when added
                  (pushnew chan-name (client-channels client) :test #'string-equal))))))))
    (cond
      (error-code
       (send-numeric client error-code (list nick chan-name error-text)))
      (added
       (broadcast-to-channel chan
         (format-irc-message (client-full-prefix client) "JOIN" (list chan-name)))
       (send-channel-info client chan nick)))))

(defun send-names (client channel nick)
  "Send CHANNEL's 353 name reply(s) then one 366.  Each nick carries its @/+
prefix, packed into as many 353 lines as the 512-octet limit allows."
  (let* ((name (channel-name channel))
         ;; Nicks budget = 512 minus the framing ":<server> 353 <nick> = <name>
         ;; :<nicks>\r\n", whose fixed punctuation and CRLF come to 13 octets.
         (budget (max 1 (- *max-message-length*
                           (+ (utf8-octet-length *server-name*)
                              (utf8-octet-length nick)
                              (utf8-octet-length name)
                              13))))
         (buf (make-string-output-stream))
         (used 0)
         (any nil))
    (flet ((flush ()
             (send-numeric client *rpl-namreply*
                           (list nick "=" name (get-output-stream-string buf)))
             (setf used 0 any nil)))
      (loop for c across (channel-members channel)
            for cn = (client-nick c)
            for pfx = (cond ((channel-operator-p c channel) #\@)
                            ((has-voice-p c channel) #\+))
            for tlen = (+ (if pfx 1 0) (utf8-octet-length cn))
            do (when (and any (> (+ used 1 tlen) budget))
                 (flush))
               (when any (write-char #\Space buf) (incf used))
               (when pfx (write-char pfx buf))
               (write-string cn buf)
               (incf used tlen)
               (setf any t))
      (when any (flush)))
    (send-numeric client *rpl-endofnames* (list nick name "End of NAMES list"))))

(defun send-current-topic (client nick channel)
  "Send RPL_TOPIC (332) + RPL_TOPICWHOTIME (333).  Caller ensures a topic is set."
  (let ((name (channel-name channel)))
    (send-numeric client *rpl-topic* (list nick name (channel-topic channel)))
    (send-numeric client *rpl-topicwhotime*
                  (list nick name (channel-topic-setter channel)
                        (format nil "~D" (channel-topic-time channel)))
                  :force-trailing nil)))

(defun send-topic-reply (client nick channel)
  "Reply to a TOPIC *query*: RPL_NOTOPIC (331) when no topic is set, otherwise
RPL_TOPIC (332) + RPL_TOPICWHOTIME (333)."
  (if (string= (channel-topic channel) "")
      (send-numeric client *rpl-notopic*
                    (list nick (channel-name channel) "No topic is set"))
      (send-current-topic client nick channel)))

(defun send-channel-info (client channel nick)
  "JOIN reply: the topic only if set (no 331 on join), then the names list."
  (unless (string= (channel-topic channel) "")
    (send-current-topic client nick channel))
  (send-names client channel nick))

(defun handle-names (client params)
  "List members of the named channels.  SEND-NAMES emits its own 366, so only the
unknown-channel branch adds one."
  (let ((nick (client-nick client)))
    (if (null params)
        (send-numeric client *rpl-endofnames* (list nick "*" "End of NAMES list"))
        (dolist (raw (comma-separated-values (car params)))
          (let* ((chan-name (sanitize-string raw *max-channel-length*))
                 (chan (and chan-name (find-channel chan-name))))
            (if chan
                (send-names client chan nick)
                (send-numeric client *rpl-endofnames*
                              (list nick (or chan-name "") "End of NAMES list"))))))))

(defun handle-part (client params)
  (require-params params client "PART" handle-part)
  ;; Hidden gag: a gagged user's PART reason is dropped before broadcast.
  (let ((reason (if (client-gagged client) "" (optional-reason params 1 ""))))
    (dolist (raw-chan-name (comma-separated-values (car params)))
      (let* ((chan-name (sanitize-string raw-chan-name *max-channel-length*))
             (chan (and chan-name (find-channel chan-name))))
        (cond
          ((or (null chan-name) (null chan))
           (send-no-such-channel client chan-name))
          ((not (on-channel-p client chan))
           (send-not-on-channel client chan-name))
          (t
           (part-from-channel client chan chan-name reason)))))))

(defun detach-client-from-channel (client channel)
  "Strip CLIENT from CHANNEL's member/operator/voiced lists and membership set,
under the channel lock, so a leaver keeps no operator or voice."
  (with-channel-lock (channel)
    (setf (channel-member-vector channel) (remove client (channel-member-vector channel) :test #'eq)
          (channel-operators channel)     (remove client (channel-operators channel)     :test #'eq)
          (channel-voiced channel)        (remove client (channel-voiced channel)        :test #'eq))
    (remhash client (channel-client-set channel))))

(defun leave-channel (member channel chan-name message)
  "Broadcast MESSAGE (so MEMBER sees its own departure), then - atomically under
MEMBER's client lock, mirroring JOIN-CHANNEL - detach MEMBER from CHANNEL and
drop CHAN-NAME from its channel list, so a concurrent JOIN cannot interleave
between the two steps and resurrect half of the membership.  Prunes the channel
if now empty.  Shared by PART and KICK."
  (broadcast-to-channel channel message)
  (with-client-lock (member)
    (detach-client-from-channel member channel)
    (setf (client-channels member)
          (remove chan-name (client-channels member) :test #'string-equal)))
  (maybe-prune-empty-channel channel))

(defun part-from-channel (client channel chan-name reason)
  (leave-channel client channel chan-name
                 (format-irc-message (client-full-prefix client) "PART"
                                     (list chan-name reason))))

(defun handle-kick (client params)
  (require-params params client "KICK" handle-kick :min 2)
  (let* ((chan-name (sanitize-string (car params) *max-channel-length*))
         (chan (find-joined-channel client chan-name)))
    (when chan
      (if (channel-operator-p client chan)
          ;; Hidden gag: a gagged kicker's reason text is not broadcast.
          (kick-user-from-channel client chan (cadr params)
                                  (if (client-gagged client)
                                      "Kicked"
                                      (optional-reason params 2 "Kicked")))
          (send-chanop-required client chan-name)))))

(defun kick-user-from-channel (kicker channel target-nick reason)
  (let ((target-client (find-client target-nick)))
    (cond
      ((null target-client)
       (send-no-such-nick kicker target-nick))
      ((not (on-channel-p target-client channel))
       (send-not-on-channel kicker target-nick "They aren't on that channel"))
      (t
       (leave-channel target-client channel (channel-name channel)
                      (format-irc-message (client-full-prefix kicker) "KICK"
                                          (list (channel-name channel) target-nick reason)))))))

(defun handle-invite (client params)
  (require-params params client "INVITE" handle-invite :min 2)
  (let* ((chan-name (sanitize-string (cadr params) *max-channel-length*))
         (chan (find-joined-channel client chan-name)))
    (when chan
      (if (and (member #\i (channel-modes chan))
               (not (channel-operator-p client chan)))
          (send-chanop-required client chan-name)
          (invite-user-to-channel client (car params) chan)))))

(defun invite-user-to-channel (inviter target-nick channel)
  (let ((target-client (find-client target-nick)))
    (cond
      ((null target-client)
       (send-no-such-nick inviter target-nick))
      (t
       (send-numeric inviter *rpl-inviting*
                     (list (client-nick inviter) target-nick (channel-name channel)))
       (send-reply target-client (client-full-prefix inviter) "INVITE"
                   (list target-nick (channel-name channel)) :force-trailing t)
       (with-channel-lock (channel)
         (pushnew (list target-nick *current-time*)
                  (channel-invites channel)
                  :test (lambda (a b) (string= (car a) (car b)))))))))

(defun privmsg-to-channel (client target text nick)
  "Deliver a PRIVMSG to a channel.  External users may write unless +n is set."
  (let ((chan (find-channel target)))
    (cond
      ((null chan)
       (send-no-such-channel client target))
      ((and (not (on-channel-p client chan))
            (member #\n (channel-modes chan)))
       (send-numeric client *err-cannotsendtochan* (list nick target "Cannot send to channel (+n)")))
      ((and (member #\m (channel-modes chan))
            (not (or (channel-operator-p client chan)
                     (has-voice-p client chan))))
       (send-numeric client *err-cannotsendtochan* (list nick target "Cannot send to channel (+m)")))
      (t
       (let ((msg (format-irc-message (client-full-prefix client) "PRIVMSG" (list target text))))
         (loop for member across (channel-members chan)
             unless (eq member client) do (send-raw member msg)))))))

(defun privmsg-to-user (client target text nick)
  "Deliver a PRIVMSG to one user.  A +g target only hears itself, operators, and
ACCEPTed senders; otherwise the sender gets 716/717 and the target 718."
  (let ((target-client (find-client target)))
    (cond
      ((null target-client)
       (send-no-such-nick client target))
      ;; A nick can be reserved by NICK alone, pre-registration; don't deliver
      ;; traffic to a connection that never completed USER.
      ((not (client-registered target-client))
       (send-no-such-nick client target))
      ((and (umode-set-p target-client #\g)
            (not (eq target-client client))
            (not (client-oper-p client))
            (not (member nick (client-accepts target-client) :test #'string-equal)))
       (send-numeric client *rpl-targumodeg*
                     (list nick target "is in +g mode (server-side ignore)"))
       (send-numeric client *rpl-targnotify*
                     (list nick target "has been notified that you messaged them"))
       (send-numeric target-client *rpl-umodegmsg*
                     (list (client-nick target-client) (client-full-prefix client)
                           "is messaging you, and you have umode +g; /ACCEPT to allow")))
      (t
       (send-raw target-client
                 (format-irc-message (client-full-prefix client) "PRIVMSG" (list target text)))
       ;; Tell the sender the target is away (RFC 1459 RPL_AWAY); delivery still
       ;; happens - +g, handled above, is the only thing that blocks delivery.
       ;; A gagged target's away text is withheld (hidden gag: no text leaks).
       (when (and (client-away target-client)
                  (not (eq target-client client))
                  (not (client-gagged target-client)))
         (send-numeric client *rpl-away*
                       (list nick target (client-away target-client))))))))

(defun handle-privmsg (client params)
  "Send a message to each target user/channel.  A gagged client's messages are
dropped with no error, so it never learns it is gagged."
  (when (client-gagged client)
    (return-from handle-privmsg))
  (cond
    ((null params)
     (send-numeric client *err-norecipient* (list (client-nick client) "No recipient given (PRIVMSG)")))
    ((or (null (cdr params)) (string= (cadr params) ""))
     (send-numeric client *err-notexttosend* (list (client-nick client) "No text to send")))
    (t
     (let ((text (sanitize-string (cadr params) *max-text-length*))
           (nick (client-nick client)))
       (dolist (raw-target (comma-separated-values (car params)))
         ;; TARGET is a channel or a nick; cap at the larger limit (channel).
         ;; Truncating at 50 can never forge a shorter real nick (those are <= 30).
         (let ((target (sanitize-string raw-target *max-channel-length*)))
           (cond
             ((or (null target) (string= target ""))
              (send-no-such-nick client target))
             ((char= (char target 0) #\#)
              (privmsg-to-channel client target text nick))
             (t
              (privmsg-to-user client target text nick)))))))))

(defun handle-accept (client params)
  "Maintain the +g allow list enforced in PRIVMSG-TO-USER: nicks are added,
'-nick' removes, ACCEPT * lists.  A user command, not operator-only."
  (let ((nick (client-nick client)))
    (cond
      ((null params)
       (send-needmoreparams client "ACCEPT"))
      ((string= (car params) "*")
       (when (client-accepts client)
         (send-numeric client *rpl-acceptlist*
                       (list nick (format nil "~{~A~^ ~}" (client-accepts client)))))
       (send-numeric client *rpl-endofaccept* (list nick "End of /ACCEPT list")))
      (t
       (dolist (entry (comma-separated-values (car params)))
         (if (and (plusp (length entry)) (char= (char entry 0) #\-))
             ;; REMOVE, not DELETE: PRIVMSG-TO-USER reads this list lock-free
             ;; from other threads, so it must be copy-on-write like UMODES.
             (setf (client-accepts client)
                   (remove (subseq entry 1) (client-accepts client) :test #'string-equal))
             (pushnew entry (client-accepts client) :test #'string-equal)))))))

(defun handle-away (client params)
  "AWAY [:message]: set or clear the away marker.  An absent or empty message
clears it (RPL_UNAWAY 305); otherwise it is set (RPL_NOWAWAY 306) and surfaced in
WHO/WHOIS and as RPL_AWAY (301) to anyone who messages the user."
  (let ((msg (and params (sanitize-string (car params) *max-reason-length*)))
        (nick (client-nick client)))
    (cond
      ((or (null msg) (string= msg ""))
       (setf (client-away client) nil)
       (send-numeric client *rpl-unaway*
                     (list nick "You are no longer marked as being away")))
      (t
       (setf (client-away client) msg)
       (send-numeric client *rpl-nowaway*
                     (list nick "You have been marked as being away"))))))

(defun handle-topic (client params)
  (require-params params client "TOPIC" handle-topic)
  (let* ((nick (client-nick client))
         (chan-name (sanitize-string (car params) *max-channel-length*))
         (chan (find-joined-channel client chan-name)))
    (when chan
      (cond
        ((null (cdr params))
         (send-topic-reply client nick chan))
        ((and (member #\t (channel-modes chan))
              (not (channel-operator-p client chan)))
         (send-chanop-required client chan-name))
        (t
         (let ((new-topic (sanitize-string (cadr params) *max-topic-length*)))
           (cond
             ;; Hidden gag: echo the change to the setter alone - the channel
             ;; topic does not change and nobody else sees anything.
             ((client-gagged client)
              (send-raw client
                        (format-irc-message (client-full-prefix client) "TOPIC"
                                            (list chan-name new-topic))))
             (t
              (with-channel-lock (chan)
                (setf (channel-topic chan) new-topic
                      (channel-topic-setter chan) (client-full-prefix client)
                      (channel-topic-time chan) (universal-to-unix *current-time*)))
              (broadcast-to-channel chan
                (format-irc-message (client-full-prefix client) "TOPIC"
                                    (list chan-name new-topic)))))))))))

(defun mode-list-query-p (mode-string)
  "True if MODE-STRING is only b/e/I letters with no +/-: a read-only list query,
readable by any user."
  (and (stringp mode-string)
       (plusp (length mode-string))
       (every (lambda (c) (find c "beI")) mode-string)))

(defun send-mode-lists (client chan target nick mode-string)
  "Emit the requested b/e/I lists for CHAN and their terminators (read-only)."
  (macrolet ((emit (accessor item-rpl end-rpl end-text)
               `(progn
                  (dolist (entry (,accessor chan))
                    (send-numeric client ,item-rpl (list nick target entry)))
                  (send-numeric client ,end-rpl (list nick target ,end-text)))))
    (loop for c across mode-string do
      (case c
        (#\b (emit channel-bans *rpl-banlist* *rpl-endofbanlist*
                   "End of channel ban list"))
        (#\e (emit channel-ban-exceptions *rpl-exceptlist* *rpl-endofexceptlist*
                   "End of channel ban exception list"))
        (#\I (emit channel-invite-exceptions *rpl-invitelist* *rpl-endofinvitelist*
                   "End of channel invite exception list"))))))

(defun apply-channel-modes (client chan target nick mode-changes args)
  "Apply MODE-CHANGES to CHAN, consuming ARGS for the parameterised modes
(o v b e I) and broadcasting each accepted change.  The letters handled here are
the source of truth advertised by *ISUPPORT-CHANMODES* / *MYINFO-CHANMODES*."
  (let ((adding t))
    (flet ((need-more ()
             (send-needmoreparams client "MODE"))
           (no-such (n)
             (send-no-such-nick client n)))
      (macrolet
          ((flag-mode (ch place)
             `(when (with-channel-lock (chan)
                      (toggle-membership adding ,ch ,place))
                (broadcast-channel-mode client chan target
                                        (list (mode-flag-string adding ,ch)))))
           (member-mode (ch place)
             `(let ((mnick (pop args)))
                (if (null mnick)
                    (need-more)
                    (let ((mc (find-client mnick)))
                      (if (null mc)
                          (no-such mnick)
                          (let ((changed (with-channel-lock (chan)
                                           (if (on-channel-p mc chan)
                                               (toggle-membership adding mc ,place)
                                               :not-on-channel))))
                            (cond
                              ((eq changed :not-on-channel)
                               (no-such mnick))
                              (changed
                               (broadcast-channel-mode
                                client chan target
                                (list (mode-flag-string adding ,ch) mnick))))))))))
           (list-mode (ch place)
             `(let ((raw (pop args)))
                (if (null raw)
                    (send-mode-lists client chan target nick (string ,ch))
                    (let ((mask (sanitize-string raw *max-mask-length*)))
                      (if (or (null mask) (string= mask ""))
                          (need-more)
                          (when (with-channel-lock (chan)
                                  (toggle-membership adding mask ,place
                                                     :test #'string-equal))
                            (broadcast-channel-mode
                             client chan target
                             (list (mode-flag-string adding ,ch) mask)))))))))
        (loop for ch across mode-changes do
          (case ch
            (#\+ (setf adding t))
            (#\- (setf adding nil))
            (#\o (member-mode #\o (channel-operators chan)))
            (#\v (member-mode #\v (channel-voiced chan)))
            (#\t (flag-mode #\t (channel-modes chan)))
            (#\m (flag-mode #\m (channel-modes chan)))
            (#\n (flag-mode #\n (channel-modes chan)))
            (#\i (flag-mode #\i (channel-modes chan)))
            (#\b (list-mode #\b (channel-bans chan)))
            (#\e (list-mode #\e (channel-ban-exceptions chan)))
            (#\I (list-mode #\I (channel-invite-exceptions chan)))))))))

(defun handle-channel-mode (client params target nick)
  "Dispatch a channel-target MODE: full query, any-user list query, or the
operator-gated mutation path."
  (let ((chan (find-channel target)))
    (cond
      ((null chan)
       (send-no-such-channel client target))
      ((null (cdr params))
       (send-numeric client *rpl-channelmodeis*
                     (list nick target (format nil "+~{~A~}" (channel-modes chan))))
       (send-numeric client *rpl-creationtime*
                     (list nick target (format nil "~D" (channel-creation-time chan)))
                     :force-trailing nil))
      ;; List queries (MODE #c b/e/I) are read-only, so any user may run them.
      ((and (null (cddr params)) (mode-list-query-p (cadr params)))
       (send-mode-lists client chan target nick (cadr params)))
      ((not (on-channel-p client chan))
       (send-not-on-channel client target))
      ((not (channel-operator-p client chan))
       (send-chanop-required client target))
      (t
       (apply-channel-modes client chan target nick (cadr params) (cddr params))))))

(defun handle-user-mode (client params target nick)
  "Handle a user-target MODE: a user may only query or change their own modes."
  (let ((tc (find-client target)))
    (cond
      ((null tc)
       (send-no-such-nick client target))
      ((not (eq tc client))
       (send-numeric client *err-usersdontmatch*
                   (list nick "Cannot change mode for other users")))
      ((null (cdr params))
       (send-numeric client *rpl-umodeis* (list nick (umode-string client))))
      (t
       (broadcast-umode-change client (apply-user-modes client (cadr params)))))))

(defun handle-mode (client params)
  "Dispatch MODE to channel-mode or user-mode handling."
  (let ((nick (client-nick client))
        (target (car params)))
    (cond
      ((null params)
       (send-needmoreparams client "MODE"))
      ((or (null target) (string= target ""))
       (send-no-such-nick client target))
      ((char= (char target 0) #\#)
       (handle-channel-mode client params target nick))
      (t
       (handle-user-mode client params target nick)))))

(defun handle-whois (client params)
  (let* ((nick (client-nick client))
         (target (and params (car params)))
         (target-client (and target (find-client target))))
    (cond
      ((null params)
       (send-needmoreparams client "WHOIS"))
      ((null target-client)
       (send-no-such-nick client target))
      (t
       ;; USER/REALNAME are NIL for a half-registered nick (NICK sent, USER
       ;; not); a bare NIL here would error in FORMAT-IRC-MESSAGE and kill the
       ;; *asker's* connection.
       (send-numeric client *rpl-whoisuser*
                     (list nick target
                           (or (client-user target-client) "*")
                           (client-host-display target-client)
                           "*"
                           (or (client-realname target-client) "")))
       (send-numeric client *rpl-whoisserver*
                     (list nick target *server-name* *server-version*))
       ;; Hidden gag: a gagged user's away text is not shown in WHOIS either.
       (when (and (client-away target-client)
                  (not (client-gagged target-client)))
         (send-numeric client *rpl-away*
                       (list nick target (client-away target-client))))
       (send-numeric client *rpl-endofwhois*
                     (list nick target "End of /WHOIS list"))))))

(defun who-flags (target-client channel)
  "Build the WHO flag field for TARGET-CLIENT: \"G\" when away else \"H\", plus
\"@\"/\"+\" for channel operator/voiced status when CHANNEL is given."
  (let ((presence (if (client-away target-client) "G" "H")))
    (cond ((null channel) presence)
          ((channel-operator-p target-client channel) (concatenate 'string presence "@"))
          ((has-voice-p target-client channel) (concatenate 'string presence "+"))
          (t presence))))

(defun send-who-reply (client target-client channel channel-label nick)
  "Send a single RPL_WHOREPLY (352) line describing TARGET-CLIENT."
  ;; <client> <channel> <user> <host> <server> <nick> <flags> :<hopcount> <realname>
  (send-numeric client *rpl-whoreply*
              (list nick
                    channel-label
                    (or (client-user target-client) "*")
                    (client-host-display target-client)
                    *server-name*
                    (or (client-nick target-client) "*")
                    (who-flags target-client channel)
                    (format nil "0 ~A" (or (client-realname target-client) "")))))

(defun handle-who (client params)
  "WHO for a channel or nick; always closes with RPL_ENDOFWHO (315)."
  (let* ((nick (client-nick client))
         (mask (and params (plusp (length (car params))) (car params))))
    (cond
      ((null mask))                                ; bare WHO: terminator only
      ((char= (char mask 0) #\#)                   ; WHO #channel
       (let ((chan (find-channel mask)))
         (when chan
           (loop for member across (channel-members chan)
                 do (send-who-reply client member chan mask nick)))))
      (t                                           ; WHO <nick>
       (let ((target (find-client mask)))
         (when target
           (send-who-reply client target nil "*" nick)))))
    (send-numeric client *rpl-endofwho* (list nick (or mask "*") "End of /WHO list"))))

(defun handle-quit (client params)
  (let ((reason (optional-reason params 0 "Client Quit")))
    ;; Hidden gag: peers see a generic quit; the ERROR echo below (which only
    ;; the quitter sees) still carries the requested reason.
    (setf (client-quit-message client)
          (if (client-gagged client)
              "Quit: Client Quit"
              (format nil "Quit: ~A" reason)))
    (send-reply client nil "ERROR" (list (format nil "Closing Link: ~A (~A)" (client-host-display client) reason)) :force-trailing t)
    'quit-connection))

(defun detach-from-channels (client names)
  "Detach CLIENT from each channel in NAMES, pruning emptied channels."
  (dolist (chan-name names)
    (let ((chan (find-channel chan-name)))
      (when chan
        (detach-client-from-channel client chan)
        (maybe-prune-empty-channel chan)))))

(defun cleanup-client-connection (client)
  "Gracefully remove CLIENT from every channel and from the global registry,
broadcasting a single QUIT to each user who still shares a channel with it."
  (let ((nick (client-nick client)))
    (when nick
      (let ((quit-msg (format-irc-message (client-full-prefix client) "QUIT"
                                          (list (client-quit-message client))))
            (names (client-channel-names client)))
        ;; Detach from (and prune) every channel first, so the departing client
        ;; is excluded from its own QUIT, then notify the remaining neighbours.
        (detach-from-channels client names)
        (broadcast-to-peers client quit-msg)
        (with-clients-lock
          ;; Only drop the entry if it still points at us; a reconnect under
          ;; the same nick may already have replaced it.
          (when (eq (gethash nick *clients*) client)
            (remhash nick *clients*)))
        ;; An oper SAJOIN can race this teardown.  JOIN-CHANNEL refuses clients
        ;; the runner has already pulled from *CONNECTIONS* (which happens
        ;; before we are called), so at most a join that pre-dates that removal
        ;; can still land - sweep until the channel list stays empty.  Such
        ;; late channels get no QUIT echo; their members only saw the JOIN.
        (loop
          (with-client-lock (client)
            (setf (client-channels client)
                  (set-difference (client-channels client) names
                                  :test #'string-equal)))
          (setf names (client-channel-names client))
          (when (null names) (return))
          (detach-from-channels client names))))))

(defun handle-cap (client params)
  "Handle CAP negotiation. This server supports no capabilities; REQ is always NAK'd."
  (when params
    (let ((subcmd (string-upcase (car params))))
      (cond
        ((string= subcmd "LS")
         (send-reply client *server-name* "CAP" (list "*" "LS" "") :force-trailing t))
        ((string= subcmd "REQ")
         (send-reply client *server-name* "CAP"
                     (list "*" "NAK" (if (cdr params) (cadr params) "")) :force-trailing t))))))

;; --- operator commands -----------------------------------------------------

(defun require-oper (client)
  "T if CLIENT is an operator; else send ERR_NOPRIVILEGES and return NIL."
  (or (client-oper-p client)
      (progn
        (send-numeric client *err-noprivileges*
                    (list (client-nick* client)
                          "Permission Denied - you're not an IRC operator"))
        nil)))

(defmacro define-oper-command (name command min &body body)
  "Define oper-only handler NAME for COMMAND.  BODY runs - with CLIENT, PARAMS and
NICK bound - only after the MIN-param and operator guards pass.  A leading string
in BODY becomes its docstring."
  (let ((doc (when (stringp (car body)) (list (pop body)))))
    `(defun ,name (client params)
       ,@doc
       (let ((nick (client-nick client)))
         (cond
           ((< (length params) ,min) (send-needmoreparams client ,command))
           ((not (require-oper client)))
           (t ,@body))))))

(defun handle-oper (client params)
  "OPER <name> <password>: on a credential match, grant umode +o and announce it."
  (let ((nick (client-nick client)))
    (cond
      ((< (length params) 2)
       (send-needmoreparams client "OPER"))
      (t
       (let ((entry (assoc (car params) *oper-credentials* :test #'string=)))
         (cond
           ;; Constant-time compare: STRING= exits at the first mismatch, which
           ;; is a timing oracle on the password prefix.
           ((and entry (constant-time-string= (cdr entry) (cadr params)))
            (pushnew #\o (client-umodes client))
            (send-numeric client *rpl-youreoper* (list nick "You are now an IRC operator"))
            (broadcast-umode-change client (list (cons t #\o)))
            (log-security (format nil "OPER granted to ~A (~A)" nick (client-full-prefix client))))
           (t
            (send-numeric client *err-passwdmismatch* (list nick "Password incorrect"))
            (log-security (format nil "OPER failed for name ~S from ~A"
                                  (car params) (client-host client))))))))))

(define-oper-command handle-kill "KILL" 1
  "KILL <nick> [reason]: forced disconnect.  Closing the socket unwinds the reader
through CLEANUP-CLIENT-CONNECTION, which broadcasts the QUIT-MESSAGE set here."
  (let* ((target-nick (car params))
         (reason (optional-reason params 1 "Killed"))
         (target (find-client target-nick)))
    (cond
      ((null target)
       (send-no-such-nick client target-nick))
      (t
       (log-security (format nil "KILL ~A by ~A (~A)" target-nick nick reason))
       (setf (client-quit-message target) (format nil "Killed by ~A (~A)" nick reason))
       (send-reply target nil "ERROR"
                   (list (format nil "Closing Link: ~A (Killed (~A))" nick reason))
                   :force-trailing t)
       (close-client-io target)))))

(define-oper-command handle-zline "ZLINE" 1
  "ZLINE <ip-mask> [reason]: IP ban.  Records the glob mask and immediately
disconnects every connected client whose real host matches."
  (let ((mask (sanitize-string (car params) *max-mask-length*))
        (reason (optional-reason params 1 "Z-lined")))
    (cond
      ((or (null mask) (string= mask ""))
       (send-needmoreparams client "ZLINE"))
      (t
       (add-zline mask reason)
       (log-security (format nil "ZLINE ~A by ~A (~A)" mask nick reason))
       (send-server-notice client nick
                           (format nil "Added Z-line for ~A: ~A" mask reason))
       (dolist (c (active-clients))
         (when (wildcard-match mask (client-host c))
           (setf (client-quit-message c) (format nil "Z-lined: ~A" reason))
           (close-client-io c)))))))

(define-oper-command handle-gag "GAG" 1
  "GAG <nick> [ON|OFF] (default ON): silent gag toggle; the user is never told."
  (let ((target (find-client (car params)))
        (on (not (and (cdr params) (string-equal (cadr params) "OFF")))))
    (cond
      ((null target)
       (send-no-such-nick client (car params)))
      (t
       (setf (client-gagged target) on)
       (log-security (format nil "GAG ~A ~A by ~A"
                             (client-nick target) (if on "ON" "OFF") nick))
       (send-server-notice client nick
                           (format nil "~A is now ~Agagged"
                                   (client-nick target) (if on "" "un")))))))

(define-oper-command handle-sajoin "SAJOIN" 2
  "SAJOIN <nick> <channel>: forced join, bypassing ban and invite-only checks."
  (let ((target (find-client (car params)))
        (chan-name (sanitize-string (cadr params) *max-channel-length*)))
    (cond
      ((null target)
       (send-no-such-nick client (car params)))
      ((or (null chan-name) (not (valid-channel-name-p chan-name)))
       (send-no-such-channel client chan-name))
      (t
       (let ((tnick (client-nick target)))
         (join-channel target chan-name tnick t)
         (log-security (format nil "SAJOIN ~A to ~A by ~A" tnick chan-name nick)))))))

(define-oper-command handle-sapart "SAPART" 2
  "SAPART <nick> <channel>: forced part."
  (let* ((target (find-client (car params)))
         (chan-name (sanitize-string (cadr params) *max-channel-length*))
         (chan (and chan-name (find-channel chan-name))))
    (cond
      ((null target)
       (send-no-such-nick client (car params)))
      ((null chan)
       (send-no-such-channel client chan-name))
      ((not (on-channel-p target chan))
       (send-not-on-channel client chan-name "They aren't on that channel"))
      (t
       (part-from-channel target chan chan-name "Forced part")
       (log-security (format nil "SAPART ~A from ~A by ~A"
                             (client-nick target) chan-name nick))))))

(define-oper-command handle-samode "SAMODE" 2
  "SAMODE <channel> <modes> [args]: channel MODE bypassing the chanop check."
  (let* ((target (car params))
         (chan (find-channel target)))
    (cond
      ((null chan)
       (send-no-such-channel client target))
      (t
       (apply-channel-modes client chan target nick (cadr params) (cddr params))
       (log-security (format nil "SAMODE ~A ~{~A~^ ~} by ~A"
                             target (cdr params) nick))))))

(define-oper-command handle-sanick "SANICK" 2
  "SANICK <nick> <newnick>: forcibly rename a user.  Exactly like a self-issued
NICK: the registry is re-keyed and the rename is broadcast (old prefix) to the
target and its channel neighbourhood."
  (let ((target (find-client (car params)))
        (new-nick (sanitize-string (cadr params) *max-nick-length*)))
    (cond
      ((null target)
       (send-no-such-nick client (car params)))
      ((or (null new-nick) (not (valid-nick-p new-nick)))
       (send-numeric client *err-erroneousnickname*
                     (list nick (or new-nick "") "Erroneous nickname")))
      ((not (perform-nick-change target new-nick))
       (send-numeric client *err-nicknameinuse*
                     (list nick new-nick "Nickname is already in use")))
      (t
       (log-security (format nil "SANICK ~A -> ~A by ~A" (car params) new-nick nick))))))

(define-oper-command handle-chghost "CHGHOST" 2
  "CHGHOST <nick> <host>: set the host shown for a user (a vhost).  Stored in
the CLOAK slot, so it appears in every later prefix/WHO/WHOIS and bans match it
via the cloak arm of USER-MATCHES-BAN; the real host (logs, Z-lines) is
unchanged.  Survives the user's MODE -x/+x toggle (the +x handler only computes
a cloak when none is stored).  Display requires +x, which is on by default."
  (let ((target (find-client (car params)))
        (new-host (sanitize-string (cadr params) *max-mask-length*)))
    (cond
      ((null target)
       (send-no-such-nick client (car params)))
      ((not (valid-vhost-p new-host))
       (send-server-notice client nick
                           "CHGHOST: invalid host (1-64 chars of [A-Za-z0-9.-], starting alphanumeric)"))
      (t
       (setf (client-cloak target) new-host)
       (log-security (format nil "CHGHOST ~A -> ~A by ~A"
                             (client-nick target) new-host nick))
       (send-server-notice client nick
                           (format nil "~A's visible host is now ~A~A"
                                   (client-nick target) new-host
                                   (if (umode-set-p target #\x)
                                       ""
                                       " (they have -x set: not shown until they set +x)")))))))

;; --- command dispatch ------------------------------------------------------

(defvar *commands* (make-hash-table :test 'equal :size 32)
  "Uppercase command -> (HANDLER . EARLY-P).  EARLY-P commands run before
registration; param and operator guards live in the handlers, not here.")

(defmacro define-commands (&body rows)
  "Register each (NAME HANDLER &optional EARLY) row in *COMMANDS*."
  `(progn
     ,@(loop for (name handler early) in rows
             collect `(setf (gethash ,name *commands*) (cons #',handler ,early)))))

(define-commands
  ;; Accepted before registration.
  ("NICK" handle-nick t)   ("USER" handle-user t)   ("PING" handle-ping t)
  ("PONG" handle-pong t)   ("CAP" handle-cap t)     ("QUIT" handle-quit t)
  ;; Registered users.
  ("JOIN" handle-join)     ("PART" handle-part)     ("KICK" handle-kick)
  ("INVITE" handle-invite) ("PRIVMSG" handle-privmsg) ("MODE" handle-mode)
  ("TOPIC" handle-topic)   ("WHOIS" handle-whois)   ("WHO" handle-who)
  ("NAMES" handle-names)   ("ACCEPT" handle-accept) ("AWAY" handle-away)
  ("OPER" handle-oper)
  ;; Operators.
  ("KILL" handle-kill)     ("ZLINE" handle-zline)   ("GAG" handle-gag)
  ("SAJOIN" handle-sajoin) ("SAPART" handle-sapart) ("SAMODE" handle-samode)
  ("SANICK" handle-sanick) ("CHGHOST" handle-chghost))

(defun handle-command (client cmd params)
  "Route CMD via *COMMANDS*.  EARLY commands run before registration, others after.
An unknown command draws 421 once registered, else is ignored.  Returns the
handler's value so QUIT's 'QUIT-CONNECTION propagates."
  (let ((entry (gethash cmd *commands*)))
    (cond
      ((and entry (or (cdr entry) (client-registered client)))
       (funcall (car entry) client params))
      ((client-registered client)
       (send-numeric client *err-unknowncommand*
                   (list (client-nick* client) cmd "Unknown command"))))))
