(in-package #:sbcl-ircd)

(defvar *server-listener* nil)
(defvar *listener-thread* nil)
(defvar *cleanup-thread* nil)
(defvar *server-state-lock* (make-mutex :name "server-state-lock"))
(defvar *server-running* nil)
(defvar *server-port* *default-port*)
(defvar *server-host* *default-host*)
(defparameter *writer-pool-size* 4 "Number of writer threads for async output")
(defvar *writer-pool* nil "List of writer threads.")

(defun join-thread-if-needed (thread &key (timeout 2))
  "Join THREAD unless it is NIL or the current thread."
  (when (and thread (not (eq thread sb-thread:*current-thread*)))
    (handler-case
        (join-thread thread :timeout timeout :default nil)
      (error () nil))))

(defun flush-client-queue (client)
  "Drain CLIENT's queue to its stream under WRITE-MUTEX, which serialises a
client's stream writes without blocking SEND-RAW (that only enqueues).  Each
batch runs under a *WRITE-DEADLINE* deadline: a peer whose TCP buffer stays
full that long is dead or too slow for its inflow, and is dropped HERE - so a
stalled socket can never pin one of the shared writer threads."
  (with-mutex ((client-write-mutex client))
    (loop
      (let ((queue (client-message-queue client))
            (wrote nil))
        (handler-case
            (sb-sys:with-deadline (:seconds *write-deadline*)
              (let ((stream (client-stream client)))
                (loop
                  (multiple-value-bind (msg present-p) (sb-concurrency:dequeue queue)
                    (unless present-p (return))
                    (setf wrote t)
                    (write-string msg stream)))
                (when wrote
                  ;; FINISH-OUTPUT drains the buffer; FORCE-OUTPUT only starts it.
                  (finish-output stream))))
          (sb-sys:deadline-timeout ()
            ;; Closing the socket unblocks the pending write immediately (this
            ;; writer is free again) and the reader thread runs the cleanup.
            (log-info (format nil "Dropping client with stalled output: ~A"
                              (client-log-name client)))
            (setf (client-quit-message client) "Output timeout (client too slow)")
            (close-client-io client)
            (return-from flush-client-queue nil))
          (error ()
            ;; Stream is gone - the reader thread will clean up.
            (return-from flush-client-queue nil)))
        (cond
          (wrote)                       ; wrote something: loop for more
          (t
           ;; Queue empty.  Clear the flag and re-check; if a producer
           ;; raced us, try to grab ownership again, otherwise let the
           ;; new mailbox entry start a fresh flush.
           (setf (slot-value client 'write-queued-p) nil)
           (cond
             ((sb-concurrency:queue-empty-p queue)
              (return-from flush-client-queue t))
             ((null (sb-ext:compare-and-swap
                     (slot-value client 'write-queued-p) nil t))
              ;; Re-acquired ownership; loop to drain new messages.
              )
             (t
              ;; Another producer already pushed a fresh mailbox entry; a
              ;; different writer will pick it up.
              (return-from flush-client-queue t)))))))))

(defvar *writer-shutdown-sentinel* '#:writer-shutdown
  "Object sent through the mailbox to ask a writer thread to exit.")

(defun writer-thread-loop ()
  "Writer thread main loop: block on the lock-free mailbox until a client
needs flushing, or until a shutdown sentinel arrives."
  (loop
    (let ((message (sb-concurrency:receive-message *ready-mailbox*)))
      (cond
        ((eq message *writer-shutdown-sentinel*) (return))
        ((null message) (return))            ; defensive
        (t (flush-client-queue message))))))

(defun ip-vector-to-string (vec)
  (if (and (vectorp vec) (= (length vec) 4))
      (format nil "~D.~D.~D.~D" (aref vec 0) (aref vec 1) (aref vec 2) (aref vec 3))
      "unknown"))

(defun make-client-stream (socket)
  "UTF-8 character stream for SOCKET.  :FULL buffering, not :LINE - IRC lines end
in CRLF, so :LINE would flush per message and defeat the writer pool's batching.
Every flush path ends in FINISH-OUTPUT, so correctness is unchanged."
  (socket-make-stream socket
                       :input t
                       :output t
                       :buffering :full
                       :element-type 'character
                       :external-format :utf-8))

;; --- PROXY protocol v1 (real client IPs behind stunnel) ---------------------

(defun valid-forwarded-ip-p (ip)
  "Syntactic check on a PROXY-forwarded source address: a dotted-quad IPv4
literal or a plausible IPv6 literal (hex digits, ':', '.')."
  (and (stringp ip)
       (<= 1 (length ip) 45)
       (or (and (ipv4-octets ip) t)
           (and (find #\: ip)
                (every (lambda (c)
                         (or (ascii-digit-p c)
                             (char= c #\:)
                             (char= c #\.)
                             (find (char-downcase c) "abcdef")))
                       ip)))))

(defun parse-proxy-v1 (line)
  "Parse a HAProxy PROXY protocol v1 header LINE (trailing CR tolerated, as
READ-LINE leaves it).  Returns the forwarded source IP string, :UNKNOWN for a
'PROXY UNKNOWN' header (keep the socket peer address), or NIL when LINE is not
a well-formed PROXY header."
  (when (stringp line)
    (let* ((end (if (and (plusp (length line))
                         (char= (char line (1- (length line))) #\Return))
                    (1- (length line))
                    (length line)))
           (line (subseq line 0 end)))
      ;; Spec: a v1 header is at most 107 octets including CRLF.
      (when (and (<= 8 (length line) 105)
                 (string= "PROXY " line :end2 6))
        (let ((parts (split-string #\Space line)))
          (cond
            ((string= (second parts) "UNKNOWN") :unknown)
            ((and (= (length parts) 6)
                  (member (second parts) '("TCP4" "TCP6") :test #'string=)
                  (valid-forwarded-ip-p (third parts)))
             (third parts))))))))

(defun read-proxy-header (client stream)
  "When CLIENT connected from a *PROXY-PROTOCOL-SOURCES* address, consume the
REQUIRED PROXY v1 header and rebind the client's host and cloak to the
forwarded source address, re-checking Z-lines and the per-IP rate limit
against it (the accept-time checks only saw the proxy's address).  Returns NIL
when the connection must be dropped.  Runs in the client's own reader thread
before any command is processed, so the HOST/CLOAK writes are owner-thread
mutations and nothing has been broadcast yet."
  (if (not (member (client-host client) *proxy-protocol-sources* :test #'string=))
      t
      (let* ((line (read-line stream nil nil))
             (ip (and line (parse-proxy-v1 line))))
        (cond
          ((null ip)
           (log-security (format nil "Dropping connection from ~A: missing or malformed PROXY header"
                                 (client-host client)))
           nil)
          ((eq ip :unknown) t)
          ((zline-match ip)
           (log-security (format nil "Connection rejected: Z-lined IP ~A (via PROXY)" ip))
           nil)
          ((not (check-ip-rate-limit ip))
           (log-security (format nil "Connection rejected: Rate limit exceeded from ~A (via PROXY)" ip))
           nil)
          (t
           (log-info (format nil "PROXY: connection from ~A is really ~A"
                             (client-host client) ip))
           (setf (client-host client) ip
                 (client-cloak client) (compute-cloak ip))
           t)))))

(defun connection-runner (client)
  "Per-connection reader loop: read, validate, dispatch; clean up on exit."
  (let ((stream (client-stream client)))
    (unwind-protect
        (handler-case
            (when (read-proxy-header client stream)
              (loop
              (let ((line (read-line stream nil nil)))
                (cond
                  ((null line)
                   (return))
                  ((not (valid-irc-message-p line))
                   (log-warning (format nil "Invalid or too-long message from ~A: ~A octets"
                                        (client-log-name client)
                                        (irc-message-octet-length line)))
                   (return))
                  (t
                   ;; Fakelag: when over the per-second budget, stall this reader
                   ;; until the window rolls over rather than dropping the client.
                   ;; A flooder is throttled by TCP backpressure; a brief
                   ;; legitimate burst is merely delayed.  Bail on shutdown so the
                   ;; thread can still join.
                   (loop until (check-client-message-rate client)
                         while *server-running*
                         do (sleep 0.05))
                   (update-client-activity client)
                   (let ((parsed (parse-irc-message line)))
                     (when parsed
                       (destructuring-bind (prefix cmd params) parsed
                         (declare (ignore prefix))
                         (when (eq (handle-command client cmd params) 'quit-connection)
                           (return))))))))))
          (sb-bsd-sockets:socket-error ()
            ;; The remote side closed the socket or we did during shutdown;
            ;; the unwind clauses below take care of bookkeeping.
            nil)
          (stream-error () nil)         ; our own socket-close races read-line
          (error (e)
            ;; Shutdown closes the fd under read-line ("Bad file descriptor"):
            ;; expected, not logged.
            (when *server-running*
              (log-error (format nil "Connection error on client ~A: ~A"
                                 (client-log-name client) e)))))
      ;; Leave *CONNECTIONS* FIRST: JOIN-CHANNEL refuses clients that are no
      ;; longer in it, so an oper SAJOIN racing this teardown cannot attach a
      ;; dying client to a channel after the cleanup sweep has passed.
      (remove-active-client client)
      (cleanup-client-connection client)
      (decrement-connection-count)
      (close-client-io client))))

(defun listener-loop (listener-socket)
  "Accepts incoming client connections in a continuous loop until shutdown."
  (handler-case
      (loop while *server-running* do
        (handler-case
            (let ((client-socket (socket-accept listener-socket)))
              (multiple-value-bind (peer-ip peer-port) (socket-peername client-socket)
                (let ((ip-str (ip-vector-to-string peer-ip)))
                  (cond
                    ((not (check-connection-limit))
                     (log-security (format nil "Connection rejected: Max connections reached from ~A:~A"
                                           ip-str peer-port))
                     (socket-close client-socket))
                    ;; A PROXY source (stunnel) multiplexes many users over one
                    ;; peer address - rate-limiting it here would throttle ALL
                    ;; TLS users as one.  Its connections are limited per real
                    ;; IP in READ-PROXY-HEADER instead.
                    ((and (not (member ip-str *proxy-protocol-sources* :test #'string=))
                          (not (check-ip-rate-limit ip-str)))
                     (log-security (format nil "Connection rejected: Rate limit exceeded from ~A:~A"
                                           ip-str peer-port))
                     (socket-close client-socket))
                    ((zline-match ip-str)
                     (log-security (format nil "Connection rejected: Z-lined IP ~A:~A"
                                           ip-str peer-port))
                     (socket-close client-socket))
                    (t
                     (spawn-client client-socket ip-str peer-port))))))
          (sb-bsd-sockets:socket-error (e)
            ;; STOP-SERVER closes the listener which makes accept(2) signal
            ;; SOCKET-ERROR; only log when we are still meant to be running.
            (when *server-running*
              (log-error (format nil "Accept error: ~A" e))
              (sleep 0.1)))
          (error (e)
            (when *server-running*
              (log-error (format nil "Accept error: ~A" e))
              (sleep 0.1)))))
    (error (e)
      (log-error (format nil "Listener thread crashed: ~A" e)))))

(defun spawn-client (client-socket ip-str peer-port)
  "Wrap CLIENT-SOCKET in a CLIENT object, register it, and start its thread."
  (let ((client nil)
        (registered nil))
    (handler-case
        (let* ((stream (make-client-stream client-socket))
               (new-client (make-instance 'client
                                          :socket client-socket
                                          :stream stream
                                          :host ip-str)))
          (setf client new-client)
          ;; Cloak before the client can JOIN or message, so the real host is
          ;; never broadcast unless the user explicitly opts out with MODE -x.
          (setf (client-cloak client) (compute-cloak ip-str))
          (pushnew #\x (client-umodes client))
          (add-active-client client)
          (increment-connection-count)
          (setf registered t)
          (log-info (format nil "Accepted connection from ~A:~A (Total: ~A)"
                            ip-str peer-port *connection-count*))
          (setf (client-thread client)
                (make-thread (lambda () (connection-runner client))
                             :name (format nil "irc-client-~A" peer-port)))
          client)
      (error (e)
        (when client
          (remove-active-client client))
        (when registered
          (decrement-connection-count))
        (ignore-errors (socket-close client-socket))
        (error e)))))

(defun ping-or-expire-clients ()
  "Liveness sweep: PING clients idle past *PING-INTERVAL*, drop those still idle
past *CONNECTION-TIMEOUT* (ping timeout), and clear the pending-PING flag on any
that have become active again.  Only this thread writes CLIENT-AWAITING-PONG."
  (let ((ping (format-irc-message nil "PING" (list *server-name*))))
    (dolist (client (active-clients))
      (ecase (client-liveness-action client *current-time*)
        (:close
         (log-info (format nil "Closing unresponsive client: ~A" (client-log-name client)))
         (setf (client-quit-message client) "Ping timeout")
         (close-client-io client))
        (:ping
         (setf (client-awaiting-pong client) t)
         (send-raw client ping))
        (:wait)
        (:recover
         (setf (client-awaiting-pong client) nil))))))

(defun cleanup-loop ()
  "Periodically PINGs/expires idle connections and cleans up expired invites.
Stalled output is no longer policed here: FLUSH-CLIENT-QUEUE enforces
*WRITE-DEADLINE* itself, so a writer is freed the moment the deadline fires."
  (loop while *server-running* do
    (loop repeat 60 while *server-running*
          do (setf *current-time* (get-universal-time))
             (sleep 1))
    (when *server-running*
      (ping-or-expire-clients)
      ;; Clean up expired invites without holding the channel registry lock
      ;; while acquiring per-channel locks.
      (let ((channels nil))
        (with-channels-lock
          (maphash (lambda (name chan)
                     (declare (ignore name))
                     (push chan channels))
                   *channels*))
        (dolist (chan channels)
          (with-channel-lock (chan)
            (cleanup-expired-invites chan))))
      ;; Bound the rate-limit table: discard buckets whose window has expired.
      (prune-ip-history))))

(defun shutdown-workers ()
  "Signal every writer to exit, join the listener / cleanup / writer threads, and
null out the thread and mailbox globals.  Shared by STOP-SERVER and the
START-SERVER error unwind; the caller holds *SERVER-STATE-LOCK* and has already
cleared *SERVER-RUNNING* (and closed the listener socket)."
  (when *ready-mailbox*
    (dotimes (i (length *writer-pool*))
      (sb-concurrency:send-message *ready-mailbox* *writer-shutdown-sentinel*)))
  (join-thread-if-needed *listener-thread*)
  (join-thread-if-needed *cleanup-thread*)
  (dolist (writer *writer-pool*)
    (join-thread-if-needed writer))
  (setf *listener-thread* nil
        *cleanup-thread* nil
        *writer-pool* nil
        *ready-mailbox* nil))

(defun start-server (&key (port *server-port*) (host *server-host*))
  "Starts the IRC Daemon."
  (with-mutex (*server-state-lock*)
    (if *server-running*
        (progn
          (format t "Server is already running.~%")
          (force-output))
        (let ((listener (make-instance 'inet-socket :type :stream :protocol :tcp)))
          (handler-case
              (progn
                (setf (sockopt-reuse-address listener) t)
                (socket-bind listener (make-inet-address host) port)
                (socket-listen listener 128)
                (setf *server-port* port
                      *server-host* host
                      *server-running* t
                      *server-listener* listener
                      *ready-mailbox* (sb-concurrency:make-mailbox :name "irc-ready")
                      *current-time* (get-universal-time)
                      ;; Fresh cloak secret per run so cloaks can't be reversed
                      ;; with a table precomputed against another run.
                      *cloak-secret* (make-cloak-secret))
                ;; Size the GC nursery for this allocation-light, mostly-transient
                ;; workload: fewer gen-0 pauses (see *GC-NURSERY-BYTES*).
                (when *gc-nursery-bytes*
                  (setf (sb-ext:bytes-consed-between-gcs) *gc-nursery-bytes*))
                (setf *writer-pool*
                      (loop for i from 1 to *writer-pool-size*
                            collect (make-thread #'writer-thread-loop
                                                 :name (format nil "irc-writer-~D" i))))
                (setf *cleanup-thread*
                      (make-thread #'cleanup-loop :name "irc-cleanup"))
                (setf *listener-thread*
                      (make-thread (lambda ()
                                     (listener-loop listener))
                                   :name "irc-listener"))
                (log-info (format nil "IRC Server started on ~A:~A (~D writer threads)" host port *writer-pool-size*))
                (force-output)
                t)
            (error (e)
              (setf *server-running* nil)
              (ignore-errors (socket-close listener))
              (setf *server-listener* nil)
              (shutdown-workers)
              (error e)))))))

(defun stop-server ()
  "Stops the IRC Daemon cooperatively: close the listener socket so ACCEPT
errors out, close every client socket so READ-LINE returns NIL, and send a
shutdown sentinel per writer thread through the mailbox so each can exit."
  (with-mutex (*server-state-lock*)
    (when *server-running*
      (setf *server-running* nil)
      (when *server-listener*
        (handler-case
            (socket-close *server-listener*)
          (error () nil))
        (setf *server-listener* nil))
      ;; Close every client first so its reader thread starts unwinding, then
      ;; signal and join the workers (SHUTDOWN-WORKERS sends each writer its
      ;; shutdown sentinel), and finally join the per-connection threads.
      (let ((clients (active-clients)))
        (dolist (client clients)
          (close-client-io client))
        (shutdown-workers)
        (dolist (client clients)
          (join-thread-if-needed (client-thread client))))
      ;; Clear any stragglers after cooperative shutdown has had a chance to
      ;; run each connection's unwind cleanup.
      (clrhash *clients*)
      (clrhash *channels*)
      (clrhash *connections*)
      ;; Workers are joined; reset directly instead of racing atomic decrements.
      (setf *connection-count* 0)
      (log-info "IRC Server stopped.")
      (force-output)
      (close-log-stream)
      t)))
