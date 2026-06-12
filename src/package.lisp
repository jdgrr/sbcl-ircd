(defpackage #:sbcl-ircd
  (:use #:cl #:sb-bsd-sockets #:sb-thread)
  ;; Public API: the server lifecycle entry points plus the special variables
  ;; documented as configuration in the README.  Everything else - the CLIENT /
  ;; CHANNEL accessors, the registries, validation and protocol helpers - is
  ;; internal; reach it with the SBCL-IRCD:: double-colon syntax if you must.
  (:export
   ;; Lifecycle
   #:start-server #:stop-server #:main
   ;; Server identity
   #:*server-name* #:*server-version* #:*creation-date* #:*motd*
   ;; Limits
   #:*max-connections* #:*max-message-length* #:*max-nick-length*
   #:*max-channel-length* #:*max-channels-per-client*
   ;; Abuse controls
   #:*connection-timeout* #:*ping-interval* #:*write-deadline*
   #:*message-rate-limit* #:*connection-rate-limit*
   ;; Performance
   #:*gc-nursery-bytes*
   ;; Logging and operators
   #:*enable-logging* #:*log-file* #:*oper-credentials*
   ;; PROXY protocol (stunnel real-IP forwarding)
   #:*proxy-protocol-sources*))
