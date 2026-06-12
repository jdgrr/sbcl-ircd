(in-package #:sbcl-ircd)

;; IRC numeric replies (RFC 1459/2812).  DEFINE-NUMERICS expands each (NAME CODE)
;; row into a DEFPARAMETER *NAME* bound to the code string, keeping the whole set
;; as one table instead of ~50 near-identical forms.  Only the numerics this
;; server actually sends are listed; one-shot codes stay literal at their use.
(defmacro define-numerics (&body rows)
  `(progn
     ,@(loop for (name code) in rows
             collect `(defparameter
                          ,(intern (concatenate 'string "*" (symbol-name name) "*"))
                        ,code))))

(define-numerics
  (rpl-welcome "001") (rpl-yourhost "002") (rpl-created "003")
  (rpl-myinfo "004")  (rpl-isupport "005") (rpl-umodeis "221")
  (rpl-away "301") (rpl-unaway "305") (rpl-nowaway "306")
  (rpl-youreoper "381")
  (rpl-acceptlist "281") (rpl-endofaccept "282")
  (rpl-whoisuser "311")  (rpl-whoisserver "312") (rpl-endofwhois "318")
  (rpl-channelmodeis "324") (rpl-creationtime "329")
  (rpl-inviting "341") (rpl-invitelist "346") (rpl-endofinvitelist "347")
  (rpl-exceptlist "348") (rpl-endofexceptlist "349")
  (rpl-notopic "331") (rpl-topic "332") (rpl-topicwhotime "333")
  (rpl-whoreply "352") (rpl-endofwho "315")
  (rpl-namreply "353") (rpl-endofnames "366")
  (rpl-banlist "367") (rpl-endofbanlist "368")
  (rpl-motd "372") (rpl-motdstart "375") (rpl-endofmotd "376")
  ;; Caller-id (+g) notifications - RFC-less but de-facto (charybdis/ratbox).
  (rpl-targumodeg "716") (rpl-targnotify "717") (rpl-umodegmsg "718")

  (err-nosuchnick "401") (err-nosuchchannel "403") (err-cannotsendtochan "404")
  (err-toomanychannels "405") (err-norecipient "411") (err-notexttosend "412")
  (err-erroneousnickname "432") (err-nicknameinuse "433") (err-notonchannel "442")
  (err-unknowncommand "421") (err-needmoreparams "461") (err-alreadyregistered "462")
  (err-passwdmismatch "464") (err-noprivileges "481") (err-inviteonlychan "473")
  (err-bannedfromchan "474") (err-chanoprisneeded "482") (err-usersdontmatch "502"))

(defun parse-irc-message (line)
  "Parse a raw IRC line into (PREFIX COMMAND PARAMS); index-based to avoid
allocating."
  (declare (type simple-string line)
           (optimize (speed 3) (safety 1)))
  (let* ((len (length line))
         (start 0)
         (end len))
    ;; Trim trailing CR/LF/space
    (loop while (and (> end start)
                     (let ((ch (char line (1- end))))
                       (or (char= ch #\Return) (char= ch #\Newline) (char= ch #\Space))))
          do (decf end))
    ;; Trim leading spaces
    (loop while (and (< start end) (char= (char line start) #\Space))
          do (incf start))
    (when (>= start end)
      (return-from parse-irc-message nil))
    (let (prefix command params
          (pos start))
      ;; Prefix
      (when (char= (char line pos) #\:)
        (let ((space-pos (position #\Space line :start (1+ pos) :end end)))
          (if space-pos
              (progn
                (setf prefix (subseq line (1+ pos) space-pos))
                (setf pos (1+ space-pos)))
              (return-from parse-irc-message nil))))
      (loop while (and (< pos end) (char= (char line pos) #\Space))
            do (incf pos))
      ;; Command (uppercased in place)
      (when (< pos end)
        (let ((space-pos (position #\Space line :start pos :end end)))
          (let ((cmd-end (or space-pos end)))
            (setf command (nstring-upcase (subseq line pos cmd-end)))
            (setf pos (if space-pos (1+ space-pos) end)))))
      ;; Parameters
      (loop while (< pos end) do
        (loop while (and (< pos end) (char= (char line pos) #\Space))
              do (incf pos))
        (when (< pos end)
          (if (char= (char line pos) #\:)
              (progn
                (push (subseq line (1+ pos) end) params)
                (setf pos end))
              (let ((space-pos (position #\Space line :start pos :end end)))
                (if space-pos
                    (progn
                      (push (subseq line pos space-pos) params)
                      (setf pos (1+ space-pos)))
                    (progn
                      (push (subseq line pos end) params)
                      (setf pos end)))))))
      (list prefix command (nreverse params)))))

(defun format-irc-message (prefix command params &key (force-trailing t))
  "Format an IRC message.  When FORCE-TRAILING, the last parameter is always
written as the ':' trailing argument."
  (with-output-to-string (str)
    (when prefix
      (write-char #\: str)
      (write-string prefix str)
      (write-char #\Space str))
    (write-string command str)
    (when params
      (let ((last-idx (1- (length params))))
        (loop for idx from 0 for param in params do
          (write-char #\Space str)
          (when (and (= idx last-idx)
                     (or force-trailing
                         (string= param "")
                         (position #\Space param)
                         (and (> (length param) 0) (char= (char param 0) #\:))))
            (write-char #\: str))
          (write-string param str))))
    (write-char #\Return str)
    (write-char #\Newline str)))
