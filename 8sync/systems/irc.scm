;;; 8sync --- Asynchronous programming for Guile
;;; Copyright © 2015, 2016, 2017 Christopher Allan Webber <cwebber@dustycloud.org>
;;; Copyright © 2023 Janneke Nieuwenhuizen <janneke@gnu.org>
;;;
;;; This file is part of 8sync.
;;;
;;; 8sync is free software: you can redistribute it and/or modify it
;;; under the terms of the GNU Lesser General Public License as
;;; published by the Free Software Foundation, either version 3 of the
;;; License, or (at your option) any later version.
;;;
;;; 8sync is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU Lesser General Public License for more details.
;;;
;;; You should have received a copy of the GNU Lesser General Public
;;; License along with 8sync.  If not, see <http://www.gnu.org/licenses/>.

(define-module (8sync systems irc)
  #:use-module (8sync repl)
  #:use-module (8sync agenda)
  #:use-module (8sync actors)
  #:use-module (8sync contrib irc)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-26)
  #:use-module (ice-9 getopt-long)
  #:use-module (ice-9 format)
  #:use-module (ice-9 receive)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 q)
  #:use-module (ice-9 match)
  #:use-module (oop goops)
  #:export (<irc-bot>
            irc-bot-username irc-bot-server irc-bot-channels irc-bot-port

            irc-bot-init irc-bot-cleanup
            dispatch-message handle-message))

;;; A goofy default handler.
(define* (echo-message irc-bot speaker channel-name
                       line-text emote? #:key (port (current-output-port)))
  "Simply echoes the message to the PORT."
  (if emote?
      (format port "~a emoted ~s in channel ~a\n"
              speaker line-text channel-name)
      (format port "~a said ~s in channel ~a\n"
              speaker line-text channel-name)))


;;; Bot
;;; ===

(define-class <irc-bot> (<actor>)
  (username #:init-keyword #:username
            #:getter irc-bot-username)
  (realname #:init-keyword #:realname
            #:init-value #f)
  (server #:init-keyword #:server
          #:getter irc-bot-server)
  (channels #:init-keyword #:channels
            #:getter irc-bot-channels)
  (port #:init-keyword #:port
        #:init-value %irc:default-port
        #:getter irc-bot-port)
  (socket #:accessor irc-bot-socket)
  (actions #:allocation #:each-subclass
           #:init-thunk (build-actions
                         (*init* irc-bot-init)
                         (*cleanup* irc-bot-cleanup)
                         (main-loop irc-bot-main-loop)
                         (dispatch-message dispatch-message)
                         (send-line irc-bot-send-line-action))))

(define (irc-bot-realname irc-bot)
  (or (slot-ref irc-bot 'realname)
      (irc-bot-username irc-bot)))

(define-method (irc-bot-init (irc-bot <irc-bot>) message)
  "Initialize the IRC bot"
  (define socket (irc:listen (irc-bot-server irc-bot)
                             #:port (irc-bot-port irc-bot)
                             #:sleep 8sleep))
  (define flags (fcntl socket F_GETFL))

  (fcntl socket F_SETFL (logior O_NONBLOCK flags))
  (set! (irc-bot-socket irc-bot) socket)

  (irc:user socket (irc-bot-username irc-bot)
            #:real (irc-bot-realname irc-bot))
  (irc:nick socket (irc-bot-username irc-bot))

  (for-each (cute irc:join socket <>) (irc-bot-channels irc-bot))

  (<- (actor-id irc-bot) 'main-loop))

(define-method (irc-bot-cleanup (irc-bot <irc-bot>) message)
  (close (irc-bot-socket irc-bot)))

(define (irc-bot-main-loop irc-bot message)
  (define socket (irc-bot-socket irc-bot))
  (define line (irc:receive socket))
  (define message (or (false-if-exception (irc:line->message line))
                      line))
  (<- (actor-id irc-bot) 'dispatch-message message)
  (cond
   ;; The port's been closed for some reason, so stop looping
   ((port-closed? socket)
    'done)
   ;; We've reached the EOF object, which means we should close
   ;; the port ourselves and stop looping
   ((eof-object? (peek-char socket))
    (close socket)
    'done)
   ;; ;; Looks like we've been killed somehow... well, stop running
   ;; ;; then!
   ;; ((actor-am-i-dead? irc-bot)
   ;;  (if (not (port-closed? socket))
   ;;      (close socket))
   ;;  'done)
   ;; Otherwise, let's read till the next line!
   (else
    (<- (actor-id irc-bot) 'main-loop))))

(define* (irc-bot-send-line-action irc-bot message
                                   channel line #:key emote?)
  "Action handler for sending lines.  Real behavior happens in
irc:send-line."
  (define socket (irc-bot-socket irc-bot))
  (irc:send-line socket channel line #:emote? emote?))


;;;
;;; Likely-to-be-overridden generic methods
;;;
(define-method (dispatch-message (irc-bot <irc-bot>) 8sync-message message)
  "Dispatch an <irc:message>."
  (match message
    ((and ($ <irc:message>)
          (= irc:message-command 'PING)
          (= irc:message-message message))
     (irc:pong (irc-bot-socket irc-bot) message))
    (_ (handle-message irc-bot message))))

(define-method (handle-message (irc-bot <irc-bot>) message)
  (match message
    ((and ($ <irc:message>)
          (= irc:message-line line)
          (= irc:message-command command)
          (= irc:message-speaker speaker)
          (= irc:message-channel channel)
          (= irc:message-message message)
          (= irc:message-emote? emote?))
     (echo-message irc-bot speaker channel message #f
                   #:port (current-error-port)))))
