;;; slack-thread-event.el ---                        -*- lexical-binding: t; -*-

;; Copyright (C) 2019

;; Author:  <yuya373@archlinux>
;; Keywords:

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;

;;; Code:
(require 'eieio)
(require 'slack-util)
(require 'slack-event)

(defclass slack-thread-event (slack-event slack-message-event-processable) ())

(defun slack-thread-event-subscription (event)
  "Return (CHANNEL . THREAD-TS) named by EVENT's subscription payload."
  (let ((subscription (plist-get (oref event payload) :subscription)))
    (cons (plist-get subscription :channel)
          (plist-get subscription :thread_ts))))

(cl-defmethod slack-event-find-message ((this slack-thread-event) team)
  "Return the message referenced by the thread event event from TEAM, or nil.
THIS is the slack-thread-event instance.  A drop is logged: an event
for an uncached parent cannot update that message (the room still
records the subscription, see `slack-thread-event-record-subscription')."
  (let* ((parts (slack-thread-event-subscription this))
         (channel (car parts))
         (thread-ts (cdr parts))
         (room (slack-room-find channel team))
         (message (and room (slack-room-find-message room thread-ts))))
    (unless message
      (slack-log (format "Thread event for uncached parent dropped. CHANNEL: %s, THREAD-TS: %s"
                         channel thread-ts)
                 team :level 'warn))
    message))

(defun slack-thread-event-record-subscription (event team subscribed)
  "Record that EVENT's thread is followed, or not, for TEAM.
The room keeps the answer, so a subscription for a thread we have no root for
is not lost: `thread_subscribed' is sent once and never repeated."
  (let* ((parts (slack-thread-event-subscription event))
         (room (slack-room-find (car parts) team)))
    (when room
      (if subscribed
          (slack-room-subscribe-thread room (cdr parts))
        (slack-room-unsubscribe-thread room (cdr parts))))))

(defclass slack-thread-marked-event (slack-thread-event) ())

(defun slack-create-thread-marked-event (payload)
  "Create and return a new thread marked event instance from PAYLOAD."
  (make-instance 'slack-thread-marked-event
                 :payload payload))

(cl-defmethod slack-event-save-message ((this slack-thread-marked-event) message team)
  "Persist the message carried by the thread marked event event into TEAM.
THIS is the slack-thread-marked-event instance."
  (slack-if-let* ((room (slack-room-find message team)))
      (let* ((payload (oref this payload))
             (subscription (plist-get payload :subscription))
             (last-read (plist-get subscription :last_read)))
        (oset message last-read last-read)
        (slack-room-push-message room message team))))

(defclass slack-thread-subscribed-event (slack-thread-event) ())

(defun slack-create-thread-subscribed-event (payload)
  "Create and return a new thread subscribed event instance from PAYLOAD."
  (make-instance 'slack-thread-subscribed-event
                 :payload payload))

(cl-defmethod slack-event-update ((this slack-thread-subscribed-event) team)
  (slack-thread-event-record-subscription this team t)
  (cl-call-next-method))

(cl-defmethod slack-event-save-message ((this slack-thread-subscribed-event) message team)
  "Persist the message carried by the thread subscribed event event into TEAM.
THIS is the slack-thread-subscribed-event instance."
  (slack-if-let* ((room (slack-room-find message team)))
      (let* ((payload (oref this payload))
             (subscription (plist-get payload :subscription))
             (last-read (plist-get subscription :last_read)))
        (oset message subscribed t)
        (oset message last-read last-read)
        (slack-room-push-message room message team))))

(defclass slack-thread-unsubscribed-event (slack-thread-event) ())

(defun slack-create-thread-unsubscribed-event (payload)
  "Create and return a new thread unsubscribed event instance from PAYLOAD."
  (make-instance 'slack-thread-unsubscribed-event
                 :payload payload))

(cl-defmethod slack-event-update ((this slack-thread-unsubscribed-event) team)
  (slack-thread-event-record-subscription this team nil)
  (cl-call-next-method))

(cl-defmethod slack-event-save-message ((this slack-thread-unsubscribed-event) message team)
  "Persist the message carried by the thread unsubscribed event event into TEAM.
THIS is the slack-thread-unsubscribed-event instance."
  (slack-if-let* ((room (slack-room-find message team)))
      (let* ((payload (oref this payload))
             (subscription (plist-get payload :subscription))
             (last-read (plist-get subscription :last_read)))
        (oset message last-read last-read)
        (oset message subscribed nil)
        (slack-room-push-message room message team))))

(provide 'slack-thread-event)
;;; slack-thread-event.el ends here
