;;; slack-pinned-item.el ---                         -*- lexical-binding: t; -*-

;; Copyright (C) 2017

;; Author:  <yuya373@yuya373>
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
(require 'slack-file)
(require 'slack-create-message)

(defconst slack-room-pins-list-url "https://slack.com/api/pins.list")

(defclass slack-pinned-item ()
  ((message :initarg :message)))

(cl-defmethod slack-message-user-ids ((this slack-pinned-item))
  "Return the list of user IDs referenced by the pinned item.
THIS is the slack-pinned-item instance."
  (with-slots (message) this
    (slack-message-user-ids message)))

(defun slack-pinned-item-create (payload room team)
  "Create and return a `slack-pinned-item' from PAYLOAD for ROOM on TEAM."
  (let* ((type (plist-get payload :type))
         (message (cond
                   ((string= type "message")
                    (slack-message-create (plist-get payload :message)
                                          team room))
                   ((string= type "file")
                    (or (slack-file-find (plist-get (plist-get payload
                                                               :file)
                                                    :id)
                                         team)
                        (slack-file-create (plist-get payload
                                                      :file)))))))
    ;; Unknown pin types (legacy file_comment pins) have no message;
    ;; return nil so callers can drop them instead of crashing on a
    ;; wrapper with an empty message slot.
    (when message
      (slack-pinned-item :message message))))

(cl-defmethod slack-ts ((this slack-pinned-item))
  "Return the timestamp string identifying the pinned item.
THIS is the slack-pinned-item instance."
  (slack-ts (oref this message)))

(cl-defmethod slack-message-to-string ((this slack-pinned-item) team)
  "Render the pinned item as a displayable string.
THIS is the slack-pinned-item instance.
TEAM is the team argument."
  (with-slots (message) this
    (if (or (slack-file-p message)
            (slack-file-email-p message))
        (slack-message-to-string message (slack-ts message) team)
      (slack-message-to-string message team))))

(defun slack-pins-list
    (room team after-success &optional on-primary-page on-error)
  "Fetch pinned items in ROOM on TEAM.
Call ON-PRIMARY-PAGE with parsed items before missing-user hydration, then call
AFTER-SUCCESS with the same items after hydration.  ON-ERROR receives API,
transport, or response-normalization failures."
  (cl-labels
      ((fail (&rest errors)
         (when (functionp on-error)
           (apply on-error errors)))
       (callback (items)
                 (funcall after-success items))
       (primary (items)
                (when (functionp on-primary-page)
                  (funcall on-primary-page items)))
       (success
        (&key data &allow-other-keys)
        (slack-request-handle-error
         (data "slack-pins-list" #'fail)
         (let ((normalized
                (slack-request-normalize-response
                 (lambda ()
                   (let* ((items
                           (delq nil
                                 (mapcar
                                  (lambda (item)
                                    (slack-pinned-item-create item room team))
                                  (plist-get data :items))))
                          (user-ids
                           (slack-team-missing-user-ids
                            team
                            (cl-loop for item in items
                                     nconc (slack-message-user-ids item)))))
                     (list items user-ids)))
                 #'fail)))
           (when normalized
             (pcase-let ((`(,items ,user-ids) (cdr normalized)))
               (primary items)
               (if (< 0 (length user-ids))
                   (slack-users-info-request
                    user-ids team
                    :after-success (lambda () (callback items)))
                 (callback items))))))))
    (slack-request
     (slack-request-create
      slack-room-pins-list-url
      team
      :params (list (cons "channel" (oref room id)))
      :success #'success
      :error #'fail))))

(provide 'slack-pinned-item)
;;; slack-pinned-item.el ends here
