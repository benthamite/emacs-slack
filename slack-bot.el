;;; slack-bot.el ---                                 -*- lexical-binding: t; -*-

;; Copyright (C) 2018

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

(require 'slack-util)
(require 'slack-request)
(require 'slack-team)
(require 'slack-image)

(defconst slack-bot-info-url "https://slack.com/api/bots.info")

(defvar slack-bot-errors-to-skip '("bot_not_found" "bots_not_found") "Bot errors to skip")

(defun slack-find-bot (id team)
  "Return the bot plist with ID registered on TEAM, or nil."
  (gethash id (oref team bots)))

(defun slack-bot-info-request-error (request-name error)
  "Report ERROR for REQUEST-NAME unless the bot no longer exists.

Missing bot metadata is expected when history contains a deleted bot or a
bot from a shared workspace that the current token cannot inspect."
  (unless (member error slack-bot-errors-to-skip)
    (message "Failed to request %s: %s" request-name error)))

(defun slack-bot-info-request (bot-id team &optional after-success)
  "Fetch info for the bot with BOT-ID on TEAM and cache it.
AFTER-SUCCESS is called with no arguments when the request succeeds."
  (cl-labels
      ((on-success (&key data &allow-other-keys)
                   (slack-request-handle-error
                    (data "slack-bot-info-request"
                          (lambda (error)
                            (slack-bot-info-request-error
                             "slack-bot-info-request" error)))
                    (let ((bot (plist-get data :bot)))
                      (slack-team-set-bots team (list bot))))
                   (if after-success
                       (funcall after-success)))
       (on-error (&rest _args)
         (slack-log (format "bots.info failed for %s; continuing" bot-id)
                    team :level 'warn)
         (when (functionp after-success)
           (funcall after-success))))
    (slack-request
     (slack-request-create
      slack-bot-info-url
      team
      :params (list (cons "bot" bot-id))
      :success #'on-success
      :error #'on-error))))

(defun slack-bots-info-request (bot-ids team &optional after-success)
  "Fetch info for the bots with BOT-IDS on TEAM and cache them.
AFTER-SUCCESS is called with no arguments once all requests complete.

Falls back to individual `slack-bot-info-request' calls when the batch
call returns `bots_not_found', since Slack's `bots.info' endpoint fails
the entire batch if any one ID is invalid (e.g. a deleted bot)."
  (cl-labels
      ((success (&key data &allow-other-keys)
                (slack-request-handle-error
                 (data "slack-bots-info-request"
                       (lambda (error)
                         (slack-bot-info-request-error
                          "slack-bots-info-request" error)
                         (handle-error error)))
                 (let ((bots (plist-get data :bots)))
                   (slack-team-set-bots team bots))
                 (when after-success
                   (funcall after-success))))
       (handle-error (_err) (fetch-individually))
       (fetch-individually ()
         (let ((pending (length bot-ids)))
           (cl-labels
               ((one-done ()
                          (setq pending (1- pending))
                          (when (and (zerop pending) after-success)
                            (funcall after-success))))
             (dolist (bot-id bot-ids)
               (slack-bot-info-request bot-id team #'one-done))))))
    (slack-request
     (slack-request-create
      slack-bot-info-url
      team
      :params (list (cons "bots" (mapconcat #'identity bot-ids ",")))
      :success #'success
      :error (lambda (&rest _args)
               (slack-log "bots.info batch failed; continuing without bots"
                          team :level 'warn)
               (when after-success
                 (funcall after-success)))))))

(defun slack-bot-profile-to-string (bot)
  "Format BOT's profile as a display string."
  (let* ((name (or (plist-get bot :name) "Unknown Bot"))
         (id (plist-get bot :id))
         (icons (plist-get bot :icons))
         (image-url (or (plist-get icons :image_72)
                        (plist-get icons :image_48)
                        (plist-get icons :image_36)))
         (header (propertize name
                             'face '(:foreground "#FFA000"
                                     :weight bold
                                     :height 1.5)))
         (deleted (eq t (plist-get bot :deleted))))
    (format "\n%s%s  (%s)%s"
            (if image-url
                (concat (slack-image-string (list image-url nil nil nil nil)
                                            nil t)
                        "\n")
              "")
            header
            id
            (if deleted
                (concat "\n" (propertize "This bot has been deleted."
                                         'face '(:weight bold :height 1.2)))
              ""))))

(provide 'slack-bot)
;;; slack-bot.el ends here
