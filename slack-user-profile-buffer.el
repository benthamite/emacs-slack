;;; slack-user-profile-buffer.el ---                 -*- lexical-binding: t; -*-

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
(require 'slack-util)
(require 'slack-buffer)
(require 'slack-user)
(require 'slack-bot)
(require 'slack-im)
(require 'slack-image)
(require 'slack-vip)

;; due to circular dependency we declare the symbol, since websocket is a core functionality
(declare-function slack-team-send-presence-query "slack-websocket")
(defvar slack-open-direct-message-keymap)
(defvar slack-completing-read-function)
(define-derived-mode slack-user-profile-buffer-mode slack-buffer-mode "Slack User Profile")

(defclass slack-user-profile-buffer (slack-buffer)
  ((user-id :initarg :user-id :type string)))

(defun slack-create-user-profile-buffer (team user-id)
  "Create User Profile Buffer of USER-ID in TEAM."
  (slack-team-send-presence-query team (list user-id))
  (slack-if-let* ((buf (slack-buffer-find 'slack-user-profile-buffer team user-id)))
      buf
    (slack-user-profile-buffer :team-id (oref team id)
                               :user-id user-id)))

(cl-defmethod slack-buffer-name ((this slack-user-profile-buffer))
  "Return the display buffer name for THIS buffer."
  (let ((user-id (oref this user-id))
        (team (slack-buffer-team this)))
    (format "*slack: %s : Profile - %s*"
            (slack-team-name team)
            (slack-user-name user-id team))))

(cl-defmethod slack-buffer-key ((_class (subclass slack-user-profile-buffer)) user-id)
  "Return the class-level buffer key for the user profile buffer.
USER-ID is the user-id argument."
  user-id)

(cl-defmethod slack-buffer-key ((this slack-user-profile-buffer))
  "Return the lookup key identifying the buffer for THIS buffer."
  (let ((user-id (oref this user-id)))
    (slack-buffer-key 'slack-user-profile-buffer user-id)))

(cl-defmethod slack-team-buffer-key ((_class (subclass slack-user-profile-buffer)))
  "Return the team-scoped class-level buffer key for the user profile buffer."
  'slack-user-profile-buffer)

(cl-defmethod slack-buffer--insert ((this slack-user-profile-buffer))
  "Render the user or bot profile into the buffer for THIS, fetching if needed."
  (let* ((inhibit-read-only t)
         (team (slack-buffer-team this))
         (user-id (oref this user-id))
         ;; Read the cache directly: `slack-user-find' would start its
         ;; own background fetch, on top of the one requested below.
         (user (gethash user-id (oref team users)))
         (bot (and (null user)
                   (string-prefix-p "B" user-id)
                   (slack-find-bot user-id team))))
    (setq buffer-read-only nil)
    (erase-buffer)
    (goto-char (point-min))
    (cond
     ;; User found in cache
     (user
      (insert (propertize (slack-user-profile-to-string user-id team)
                          'ts 'dummy))
      (setq buffer-read-only t)
      (slack-buffer-enable-emojify)
      (goto-char (point-min))
      (slack-display-image))
     ;; Bot found in cache
     (bot
      (insert (propertize (slack-bot-profile-to-string bot)
                          'ts 'dummy))
      (setq buffer-read-only t)
      (slack-buffer-enable-emojify)
      (goto-char (point-min))
      (slack-display-image))
     ;; Not cached — fetch and refresh
     (t
      (insert (propertize (format "\nFetching user %s..." user-id)
                          'ts 'dummy))
      (setq buffer-read-only t)
      (slack-user-info-request
       user-id team
       :after-success
       (lambda ()
         (slack-if-let* ((buf (and (buffer-live-p (oref this buf))
                                   (oref this buf))))
             (with-current-buffer buf
               (if (or (gethash user-id (oref team users))
                       (slack-find-bot user-id team))
                   (slack-buffer--insert this)
                 ;; Re-rendering would refetch forever; show a
                 ;; terminal state instead of "Fetching..." for ids
                 ;; the API cannot resolve.
                 (let ((inhibit-read-only t))
                   (erase-buffer)
                   (insert (propertize (format "\nUser %s not found" user-id)
                                       'ts 'dummy))))))))))))

(cl-defmethod slack-buffer-init-buffer ((this slack-user-profile-buffer))
  "Initialize and return the display buffer for THIS buffer."
  (let ((buf (cl-call-next-method)))
    (with-current-buffer buf
      (slack-user-profile-buffer-mode)
      (slack-buffer-set-current-buffer this)
      (slack-buffer--insert this))
    buf))

(cl-defmethod slack-buffer--replace ((this slack-user-profile-buffer) _ts)
  "Replace the rendered message identified by the argument in THIS buffer."
  (with-current-buffer (current-buffer)
    (slack-buffer--insert this)))

(defun slack-user--profile-to-string (user team)
  "Return a multi-line string describing the profile of USER on TEAM."
  (let* ((profile (slack-user-profile user))
         (header (let ((h (copy-sequence
                           (concat (slack-user-header user team)
                                   (when (slack-user-vip-p user team)
                                     (slack-user-vip-label))))))
                   ;; Merge so the `[VIP]' badge face is not clobbered.
                   (add-face-text-property 0 (length h)
                                           'slack-user-profile-header-face nil h)
                   h))
         (presence (slack-user-property-to-str (slack-user-presence user team)
                                               "Presence"))
         (pronouns (slack-user-property-to-str (plist-get profile :pronouns) "Pronouns"))
         (status (slack-user-property-to-str (slack-user--status user) "Status"))
         (timezone (slack-user-property-to-str (slack-user-timezone user) "Timezone"))
         (title (slack-user-property-to-str (plist-get profile :title) "Title"))
         (email (slack-user-property-to-str (plist-get profile :email) "Email"))
         (phone (slack-user-property-to-str (plist-get profile :phone) "Phone"))
         (skype (slack-user-property-to-str (plist-get profile :skype) "Skype"))
         (body (mapconcat #'identity
                          (cl-remove-if #'null
                                        (list presence pronouns status title timezone email phone skype))
                          "\n")))
    (format "%s%s\n%s"
            header
            (format "  (%s)" (plist-get user :id))
            body)))

(defun slack-user-profile-to-string (id team)
  "Print user's profile according to ID in TEAM."
  (let ((user (slack-user-find id team)))
    (if (null user)
        (format "\nUser %s not found in local cache.\nTry updating the user list." id)
      (format "\n%s\n\n%s\n\n%s"
              (slack-image-string (list (slack-user-image-url user 512)
                                        nil nil nil (window-width
                                                     (get-buffer-window
                                                      (current-buffer))
                                                     t))
                                  nil t)
              (slack-user--profile-to-string user team)
              (propertize "[Open Direct Message]"
                          'face '(:underline t)
                          'keymap slack-open-direct-message-keymap)))))

(defun slack-user-select ()
  "Select user from team, then display the user's profile."
  (interactive)
  (let* ((team (slack-team-select))
         (alist (slack-user-name-alist
                 team
                 :filter #'(lambda (users)
                             (cl-remove-if #'slack-user-hidden-p users)))))
    (slack-select-from-list (alist "Select User: ")
        (let ((buf (slack-create-user-profile-buffer team (plist-get selected :id))))
          (slack-buffer-display buf)))))

(define-key slack-user-profile-buffer-mode-map (kbd "q") 'bury-buffer)

(provide 'slack-user-profile-buffer)
;;; slack-user-profile-buffer.el ends here
