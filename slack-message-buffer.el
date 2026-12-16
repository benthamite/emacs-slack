;;; slack-message-buffer.el ---                      -*- lexical-binding: t; -*-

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

(require 'browse-url)
(require 'cl-lib)
(require 'eieio)
(require 'seq)
(require 'slack-room)
(require 'slack-util)
(require 'slack-room-buffer)
(require 'slack-star)
(require 'slack-buffer)
(require 'slack-request)
(require 'slack-action)
(require 'slack-message-sender)
(require 'slack-thread-message-buffer)
(require 'slack-room-message-compose-buffer)
(require 'slack-pinned-items-buffer)
(require 'slack-user-profile-buffer)
(require 'slack-mrkdwn)
(require 'slack-modeline)
(require 'slack-message-notification)
(require 'slack-channel)
(require 'slack-emoji)
(require 'slack-defcustoms)
(require 'slack-message-fold)

(declare-function slack-ts-saved-p
                  "slack-star" (team ts &optional item-type item-id))
(declare-function slack-pinned-items-buffer--present
                  "slack-pinned-items-buffer" (room team refresh))

(defvar slack-completing-read-function)
(defvar slack-channel-button-keymap
  (let ((keymap (make-sparse-keymap)))
    (define-key keymap (kbd "RET") #'slack-message-display-room)
    (define-key keymap [mouse-1] #'slack-message-display-room)
    keymap))

(defvar slack-user-mention-keymap
  (let ((keymap (make-sparse-keymap)))
    (define-key keymap (kbd "RET") #'slack-user-display-profile)
    (define-key keymap [mouse-1] #'slack-user-display-profile)
    keymap))

(defvar slack-open-direct-message-keymap
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET")
      #'slack-user-profile-buffer-display-im)
    map))

(defface slack-new-message-marker-face
  '((t (:foreground "#d33682"
        :weight bold
        :height 0.8)))
  "Face used to New Message Marker."
  :group 'slack)

;;; Gap markers
;;
;; A gap marker is the thing drawn between two blocks of history that are not
;; next to each other, for instance after jumping to a message from search:
;;
;;     msg 3
;;       v load newer      <- fetches the messages that follow msg 3
;;       ... messages not loaded ...
;;       ^ load older      <- fetches the messages that come before msg 7
;;     msg 7
;;
;; Both buttons shrink the same hole, one from each side.  The two timestamps
;; that describe the hole travel with the marker as the `slack-gap' text
;; property, so nothing has to be remembered in the buffer object.  See
;; "Message ranges" in slack-room.el for how holes appear and disappear.

(defcustom slack-message-gap-string "⋯ messages not loaded ⋯"
  "Shown between two blocks of history that are not next to each other."
  :type 'string
  :group 'slack)

(defcustom slack-message-gap-load-newer-string "⌄ load newer"
  "Button that loads the messages right after the block above the gap."
  :type 'string
  :group 'slack)

(defcustom slack-message-gap-load-older-string "⌃ load older"
  "Button that loads the messages right before the block below the gap."
  :type 'string
  :group 'slack)

(defface slack-message-gap-face
  '((t (:foreground "#586e75" :slant italic :height 0.9)))
  "Face used for the \"messages not loaded\" line."
  :group 'slack)

(defface slack-message-gap-button-face
  '((t (:underline t :weight bold)))
  "Face used for the load older/newer buttons of a gap."
  :group 'slack)

(defvar slack-message-gap-load-older-keymap
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'slack-message-gap-load-older)
    (define-key map [mouse-1] #'slack-message-gap-load-older)
    map))

(defvar slack-message-gap-load-newer-keymap
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'slack-message-gap-load-newer)
    (define-key map [mouse-1] #'slack-message-gap-load-newer)
    map))

(defvar slack-message-buffer-message-keymap
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map slack-message-keymap)
    map)
  "Keymap for message regions in `slack-message-buffer-mode'.
Inherits from `slack-message-keymap'; bindings here shadow the
shared message commands only in channel, group, and direct-message
buffers, and never affect the input prompt.")

(define-derived-mode slack-message-buffer-mode slack-buffer-mode "Slack Message Buffer"
  "Major mode for a Slack channel, group, or direct-message buffer.

Message-region bindings (active when point is on a message, not on the
input prompt):
\\{slack-message-buffer-message-keymap}
Buffer-wide bindings:
\\{slack-message-buffer-mode-map}"
  (add-hook 'lui-pre-output-hook 'slack-mrkdwn-add-face nil t)
  (add-hook 'lui-pre-output-hook 'slack-display-inline-action t t)
  (lui-set-prompt lui-prompt-string)
  (setq lui-input-function 'slack-message--send)
  (setq-local slack-buffer-message-keymap slack-message-buffer-message-keymap)
  (cursor-sensor-mode)
  (slack-message-buffer-track-display)
  (setq-local lui-max-buffer-size nil))

(defvar-local slack-message-buffer--mark-pending nil
  "Non-nil when this buffer was shown while the minibuffer was active.
The buffer may be a mere preview then, so marking it as read waits until
its window is selected.")

(defun slack-message-buffer-track-display ()
  "Mark the current message buffer as read whenever a window shows it."
  (add-hook 'window-buffer-change-functions
            #'slack-message-buffer--on-shown nil t)
  (add-hook 'window-selection-change-functions
            #'slack-message-buffer--on-selected nil t))

(defun slack-message-buffer--on-shown (window)
  "Mark the message buffer that WINDOW now shows as read.
While the minibuffer is active, only note that the mark is pending."
  (with-current-buffer (window-buffer window)
    (setq slack-message-buffer--mark-pending
          (and (active-minibuffer-window) t))
    (unless slack-message-buffer--mark-pending
      (slack-buffer-mark-latest-as-read slack-current-buffer))))

(defun slack-message-buffer--on-selected (window)
  "Carry out the pending mark of the buffer in WINDOW, once it is selected."
  (with-current-buffer (window-buffer window)
    (when (and slack-message-buffer--mark-pending
               (eq window (selected-window)))
      (setq slack-message-buffer--mark-pending nil)
      (slack-buffer-mark-latest-as-read slack-current-buffer))))

;; Typing "@" or "#" at the start of a word opens the mention picker;
;; see `slack-message-embed-on-typing'.
(define-key slack-message-buffer-mode-map (kbd "@") #'slack-message-embed-mention)
(define-key slack-message-buffer-mode-map (kbd "#") #'slack-message-embed-channel)
;; TAB folds or unfolds the previews of the message at point;
;; see `slack-message-toggle-preview-fold'.
(define-key slack-message-buffer-mode-map (kbd "TAB") #'slack-message-toggle-preview-fold)

(defclass slack-message-buffer (slack-room-buffer)
  ((oldest :initform nil :type (or null string))
   (latest :initform nil :type (or null string))
   (marker-overlay :initform nil)
   (update-mark-timer :initform '(nil . nil) :documentation "(TIMESTAMP . TIMER) cons: debounces mark-as-read API calls.")
   (cursor :initarg :cursor :initform "" :type string)
   ))

(cl-defmethod slack-buffer-key ((_class (subclass slack-message-buffer)) room)
  "Return the class-level buffer key for ROOM."
  (oref room id))

(cl-defmethod slack-buffer-key ((this slack-message-buffer))
  "Return the lookup key identifying THIS buffer."
  (slack-buffer-key 'slack-message-buffer (slack-buffer-room this)))

(cl-defmethod slack-team-buffer-key ((_class (subclass slack-message-buffer)))
  "Return the team-scoped class-level buffer key for the message buffer."
  'slack-message-buffer)

(cl-defmethod slack-buffer-name ((this slack-message-buffer))
  "Return the display buffer name for THIS buffer."
  (slack-if-let* ((team (slack-buffer-team this))
                  (room (slack-buffer-room this))
                  (room-name (slack-room-name room team)))
      (format  "*slack: %s*"
               room-name)))

(cl-defmethod slack-buffer-create-kill-hook ((this slack-message-buffer))
  "Trim the room's in-memory messages when THIS buffer is killed.
So only the last 100 are retained.  This keeps state light and forces
recomputation of load-more placeholders next time."
  (let ((parent (cl-call-next-method)))
    (lambda ()
      (with-demoted-errors "slack-message-buffer kill hook error: %S"
        ;; Run base cleanup (remove buffer from team cache)
        (funcall parent)
        ;; Trim messages kept in the room
        (slack-if-let* ((room (slack-buffer-room this)))
            (slack-room-trim-messages room 100))))))

(cl-defmethod slack-buffer-last-read ((this slack-message-buffer))
  "Return the last-read timestamp for the room displayed in THIS."
  (oref (slack-buffer-room this) last-read))

(cl-defmethod slack-buffer-update-mark ((this slack-message-buffer) &key (force nil))
  "Update the read-mark position for THIS buffer.
With FORCE non-nil, bypass the debounce timer and mark immediately.
Does nothing when point is not on a message: a nil ts would violate
the room's last-read slot type inside the deferred timer."
  (let* ((team (slack-buffer-team this))
         (room (slack-buffer-room this))
         (update-mark-timer (oref this update-mark-timer))
         (ts (slack-get-ts))
         (timer-timeout-sec (or (and force 0) 3))
         (prev-mark (or (car update-mark-timer)
                        (slack-buffer-last-read this)))
         (prev-timer (cdr update-mark-timer)))
    (when (and ts
               (or force (or (string< prev-mark ts)
                             (string= prev-mark ts))))
      (slack-log (format "%s: update mark to %s" (slack-room-name room team) ts)
                 (slack-buffer-team this))
      (when (timerp prev-timer)
        (cancel-timer prev-timer))
      (cl-labels
          ((update-mark ()
                        (slack-buffer-update-mark-request this ts)))
        (oset this
              update-mark-timer
              (cons ts (run-at-time timer-timeout-sec nil #'update-mark)))))))

(cl-defmethod slack-buffer-update-mark-request ((this slack-message-buffer) ts &optional after-success)
  "Send a conversations.mark request setting last-read to TS in THIS buffer.
AFTER-SUCCESS is called after the API call returns successfully."
  (let ((team (slack-buffer-team this))
        (room (slack-buffer-room this)))
    (when (slack-room-member-p room)
      (let ((prev-last-read (oref room last-read)))
        (oset room last-read ts)
        (slack-buffer-update-marker-overlay this)
        (slack-conversations-mark
         room team ts after-success
         (lambda ()
           (message "slack: conversations.mark failed, reverting last-read")
           (oset room last-read prev-last-read)
           (slack-buffer-update-marker-overlay this)))
        ;; update read counts after marking
        (slack-counts-update team)))))

(cl-defmethod slack-buffer-mark-latest-as-read ((this slack-message-buffer))
  "Mark the newest known message of THIS buffer's room as read.
The team's counts may lag behind the messages drawn, so take the newer."
  (slack-buffer-mark-as-read-up-to
   this
   (car (sort (delq nil (list (slack-buffer-latest-ts this)
                              (oref this latest)))
              (lambda (a b) (string< b a))))))

(cl-defmethod slack-buffer-mark-as-read-up-to ((this slack-message-buffer) ts)
  "Move the read mark of THIS buffer's room forward to TS.
Send nothing when the room is already read up to TS, or when the team only
marks the messages the cursor visits."
  (when (and ts
             (slack-team-mark-as-read-immediatelyp (slack-buffer-team this))
             (string< (or (slack-buffer-last-read this) "0") ts))
    (slack-buffer-update-mark-request this ts)))

(cl-defmethod slack-buffer-send-message ((this slack-message-buffer) message)
  "Send MESSAGE from THIS buffer.
Files queued on the draft are sent with it, and the queue is then emptied."
  (let ((files slack-attached-files))
    (slack-message-send-internal message
                                 (slack-buffer-room this)
                                 (slack-buffer-team this)
                                 :files files)
    (when files
      (setq slack-attached-files nil)
      (slack-attached-files--refresh-overlay))))

(cl-defmethod slack-buffer-latest-ts ((this slack-message-buffer))
  "Return the timestamp of the newest known message for THIS buffer."
  (slack-room-latest (slack-buffer-room this) (slack-buffer-team this)))

(cl-defmethod slack-buffer-buffer ((this slack-message-buffer))
  "Return the Emacs buffer for THIS, positioning point on its first creation.
This is a lookup: it must not mark anything as read, since background code
calls it for hidden buffers and the drawing code calls it for every message.
See `slack-message-buffer-track-display' for what marks the room."
  (let* ((buffer-already-exists-p (buffer-live-p (oref this buf)))
         (buffer (cl-call-next-method)))
    (when buffer
      (with-current-buffer buffer
        (unless buffer-already-exists-p
          (slack-buffer-goto-initial-position this))
        ;; "0" is the Slack API sentinel for "no messages read yet"
        (unless (string= "0" (slack-buffer-last-read this))
          (slack-buffer-update-marker-overlay this))))
    buffer))

(cl-defmethod slack-buffer-goto-initial-position ((this slack-message-buffer))
  "Move point to where THIS buffer should open.
That is the prompt when the team marks messages as read immediately, and the
last-read message otherwise."
  (let ((last-read (slack-buffer-last-read this)))
    (cond
     ((slack-team-mark-as-read-immediatelyp (slack-buffer-team this))
      (goto-char (marker-position lui-input-marker)))
     ((or (string= "0" last-read)
          (null (slack-buffer-goto last-read)))
      (goto-char (point-max))))))

(cl-defmethod slack-buffer-visible-message-p ((this slack-message-buffer) message)
  "Return non-nil when MESSAGE should be shown in THIS buffer."
  (slack-message-visible-p message (slack-buffer-team this)))

(cl-defmethod slack-buffer-insert-messages ((this slack-message-buffer) messages
                                            &optional filter-by-oldest not-tracked-p)
  "Insert MESSAGES into THIS buffer, updating latest and oldest markers.
FILTER-BY-OLDEST selects messages older than `oldest' rather than
newer than `latest'.  NOT-TRACKED-P suppresses tracking faces for
inserted messages."
  (with-slots (latest oldest) this
    (let* ((latest-message (car (last messages)))
           (oldest-message (car messages)))
      (cl-loop for m in messages
               with prev-message = nil
               do (when (and (if filter-by-oldest
                                 (or (null oldest)
                                     (string< (slack-ts m) oldest))
                               (or (null latest)
                                   (string< latest (slack-ts m))))
                             (slack-buffer-visible-message-p this m))
                    (slack-buffer-insert this m not-tracked-p prev-message)
                    (setq prev-message m)))
      (when latest-message
        (slack-buffer-update-latest this (slack-ts latest-message)))
      (when oldest-message
        (slack-buffer-update-oldest this oldest-message)))))

(cl-defmethod slack-buffer-insert-message-list ((this slack-message-buffer) messages)
  "Insert MESSAGES, oldest first, exactly as given.
Unlike `slack-buffer-insert-messages' nothing is skipped by comparing
timestamps with what the buffer showed before: the caller says what to draw and
where, which is what lets one buffer hold several blocks of history.
The first message never merges into the one drawn above it, since that one may
belong to a different block, on the other side of a gap."
  (cl-loop for m in messages
           with prev = nil
           with first-p = t
           do (when (slack-buffer-visible-message-p this m)
                (slack-buffer-insert this m t prev first-p)
                (setq prev m
                      first-p nil)))
  (slack-if-let* ((oldest (car messages)))
      (slack-buffer-update-oldest this oldest))
  (slack-if-let* ((latest (car (last messages))))
      (slack-buffer-update-latest this (slack-ts latest))))

(cl-defmethod slack-buffer-insert-gap ((_this slack-message-buffer) top bottom)
  "Draw the marker for the hole between messages TOP and BOTTOM."
  (let ((lui-time-stamp-position nil)
        (str (concat
              (propertize (format "  %s\n" slack-message-gap-load-newer-string)
                          'face 'slack-message-gap-button-face
                          'keymap slack-message-gap-load-newer-keymap
                          'help-echo "RET: load the messages that follow the block above")
              (propertize (format "  %s\n" slack-message-gap-string)
                          'face 'slack-message-gap-face)
              (propertize (format "  %s\n" slack-message-gap-load-older-string)
                          'face 'slack-message-gap-button-face
                          'keymap slack-message-gap-load-older-keymap
                          'help-echo "RET: load the messages before the block below"))))
    (lui-insert-with-text-properties str
                                     'slack-gap (cons top bottom)
                                     'not-tracked-p t)))

(cl-defmethod slack-buffer-render-history ((this slack-message-buffer))
  "Draw every block of loaded history, with a gap marker in each hole.
With a single block this is what the buffer always looked like: one
\(load more) at the top followed by the messages."
  (let ((room (slack-buffer-room this)))
    (if (oref room history-start-reached)
        (let ((lui-time-stamp-position nil))
          (lui-insert "(no more messages)" t))
      (slack-buffer-insert-load-more this))
    (slack-buffer-insert-history-blocks
     this (slack-room-sorted-messages room))))

(cl-defmethod slack-buffer-insert-history-blocks ((this slack-message-buffer)
                                                  messages)
  "Insert MESSAGES, oldest first, with a gap marker in each hole of the history.
The holes are the ones between the room's message ranges; see \"Message
ranges\" in slack-room.el.  A message strictly inside a hole is skipped, since
filling the hole draws it.  Every other message is drawn, one outside all the
ranges included, so nothing the room holds is hidden unless a hole says so."
  (let ((gaps (slack-room-gaps (slack-buffer-room this)))
        (pending nil))
    (dolist (m messages)
      (let ((ts (slack-ts m)))
        ;; M sits at or below the bottom of the next hole: close the block
        ;; drawn so far and put the marker for that hole under it
        (while (and gaps (not (string< ts (cdr (car gaps)))))
          (slack-buffer-insert-message-list this (nreverse pending))
          (setq pending nil)
          (slack-buffer-insert-gap this (car (car gaps)) (cdr (car gaps)))
          (setq gaps (cdr gaps)))
        (unless (and gaps (string< (car (car gaps)) ts))
          (push m pending))))
    (slack-buffer-insert-message-list this (nreverse pending))
    (dolist (gap gaps)
      (slack-buffer-insert-gap this (car gap) (cdr gap)))))

(cl-defmethod slack-buffer-init-buffer ((this slack-message-buffer))
  "Initialize and return the display buffer for THIS."
  (let ((buf (cl-call-next-method)))
    (with-current-buffer buf
      (slack-message-buffer-mode)
      (slack-buffer-set-current-buffer this)
      (goto-char (point-min))
      (slack-buffer-render-history this))
    buf))

(defun slack-message-buffer-render-history-state (object state)
  "Render OBJECT's room history and shared page status from STATE.
Each hole in the room's history gets a gap marker; see
`slack-buffer-insert-history-blocks'."
  (let* ((room (slack-buffer-room object))
         (messages (slack-room-sorted-messages room))
         (continuation (or (slack-page-state-continuation state) ""))
         (input-offset (when (>= (point) (marker-position lui-input-marker))
                         (- (point) (marker-position lui-input-marker))))
         (message-ts (get-text-property (point) 'ts))
         (output-offset (- (point) (point-min))))
    (oset object cursor continuation)
    (oset object oldest nil)
    (oset object latest nil)
    (slack-buffer-delete-overlay object)
    (slack-buffer-widen
      (let ((inhibit-read-only t))
        (delete-region (point-min) (marker-position lui-output-marker))
        (set-marker lui-output-marker (point-min))
        (goto-char lui-output-marker)
        (slack-buffer-with-deferred-hooks
          (when (< 0 (length continuation))
            (slack-buffer-insert-load-more object))
          (when (and (slack-page-state-loaded-p state)
                     (eq 'ready (slack-page-state-status state))
                     (or (null messages)
                         (= 0 (length continuation))))
            (let ((lui-time-stamp-position nil))
              (lui-insert (if messages
                              "(no more messages)"
                            "(no messages)")
                          t)))
          (slack-buffer-insert-history-blocks object messages))
        (goto-char lui-output-marker)
        (slack-buffer-insert-page-status object state)
        (set-marker lui-output-marker (point))))
    (slack-buffer-update-marker-overlay object)
    (cond
     (input-offset
      (goto-char (min (point-max)
                      (+ (marker-position lui-input-marker) input-offset))))
     ((and message-ts (slack-buffer-goto message-ts)))
     (t
      (goto-char (min (+ (point-min) output-offset)
                      (marker-position lui-output-marker)))))
    (slack-buffer-mark-if-visible object)))

(cl-defmethod slack-buffer-mark-if-visible ((this slack-message-buffer))
  "Mark the room of THIS as read when the current frame shows its buffer.
For history that arrives after the buffer was shown."
  (when (and (slack-buffer-in-current-frame (oref this buf))
             (not (buffer-local-value 'slack-message-buffer--mark-pending
                                      (oref this buf))))
    (slack-buffer-mark-latest-as-read this)))

(cl-defmethod slack-buffer-redraw ((this slack-message-buffer))
  "Throw the drawn history away and draw it again from the room.
Needed when the room gained a whole new block of history, for instance after
jumping to an old message: the blocks and holes change everywhere, so patching
the buffer in place would be more work than starting over.
A buffer presented from the room's history state is drawn again by
`slack-message-buffer-render-history-state', which keeps its page status row
and its load-more line in step with that state."
  (with-current-buffer (slack-buffer-buffer this)
    (if slack-buffer-page-presentation-token
        (slack-message-buffer-render-history-state
         this (oref (slack-buffer-room this) history-state))
      ;; deleting the drawn history drags point down to its start, so
      ;; remember where the cursor was and go back there afterwards;
      ;; restore outside `slack-buffer-widen', which is a `save-excursion'
      (let ((current-ts (slack-get-ts))
            (prompt-offset (when (>= (point) (marker-position lui-output-marker))
                             (- (point) (marker-position lui-output-marker))))
            (cur-point (point)))
        (slack-buffer-widen
         (let ((inhibit-read-only t))
           (slack-buffer-delete-overlay this)
           ;; everything before the output marker is drawn history; the prompt
           ;; and whatever the user is typing live after it and must survive
           (delete-region (point-min) (marker-position lui-output-marker))
           (oset this oldest nil)
           (oset this latest nil)
           (slack-buffer-render-history this)
           (slack-buffer-update-marker-overlay this)))
        (cond
         (current-ts (slack-buffer-goto current-ts))
         (prompt-offset (goto-char (+ (marker-position lui-output-marker)
                                      prompt-offset)))
         (t (goto-char (min cur-point (point-max)))))))))

(cl-defmethod slack-buffer-update ((this slack-message-buffer) message &key replace)
  "Update THIS buffer with MESSAGE after new data arrives.
With REPLACE non-nil, replace the rendered message instead of appending."
  (let ((buffer (slack-buffer-buffer this)))
    (when (slack-buffer-in-current-frame buffer)
      (slack-buffer-mark-as-read-up-to this (slack-ts message)))
    (if replace (slack-buffer-replace this message)
      (with-current-buffer buffer
        (slack-buffer-insert-messages this (list message))))))

(cl-defmethod slack-buffer-display-message-compose-buffer ((this slack-message-buffer))
  "Open a compose buffer targeting THIS buffer."
  (let ((buf (slack-create-room-message-compose-buffer (slack-buffer-room this)
                                                       (slack-buffer-team this))))
    (slack-buffer-display buf)))

(cl-defmethod slack-buffer-update-latest ((this slack-message-buffer) latest)
  "Record LATEST as the newest inserted timestamp for THIS buffer."
  (with-slots ((prev-latest latest)) this
    (if (or (null prev-latest)
            (string< prev-latest latest))
        (setq prev-latest latest))))

(cl-defmethod slack-create-message-buffer ((room slack-room) cursor team)
  "Return the `slack-message-buffer' for ROOM and TEAM, creating if absent.
CURSOR is the pagination cursor for fetching older messages."
  (slack-if-let* ((buffer (slack-buffer-find 'slack-message-buffer team room)))
      buffer
    (let ((buf (slack-message-buffer :room-id (oref room id)
                                     :team-id (oref team id)
                                     :cursor cursor)))
      (slack-buffer-cache-team buf team)
      buf)))


(cl-defmethod slack-buffer-update-oldest ((this slack-message-buffer) message)
  "Record MESSAGE's timestamp as the oldest inserted timestamp for THIS."
  (when (and message (or (null (oref this oldest))
                         (string< (slack-ts message) (oref this oldest))))
    (oset this oldest (slack-ts message))))

(cl-defmethod slack-buffer-load-missing-messages ((this slack-message-buffer))
  "Fetch and insert any new messages since the latest known one in THIS."
  (let* ((team (slack-buffer-team this))
         (room (slack-buffer-room this))
         (latest-message (car (last (slack-room-sorted-messages room))))
         (latest (and latest-message (slack-ts latest-message))))

    (cl-labels
        ((paginate (cursor)
                   (slack-conversations-history room team
                                                :oldest latest
                                                :cursor cursor
                                                :after-success #'after-success))
         (after-success (messages next-cursor &optional _has-more)
                        (slack-room-set-messages room messages team)
                        ;; everything from the message we already had up to the
                        ;; newest one that came back is now loaded in one piece
                        (slack-room-record-fetched-range room messages
                                                         :oldest latest)
                        (if (and next-cursor (< 0 (length next-cursor)))
                            (paginate next-cursor)
                          (write-messages)))
         (write-messages ()
                         ;; The fetch is async; the buffer may have been
                         ;; killed in the meantime. slack-buffer-buffer
                         ;; would re-create it, so check liveness instead.
                         (when (buffer-live-p (oref this buf))
                           (let* ((messages (slack-room-sorted-messages room)))
                             (with-current-buffer (oref this buf)
                               (let ((inhibit-read-only t))
                                 (slack-buffer-delete-overlay this))
                               (slack-buffer-insert-messages this messages nil t)
                               (slack-buffer-goto (slack-buffer-last-read this))
                               (slack-buffer-update-marker-overlay this)
                               (slack-buffer-mark-if-visible this))))))
      (slack-conversations-history room team
                                   :oldest latest
                                   :after-success #'after-success))))

(cl-defmethod slack-buffer-load-more ((this slack-message-buffer))
  "Fetch additional history to display in THIS buffer.
Point is restored via the ts at (or after) point: a numeric offset
would be stale once history is inserted above it."
  (let* ((room (slack-buffer-room this))
         (state (oref room history-state)))
    (when (and (< 0 (length (oref this cursor)))
               (not slack-buffer--loading-more-p)
               (eq 'ready (slack-page-state-status state)))
      (setq slack-buffer--loading-more-p t)
      (let* ((buffer (current-buffer))
             (oldest (oref this oldest))
             (team (slack-buffer-team this))
             (requested-cursor (oref this cursor))
             (requested-generation (slack-page-state-generation state))
             (start-snapshot (slack-room-history-start-snapshot room))
             (active-cursor requested-cursor)
             (primary-committed-p nil)
             (finished-p nil)
             (current-ts
              (or (get-text-property (point) 'ts)
                  (let ((change
                         (next-single-property-change (point) 'ts)))
                    (when change
                      (get-text-property change 'ts))))))
        (cl-labels
            ((request-current-p ()
               (and (= requested-generation
                       (slack-page-state-generation state))
                    (eq 'ready (slack-page-state-status state))
                    (equal active-cursor
                           (slack-page-state-continuation state))
                    (equal active-cursor (oref this cursor))))
             (release-snapshot ()
               (when start-snapshot
                 (slack-room-history-release-snapshot room start-snapshot)
                 (setq start-snapshot nil)))
             (finish ()
               (unless finished-p
                 (setq finished-p t)
                 (release-snapshot)
                 (when (buffer-live-p buffer)
                   (with-current-buffer buffer
                     (setq slack-buffer--loading-more-p nil)))))
             (fail (&rest errors)
               (unless finished-p
                 (message "Slack: failed to load more messages: %s"
                          (slack-buffer--normalize-page-error errors))
                 (finish)))
             (update-buffer (messages)
               ;; The fetch is async; the buffer may have been killed in the
               ;; meantime.  Do not ask `slack-buffer-buffer' to recreate it.
               (when (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (slack-buffer-widen
                    (let ((inhibit-read-only t))
                      (goto-char (point-min))
                      (slack-if-let*
                          ((loading-message-end
                            (slack-buffer-loading-message-end-point this)))
                          (progn
                            (slack-buffer-delete-overlay this)
                            (delete-region (point-min) loading-message-end))
                        (message "loading-message-end not found, oldest: %s"
                                 oldest))
                      (set-marker lui-output-marker (point-min))
                      (if (< 0 (length (oref this cursor)))
                          (slack-buffer-insert-load-more this)
                        (let ((lui-time-stamp-position nil))
                          (lui-insert "(no more messages)" t)))
                      (slack-buffer-insert-messages this messages t t)
                      (lui-recover-output-marker)
                      (slack-buffer-update-marker-overlay this)))
                   (when current-ts
                     (slack-buffer-goto current-ts)))))
             (primary (messages next-cursor &optional _has-more)
               (unwind-protect
                   (when (and (not finished-p)
                              (not primary-committed-p)
                              (request-current-p))
                     (condition-case pagination-error
                         (progn
                           ;; No asynchronous work occurs between this currentness
                           ;; check and the state commit.  Mutate the room first so
                           ;; a cache error cannot publish a value it never stored.
                           (let ((block-oldest
                                  (car (car (last (slack-room-ranges room))))))
                             (slack-room-merge-history-extension
                              room messages team start-snapshot)
                             ;; The page continues the newest block of
                             ;; history downwards, so it joins that block.
                             (slack-room-record-fetched-range
                              room messages
                              :latest block-oldest
                              :reached-start
                              (not (and next-cursor
                                        (< 0 (length next-cursor))))))
                           (let ((merged-messages
                                  (slack-room-sorted-messages room)))
                             (when (slack-page-state-commit-extension
                                    state requested-generation requested-cursor
                                    merged-messages next-cursor
                                    (and next-cursor
                                         (< 0 (length next-cursor))))
                               (setq primary-committed-p t)
                               (setq active-cursor next-cursor)
                               (oset this cursor next-cursor)
                               (update-buffer merged-messages))))
                       (error (funcall #'fail pagination-error))))
                 (release-snapshot)))
             (hydrated (&rest _ignored)
               (unless finished-p
                 (unwind-protect
                     (when (and (request-current-p)
                                (buffer-live-p buffer))
                       (with-current-buffer buffer
                         (slack-message-buffer-render-history-state
                          this state)))
                   (finish)))))
          (condition-case request-error
              (slack-conversations-history
               room team
               :cursor requested-cursor
               :on-primary-page #'primary
               :after-success #'hydrated
               :on-error #'fail)
            (error (funcall #'fail request-error))))))))

(cl-defmethod slack-buffer-new-messages-between ((this slack-message-buffer)
                                                 messages after before)
  "MESSAGES strictly between the timestamps AFTER and BEFORE, oldest first.
Requests are inclusive of their bounds, and asking for newer messages can
overshoot into the next block, so the reply usually repeats messages that are
already on screen.  Either bound may be nil, meaning \"no limit on that side\"."
  (let ((ret (cl-remove-if-not
              #'(lambda (m)
                  (let ((ts (slack-ts m)))
                    (and (or (null after) (string< after ts))
                         (or (null before) (string< ts before))
                         (slack-buffer-visible-message-p this m))))
              messages)))
    (cl-sort (copy-sequence ret) #'string< :key #'slack-ts)))

(defun slack-buffer--gap-region (top bottom)
  "Where the gap marker for the hole between TOP and BOTTOM sits.
Returns a (START . END) pair, or nil when that marker is not on screen."
  (save-excursion
    (goto-char (point-min))
    (let ((start nil))
      (while (and (null start) (< (point) (point-max)))
        (let ((gap (get-text-property (point) 'slack-gap)))
          (if (and gap
                   (equal (car gap) top)
                   (equal (cdr gap) bottom))
              (setq start (point))
            (goto-char (or (next-single-property-change (point) 'slack-gap)
                           (point-max))))))
      (when start
        (cons start (or (next-single-property-change start 'slack-gap)
                        (point-max)))))))

(cl-defmethod slack-buffer-remaining-gap ((this slack-message-buffer) top bottom)
  "What is left of the hole between TOP and BOTTOM, or nil once it closed."
  (cl-find-if #'(lambda (gap)
                  (and (not (string< (car gap) top))
                       (not (string< bottom (cdr gap)))))
              (slack-room-gaps (slack-buffer-room this))))

(cl-defmethod slack-buffer-fill-gap ((this slack-message-buffer) top bottom direction)
  "Load a page of the hole between messages TOP and BOTTOM.
DIRECTION is `older' to fill upward from the block below the hole, or `newer'
to fill downward from the block above it.

The two directions ask differently, because of how the API windows work:

  older:  oldest=TOP latest=BOTTOM  -> the newest page inside the hole, and
                                       has_more nil means the hole is now full
  newer:  oldest=TOP                -> the oldest page after TOP.  No upper
                                       bound on purpose: given both bounds
                                       Slack answers from the BOTTOM end again,
                                       which is the other button's job.

Either way the page is contiguous, so it is recorded as a range, and the ranges
work out by themselves whether the hole is now closed (see slack-room.el)."
  (let ((team (slack-buffer-team this))
        (room (slack-buffer-room this)))
    (cl-labels
        ((after-success (messages _cursor &optional has-more)
                        (slack-room-set-messages room messages team)
                        (let* ((complete (not has-more))
                               (lo (if (eq direction 'older)
                                       ;; an exhausted window really did reach
                                       ;; TOP, even if no message sits there
                                       (if complete
                                           top
                                         (slack-messages-oldest-ts messages))
                                     top))
                               (hi (if (eq direction 'older)
                                       bottom
                                     (or (slack-messages-latest-ts messages)
                                         ;; nothing after TOP at all: the hole
                                         ;; was empty, so close it
                                         (and complete bottom)))))
                          (when (and lo hi)
                            (slack-room-add-range room lo hi)))
                        (slack-buffer-redraw-gap this top bottom direction messages)))
      (if (eq direction 'older)
          (slack-conversations-history room team
                                       :oldest top
                                       :latest bottom
                                       :inclusive "true"
                                       :after-success #'after-success)
        (slack-conversations-history room team
                                     :oldest top
                                     :inclusive "true"
                                     :after-success #'after-success)))))

(cl-defmethod slack-buffer-redraw-gap ((this slack-message-buffer)
                                       top bottom direction messages)
  "Replace the gap marker between TOP and BOTTOM with what was just fetched.
Only that marker's region is touched, so the rest of the buffer, images
included, is left alone.  New messages go below a marker that was filled from
the older side and above one filled from the newer side, which is where they
belong in time.  When the hole closed, no marker comes back."
  (with-current-buffer (slack-buffer-buffer this)
    (slack-buffer-widen
     (let* ((inhibit-read-only t)
            (region (slack-buffer--gap-region top bottom))
            (remaining (slack-buffer-remaining-gap this top bottom))
            (new-messages (slack-buffer-new-messages-between this messages
                                                             top bottom)))
       (if (null region)
           ;; the marker is gone (the buffer was redrawn under us): rebuild
           (slack-buffer-redraw this)
         (delete-region (car region) (cdr region))
         (unwind-protect
             (progn
               (set-marker lui-output-marker (car region))
               (if (eq direction 'newer)
                   (progn
                     (slack-buffer-insert-message-list this new-messages)
                     (when remaining
                       (slack-buffer-insert-gap this
                                                (car remaining)
                                                (cdr remaining))))
                 (when remaining
                   (slack-buffer-insert-gap this
                                            (car remaining)
                                            (cdr remaining)))
                 (slack-buffer-insert-message-list this new-messages)))
           (lui-recover-output-marker))
         (slack-buffer-update-marker-overlay this)
         ;; stay where the user clicked
         (slack-buffer-goto (if (eq direction 'older) bottom top)))))))

(defun slack-message-gap-load-older ()
  "Load the messages right before the block below the gap at point."
  (interactive)
  (slack-if-let* ((gap (get-text-property (point) 'slack-gap))
                  (buffer slack-current-buffer))
      (slack-buffer-fill-gap buffer (car gap) (cdr gap) 'older)))

(defun slack-message-gap-load-newer ()
  "Load the messages right after the block above the gap at point."
  (interactive)
  (slack-if-let* ((gap (get-text-property (point) 'slack-gap))
                  (buffer slack-current-buffer))
      (slack-buffer-fill-gap buffer (car gap) (cdr gap) 'newer)))

(cl-defmethod slack-buffer-display-pins-list ((this slack-message-buffer))
  "Open the pinned-items buffer for THIS buffer."
  (let ((team (slack-buffer-team this))
        (room (slack-buffer-room this)))
    (slack-pinned-items-buffer--present room team t)))

(cl-defmethod slack-buffer-display-user-profile ((this slack-message-buffer))
  "Display the selected user's profile from THIS buffer."
  (let ((team (slack-buffer-team this))
        (room (slack-buffer-room this)))
    (cl-labels
        ((success (members next-cursor)
                  (let ((candidates (cl-remove-if #'null
                                                  (cl-loop for member in members
                                                           collect (slack-if-let*
                                                                       ((user (slack-user--find member team))
                                                                        (not-hidden (not (slack-user-hidden-p user))))
                                                                       (cons (slack-user-label user team)
                                                                             user)))))
                        (selected nil))
                    (when (< 0 (length next-cursor))
                      (setq candidates
                            (append candidates
                                    (list (cons slack-next-page-token
                                                slack-next-page-token)))))
                    (setq selected (completing-read "Select user: " candidates nil t))
                    (if (equal slack-next-page-token selected)
                        (request next-cursor)
                      (slack-if-let* ((candidate (cl-assoc selected candidates :test #'string=))
                                      (user (cdr-safe candidate)))
                          (slack-buffer-display
                           (slack-create-user-profile-buffer
                            team
                            (plist-get user :id)))))))
         (request (cursor)
           (slack-conversations-members
            room team cursor #'success)))
      (request nil))))

(cl-defmethod slack-buffer-delete-overlay ((this slack-message-buffer))
  "Delete the new-message marker overlay in THIS buffer if present."
  (when (oref this marker-overlay)
    (delete-overlay (oref this marker-overlay))))

(cl-defmethod slack-buffer-update-marker-overlay ((this slack-message-buffer))
  "Move the new-message marker overlay in THIS buffer to the last-read boundary.
Use THIS buffer's own buffer object: a name lookup would resolve to
the first same-named buffer, which belongs to another team when two
teams share a channel name."
  (let ((buf (and (buffer-live-p (oref this buf)) (oref this buf))))
    (and buf (with-current-buffer buf
               (let* ((last-read (slack-buffer-last-read this))
                      (beg (slack-buffer-ts-eq (point-min) (point-max) last-read))
                      (end (and beg
                                (<= (point-min) beg)
                                (next-single-property-change beg 'ts))))
                 (when (and beg end
                            (<= end (point-max)))
                   (let ((overlays (overlay-lists))
                         (overlay-props 'slack-new-message-marker-overlay)
                         (after-string (propertize "New Message"
                                                   'face
                                                   'slack-new-message-marker-face)))
                     (dolist (ov (append (car overlays)
                                         (cdr overlays)))
                       (when (overlay-get ov overlay-props)
                         (delete-overlay ov)))

                     (oset this marker-overlay (make-overlay beg end))
                     (overlay-put (oref this marker-overlay)
                                  overlay-props
                                  t)
                     (overlay-put (oref this marker-overlay)
                                  'after-string
                                  (format "%s\n" after-string)))))))))

(cl-defmethod slack-file-upload-params ((this slack-message-buffer))
  "Return the HTTP parameters used to upload from THIS buffer."
  (let ((team (slack-buffer-team this))
        (room (slack-buffer-room this)))
    (list (cons "channels"
                (mapconcat #'identity
                           (slack-file-select-sharing-channels
                            (slack-room-label room team)
                            team)
                           ",")))))

(cl-defmethod slack-buffer-next-message ((this slack-message-buffer) message)
  "Return the visible message that immediately follows MESSAGE in THIS buffer."
  (let ((room (slack-buffer-room this))
        (ts (slack-ts message)))
    (cl-loop for m in (reverse (slack-room-sorted-messages room))
             with next = nil
             do (when (slack-buffer-visible-message-p this m)
                  (if (string= (slack-ts m) ts)
                      (cl-return next)
                    (setq next m))))))

(cl-defmethod slack-buffer-prev-message ((this slack-message-buffer) message)
  "Return the visible message that immediately precedes MESSAGE in THIS buffer."
  (let* ((room (slack-buffer-room this))
         (current-ts (slack-ts message)))
    (cl-loop for ts in (reverse (oref room message-ids))
             do (when (string< ts current-ts)
                  (slack-if-let* ((message (slack-room-find-message room ts))
                                  (visible-p (slack-buffer-visible-message-p this message)))
                      (cl-return message))))))

(cl-defmethod slack-buffer-merge-message-p ((this slack-message-buffer) message prev)
  "Return non-nil when MESSAGE should render merged with PREV in THIS buffer."
  (let ((team (slack-buffer-team this)))
    (and prev
         (and (not (slack-message-starred-p message))
              (not (slack-message-starred-p prev))
              (not (slack-reply-broadcast-message-p message))
              (null (oref message thread-ts))
              (null (oref prev thread-ts))
              (let ((prev-user (slack-user-find prev team))
                    (current-user (slack-user-find message team)))
                (and (not (null prev-user))
                     (not (null current-user))
                     (equal prev-user current-user)))
              (let ((prev-day (time-to-day-in-year (slack-message-time-stamp
                                                    prev)))
                    (current-day (time-to-day-in-year (slack-message-time-stamp
                                                       message))))
                (eq prev-day current-day))))))

(cl-defmethod slack-buffer-message-text ((this slack-message-buffer) message merge-message-p)
  "Return the rendered text for MESSAGE in THIS buffer.
When MERGE-MESSAGE-P is non-nil, strip the user/avatar header so
the message blends with the previous one."
  (let* ((team (slack-buffer-team this))
         (text (slack-message-to-string message team)))
    (slack-buffer--apply-message-keymap
     (slack-buffer--render-native-emoji-string
      (or (and merge-message-p
               (slack-if-let*
                   ((end (next-single-property-change
                          0 'slack-message-header text)))
                   (substring text (1+ end))))
          text)))))

(cl-defmethod slack-buffer-insert ((this slack-message-buffer) message
                                   &optional not-tracked-p prev-message no-merge-p)
  "Insert a rendered representation of MESSAGE for THIS buffer.
NOT-TRACKED-P suppresses tracking faces.  PREV-MESSAGE is the previous
message used to decide whether to merge headers.
With NO-MERGE-P, never fold MESSAGE into the message drawn above it: the caller
knows the two are not neighbours, which happens at the top of a block of
history sitting under a gap marker."
  (let* ((lui-time-stamp-format "[%Y-%m-%d %H:%M] ")
         (lui-time-stamp-time (slack-message-time-stamp message))
         (team (slack-buffer-team this))
         (ts (slack-ts message))
         (prev (unless no-merge-p
                 (or prev-message (slack-buffer-prev-message this message))))
         (merge-message-p (slack-buffer-merge-message-p this message prev))
         (text (slack-buffer-message-text this message merge-message-p))
         (beg (marker-position lui-output-marker)))
    (when merge-message-p
      (save-excursion
        (goto-char lui-output-marker)
        (slack-if-let*
            ((inhibit-read-only t)
             (ts (slack-ts prev))
             (prev-message-end (cl-loop for i from (marker-position lui-output-marker) downto (point-min)
                                        if (string= (get-text-property i 'ts)
                                                    ts)
                                        return i)))
            (delete-region (1+ prev-message-end)
                           (marker-position lui-output-marker)))))
    (lui-insert-with-text-properties
     text
     'merged-message-p merge-message-p
     'not-tracked-p not-tracked-p
     'ts ts
     'slack-last-ts lui-time-stamp-last
     'cursor-sensor-functions '(slack-buffer-subscribe-cursor-event))
     (lui-insert "" t)
     (slack-message-fold--maybe-auto-fold beg (marker-position lui-output-marker))
     (when (and team (slack-team-animate-image-p team))
       (slack-buffer-animate-images (slack-buffer-buffer this)))))

(cl-defmethod slack-buffer-replace ((this slack-message-buffer) message)
  "Replace the rendered MESSAGE in THIS buffer."
  (with-current-buffer (slack-buffer-buffer this)
    (let* ((prev (slack-buffer-prev-message this message))
           (merge-message-p (slack-buffer-merge-message-p this message prev))
           (ts (slack-ts message))
           (text (slack-buffer-message-text this
                                            message
                                            merge-message-p)))
      (save-excursion
        (goto-char (point-max))
        (while (> (lui-backward-message) (point-min))
          (when (equal (get-text-property (point) 'ts) ts)
            (let ((merged-message-p
                   (get-text-property (point) 'merged-message-p)))
              (when (and (not merge-message-p) merged-message-p)
                (unwind-protect
                    (progn
                      (setq lui-output-marker (point-marker))
                      (let ((lui-time-stamp-position nil))
                        (lui-insert "" t)))
                  (lui-recover-output-marker))
                (goto-char (next-single-char-property-change
                            (point) 'lui-message-id)))

              (when (and (not merged-message-p) merge-message-p)
                (let ((beg (previous-single-property-change
                            (point) 'lui-message-id))
                      (inhibit-read-only t))
                  (when beg
                    (delete-region beg (point))))))

            (lui-replace-message text)
            (let ((inhibit-read-only t)
                  (end (next-single-property-change
                        (point) 'lui-message-id)))
              (when end
                (put-text-property (point) end
                                   'merged-message-p
                                   merge-message-p))
              (slack-message-fold--maybe-auto-fold
               (point) (or end (point-max))))
            (slack-if-let*
                ((next (slack-buffer-next-message this
                                                  message))

                 (next-message-point
                  (slack-buffer-ts-eq (point) (point-max)
                                      (slack-ts next))))
                (let ((merged-message-p
                       (get-text-property next-message-point
                                          'merged-message-p))
                      (merge-message-p
                       (slack-buffer-merge-message-p this
                                                     next
                                                     message)))

                  (unless (eq merged-message-p merge-message-p)
                    (slack-buffer-replace this next)))))))))

  (slack-buffer-update-marker-overlay this)
  (let ((team (slack-buffer-team this)))
    (when (and team (slack-team-animate-image-p team))
      (slack-buffer-animate-images (slack-buffer-buffer this)))))

(defun slack-message-buffer-detect-ts-changed ()
  "Run per-message hooks when point moves to a different message timestamp."
  (slack-if-let* ((buffer slack-current-buffer)
                  (room-buffer-p (cl-typep buffer 'slack-room-buffer))
                  (current-ts (slack-get-ts))
                  (team (slack-buffer-team buffer)))
      (let ((prev-ts (oref buffer cursor-event-prev-ts)))
        (when (or (null prev-ts)
                  (not (string= prev-ts current-ts)))
          (oset buffer cursor-event-prev-ts current-ts)
          (when (slack-team-animate-image-p team)
            (slack-buffer-animate-image current-ts)
            (slack-buffer-cancel-animate-image prev-ts))
          (unless (slack-team-mark-as-read-immediatelyp team)
            (slack-buffer-update-mark buffer))))))

(defun slack-buffer-get-images (ts)
  "Return image display specs attached to the message at TS in current buffer."
  (when ts
    (slack-if-let* ((room (slack-buffer-room slack-current-buffer))
                    (beg (slack-buffer-ts-eq (point-min) (point-max) ts))
                    (end (next-single-property-change
                          beg 'ts nil (point-max))))
        (let ((images (make-hash-table :test 'equal))
              (current beg))
          (while (< current end)
            (let ((prop (or (get-text-property current
                                               'emojify-display)
                            (get-text-property current
                                               'slack-image-display))))
              (when prop
                (let ((image (if (eq 'image (car prop))
                                 prop
                               (cl-find-if #'(lambda (e)
                                               (and (listp e)
                                                    (eq 'image (car e))))
                                           prop))))
                  (puthash (plist-get (cdr image) :file)
                           image
                           images))))
            (setq current
                  (min (next-single-property-change
                        current 'emojify-display nil end)
                       (next-single-property-change
                        current 'slack-image-display nil end))))
          (hash-table-values images)))))

(defun slack-buffer-animate-image (ts)
  "Start animating any multi-frame images on the message at TS."
  (when (display-graphic-p)
    (slack-if-let* ((images (slack-buffer-get-images ts)))
        (cl-loop for image in images
                 do (when image
                      (slack-if-let* ((data (and image (image-multi-frame-p image)))
                                      (count (car data))
                                      (delay (cdr data)))
                          ;; GIFs with >200 frames are too expensive to animate
                          ;; in Emacs (blocks the UI); show them as stills.
                          (if (< 200 count)
                              (slack-if-let* ((buffer slack-current-buffer)
                                              (team (slack-buffer-team buffer)))
                                  (slack-log (format "Image too big to animate. metadata: %s"
                                                     data)
                                             team :level 'debug))
                            (image-animate image nil t))))))))

(defun slack-buffer-cancel-animate-image (ts)
  "Cancel any animation timers for multi-frame images on the message at TS."
  (when (and ts (display-graphic-p))
    (slack-if-let* ((images (slack-buffer-get-images ts)))
        (cl-loop for image in images
                 do (when (and image (image-multi-frame-p image))
                      (let ((timer (image-animate-timer image)))
                        (when (and timer (timerp timer))
                          (cancel-timer timer))))))))

(cl-defmethod slack-buffer--subscribe-cursor-event ((this slack-room-buffer)
                                                    _window
                                                    _prev-point
                                                    type)
  "Install a cursor-motion hook that subscribes to updates in THIS buffer.
TYPE is the cursor-sensor event type, either `entered' or `left'."
  (cond
   ((eq type 'entered)
    (add-hook 'post-command-hook
              #'slack-message-buffer-detect-ts-changed
              t t)
    (slack-message-buffer-detect-ts-changed))
   ((eq type 'left)
    (let ((prev-ts (oref this cursor-event-prev-ts)))
      (slack-buffer-cancel-animate-image prev-ts))
    (oset this cursor-event-prev-ts nil)
    (remove-hook 'post-command-hook
                 #'slack-message-buffer-detect-ts-changed
                 t))))

(defun slack-room-unread-threads ()
  "Deprecated alias that signals an error pointing to `slack-all-threads'."
  (interactive)
  (error "Deprecated.  use `slack-all-threads instead'"))

(defvar slack-message-thread-status-keymap
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] #'slack-thread-show-or-create)
    (define-key map (kbd "RET") #'slack-thread-show-or-create)
    map))

(defun slack-room-pins-list ()
  "Display the pinned-items buffer for the current room."
  (interactive)
  (slack-if-let* ((buf slack-current-buffer))
      (slack-buffer-display-pins-list buf)))

(defalias 'slack-display-user-profile-info #'slack-room-user-select)

(defun slack-room-user-select ()
  "Prompt to select a member of the current room and display their profile."
  (interactive)
  (slack-if-let* ((buf slack-current-buffer))
      (slack-buffer-display-user-profile buf)))

(defun slack-room-display (room team &optional success-callback)
  "Display TEAM ROOM before history loading completes.
Call SUCCESS-CALLBACK after supplemental identity hydration."
  (let* ((current-room (or (slack-room-find (oref room id) team) room))
         (state (oref current-room history-state))
         (buffer (slack-create-message-buffer
                  current-room
                  (or (slack-page-state-continuation state) "")
                  team)))
    (slack-room-cancel-history-prefetch current-room)
    (slack-buffer-present-page
     buffer state
     (lambda (generation success error)
       (slack-room-history-load
        current-room team generation success error))
     #'slack-message-buffer-render-history-state
     t
     (when (functionp success-callback)
       (lambda (_state) (funcall success-callback))))))

(defun slack-room-history-load (room team generation success error)
  "Load ROOM history for TEAM GENERATION through SUCCESS or ERROR."
  (let ((state (oref room history-state))
        start-snapshot)
    (cl-labels
        ((current-p ()
           (and (= generation (slack-page-state-generation state))
                (slack-page-state-in-flight-p state)))
         (release-snapshot ()
           (when start-snapshot
             (slack-room-history-release-snapshot room start-snapshot)
             (setq start-snapshot nil)))
         (fail (&rest errors)
           (release-snapshot)
           (when (current-p)
             (apply error errors)))
         (ready (&rest _ignored)
           (release-snapshot)
           (when (current-p)
             (slack-page-state-ready state generation)))
         (primary (messages cursor &optional _has-more)
           (unwind-protect
               (when (current-p)
                 (condition-case merge-error
                     (progn
                       (slack-room-merge-history-page
                        room messages team start-snapshot)
                       (slack-room-history-record-first-page
                        room messages cursor)
                       (funcall success
                                (slack-room-sorted-messages room)
                                cursor
                                (and cursor (< 0 (length cursor)))
                                t))
                   (error (fail merge-error))))
             (release-snapshot)))
         (request-history ()
           (when (current-p)
             (setq start-snapshot
                   (slack-room-history-start-snapshot room))
             (condition-case request-error
                 (slack-conversations-history
                  room team
                  :on-primary-page #'primary
                  :after-success #'ready
                  :on-error #'fail)
               (error (fail request-error)))))
         (opened (&rest _ignored)
           (request-history)))
      (if (slack-im-p room)
          (condition-case open-error
              (slack-conversations-open
               team
               :room room
               :on-success #'opened
               :on-error #'fail)
            (error (fail open-error)))
        (request-history)))))

(defun slack-room-history-record-first-page (room messages cursor)
  "Record MESSAGES, the newest page of ROOM's history, as one block.
The page replaces what the room's history state held, so the message ranges
start over from it: one block running from the oldest message of the page to
the newest message ROOM holds, since whatever is newer than the page arrived
live.  An empty CURSOR means the page reached the start of the history."
  (let* ((page-latest (slack-messages-latest-ts messages))
         (room-latest (car (last (oref room message-ids))))
         (latest (if (and page-latest room-latest
                          (string< page-latest room-latest))
                     room-latest
                   page-latest)))
    (oset room message-ranges '())
    (oset room history-start-reached nil)
    (slack-room-record-fetched-range
     room messages
     :latest latest
     :reached-start (not (and cursor (< 0 (length cursor)))))))

(cl-defmethod slack-room-update-buffer ((this slack-room) team message replace)
  "Update THIS room's message buffer on TEAM with MESSAGE, or REPLACE it."
  (slack-if-let* ((buffer (slack-buffer-find 'slack-message-buffer team this)))
      (slack-buffer-update buffer message :replace replace)
    (and slack-buffer-create-on-notify
         (slack-conversations-history
          this team
          :after-success #'(lambda (messages cursor &optional has-more)
                             (slack-room-set-messages this messages team)
                             (slack-room-record-fetched-range this messages
                                                              :reached-start (not has-more))
                             (tracking-add-buffer
                              (slack-buffer-buffer
                               (slack-create-message-buffer this cursor team))
                              (slack-messages-tracking-faces messages this team)))))))

(defun slack-select-unread-rooms ()
  "Prompt to pick an unread, non-muted room in the selected team and display it."
  (interactive)
  (let* ((team (slack-team-select))
         (_ (slack-team-ensure-conversations-loaded team))
         (rooms (cl-loop for team in (list team)
                         append (cl-remove-if
                                 #'(lambda (room)
                                     (or
                                      (not (slack-room-has-unread-p room team))
                                      (slack-room-muted-p room team)))
                                 (append (slack-team-ims team)
                                         (slack-team-groups team)
                                         (slack-team-channels team)))))
         (room (if (car rooms)
                   (slack-room-select rooms team)
                 (error "No unread rooms"))))
    (slack-room-display room team)))

(defun slack-select-rooms ()
  "Select a room to display."
  (interactive)
  (let* ((team (slack-team-select))
         (_ (slack-team-ensure-conversations-loaded team))
         (room (slack-room-select
                (cl-loop for team in (list team)
                         append (append (slack-team-ims team)
                                        (slack-team-groups team)
                                        (slack-team-channels team)))
                team)))
    (slack-room-display room team)))

(defun slack-message-redisplay ()
  "Refresh message at point."
  (interactive)
  (slack-if-let* ((ts (slack-get-ts))
                  (buf slack-current-buffer))
      (slack-buffer--replace buf ts)))

(defun slack-message-inspect ()
  "Print stats of message at point."
  (interactive)
  (slack-if-let* ((ts (slack-get-ts))
                  (buffer slack-current-buffer)
                  (team (slack-buffer-team buffer))
                  (room (slack-buffer-room buffer))
                  (message (slack-room-find-message room ts))
                  (text (slack-message--inspect message room team)))
      (message "%s" text)))

(cl-defmethod slack-message--inspect ((this slack-message) room team)
  "Return a multi-line string describing THIS message in ROOM for TEAM."
  (format "RAW: %s\nROOM: %s\nUSER: %s\nBOT: %S\nMESSAGE: %s\nATTACHMENTS: %s - %s\nFILES: %s - %s\nUSER_IDS: %s"
          (oref this text)
          (oref room id)
          (oref this user)
          (and (slot-exists-p this 'bot-id)
               (slot-boundp this 'bot-id)
               (oref this bot-id))
          (eieio-object-class this)
          (length (oref this attachments))
          (mapcar (lambda (e) (format "\n(CLASS: %s\nTITLE: %s\nPRETEXT: %s\nTEXT: %s\nIMAGE: %s\nTHUMBNAIL: %s\nFILES:%s)"
                                      (eieio-object-class e)
                                      (slack-unescape-channel
                                       (or (oref e title) "")
                                       team)
                                      (oref e pretext)
                                      (oref e text)
                                      (oref e image-url)
                                      (oref e thumb-url)
                                      (length (oref e files))))
                  (oref this attachments))
          (length (oref this files))
          (mapcar (lambda (e) (format "(TITLE: %s)"
                                      (oref e title)))
                  (oref this files))
          (slack-message-user-ids this)))

(defun slack-message-update-mark ()
  "Update Channel's last-read marker to this message."
  (interactive)
  (slack-if-let* ((buffer slack-current-buffer))
      (slack-buffer-update-mark buffer :force t)))

(cl-defmethod slack-thread-message-update-buffer ((message slack-message) room team replace)
  "Update the thread buffer for MESSAGE in ROOM on TEAM with MESSAGE, or REPLACE."
  (slack-if-let* ((buf (slack-buffer-find 'slack-thread-message-buffer team room (slack-thread-ts message))))
      (slack-buffer-update buf message :replace replace)
    (and slack-buffer-create-on-notify
         (cl-labels ((after-success (_next-cursor has-more)
                                    (tracking-add-buffer (slack-buffer-buffer
                                                          (slack-create-thread-message-buffer
                                                           room team (slack-thread-ts message) has-more))
                                                         slack-message-tracking-faces)))
           (slack-thread-replies message room team
                                 :after-success #'after-success)))))

(cl-defmethod slack-message-update-buffer ((this slack-message) team)
  "Insert THIS message into the room and any open thread buffer on TEAM."
  (slack-if-let* ((room (slack-room-find this team)))
      (progn
        (when (slack-message-visible-p this team)
          (slack-room-update-buffer room team this nil))
        (when (slack-thread-message-p this)
          (slack-thread-message-update-buffer this room team nil)))))

(cl-defmethod slack-message-replace-buffer ((this slack-message) team)
  "Replace THIS message in all buffers on TEAM showing it."
  (slack-if-let* ((room (slack-room-find this team)))
      (progn
        (slack-room-update-buffer room team this t)
        (when (slack-thread-message-p this)
          (slack-thread-message-update-buffer this room team t)))))

(cl-defmethod slack-message-replace-buffer ((this slack-file) team)
  "Replace THIS file in all buffers on TEAM showing it."
  (slack-if-let* ((buffer (slack-buffer-find
                           'slack-file-info-buffer team (oref this id))))
      (progn
        (oset buffer file this)
        (slack-buffer-update buffer)))
  (slack-if-let* ((buffer (slack-buffer-find 'slack-file-list-buffer team)))
      (slack-buffer-update buffer this :replace t)))

(defun slack-message-save-for-later ()
  "Save the message at point for later."
  (interactive)
  (slack-if-let* ((buffer slack-current-buffer))
      (progn
        (slack-buffer-add-star buffer (slack-get-ts))
        (message "Message saved for later"))))

(defalias 'slack-message-add-star 'slack-message-save-for-later)

(defun slack-message-toggle-save ()
  "Toggle save-for-later on the message at point.
Save the message when it is not currently saved; otherwise remove it
from the saved items list.  Slack keeps to-dos in that list too, so
removing a to-do deletes it; ask first, since
`slack-message-toggle-todo' moves a to-do to saved items instead."
  (interactive)
  (slack-if-let* ((ts (slack-get-ts))
                  (buffer slack-current-buffer)
                  (team (slack-buffer-team buffer)))
      (let* ((file-id (get-text-property (point) 'file-id))
             (room (and (not file-id) (slack-buffer-room buffer)))
             (item-type (cond (file-id "file") (room "message")))
             (item-id (or file-id (and room (oref room id))))
             (item (slack-star-find-item team ts item-type item-id))
             (todo-p (and item (slack-star-item-todo-p item))))
        (cond ((not (slack-ts-saved-p team ts item-type item-id))
               (slack-buffer-add-star buffer ts)
               (message "Message saved for later"))
              ((or (not todo-p)
                   (y-or-n-p "This message is a to-do; delete the to-do? "))
               (slack-buffer-remove-star buffer ts)
               (message (if todo-p
                            "To-do deleted"
                          "Message removed from saved")))))))

(defun slack-message-toggle-todo ()
  "Toggle whether the message at point is a to-do.
A message that is not a to-do is added to to-dos, whether or not it was
saved; a to-do is completed, which leaves the message neither a to-do
nor saved."
  (interactive)
  (slack-if-let* ((ts (slack-get-ts))
                  (buffer slack-current-buffer))
      (message "%s" (slack-buffer-toggle-todo buffer ts))))

(defun slack-message-pins-add ()
  "Pin the message at point to its room."
  (interactive)
  (slack-if-let* ((buf slack-current-buffer))
      (slack-buffer-pins-add buf (slack-get-ts))))

(defun slack-message-pins-remove ()
  "Unpin the message at point from its room."
  (interactive)
  (slack-if-let* ((buf slack-current-buffer))
      (slack-buffer-pins-remove buf (slack-get-ts))))

(defun slack-message-add-reaction ()
  "Add an emoji reaction to the message at point."
  (interactive)
  (slack-if-let* ((buf slack-current-buffer)
                  (team (slack-buffer-team buf))
                  (reaction (slack-message-reaction-input team)))
      (progn
        (slack-buffer-add-reaction-to-message buf
                                              reaction
                                              (slack-get-ts))
        nil)))

(defun slack-message-remove-reaction ()
  "Remove one of your reactions from the message at point."
  (interactive)
  (slack-if-let* ((buf slack-current-buffer))
      (slack-buffer-remove-reaction-from-message buf
                                                 (slack-get-ts))))

(defun slack-emoji-dwim ()
  "Select an emoji and use it the way the cursor suggests.
While typing, in the input area or in a compose or edit buffer, the
emoji is inserted at point, as `slack-insert-emoji' does.  On a message
it is sent as a reaction to that message, as `slack-message-add-reaction'
does.  The input area wins over the message under it, so typed text that
inherited a message timestamp still inserts."
  (interactive)
  (cond ((slack-buffer-in-input-area-p) (slack-insert-emoji))
        ((slack-get-ts) (slack-message-add-reaction))
        ((derived-mode-p 'lui-mode) (user-error "No Slack message at point"))
        (t (slack-insert-emoji))))

(defun slack-message-display-room ()
  "Open the room whose id is stored at point."
  (interactive)
  (slack-if-let*
      ((buffer slack-current-buffer)
       (team (slack-buffer-team buffer))
       (room-id (get-text-property (point) 'room-id))
       (room (slack-room-find room-id team)))
      (slack-room-display room team)))

(defun slack-user-display-profile ()
  "Open the user profile buffer for the @mention at point.
Reads the `user-id' text property placed on mention text by
`slack-unescape-@' and block Kit rendering."
  (interactive)
  (slack-if-let*
      ((buffer slack-current-buffer)
       (team (slack-buffer-team buffer))
       (user-id (get-text-property (point) 'user-id)))
      (slack-buffer-display
       (slack-create-user-profile-buffer team user-id))))

(defun slack-im-select ()
  "Prompt to pick an open direct-message room and display it."
  (interactive)
  (if-let* ((team (slack-team-select))
            (_ (slack-team-ensure-conversations-loaded team))
            (candidates (cl-loop for team in (list team)
                                 for ims = (cl-remove-if #'(lambda (im)
                                                             (not (slack-room-open-p im)))
                                                         (slack-team-ims team))
                                 nconc ims))
            (room (slack-room-select candidates team)))
      (slack-room-display room team)
    (user-error "No open private chats available")))

(defun slack-group-select ()
  "Prompt to pick a private channel and display it."
  (interactive)
  (let* ((team (slack-team-select))
         (_ (slack-team-ensure-conversations-loaded team))
         (room (slack-room-select
                (cl-loop for team in (list team)
                         for groups = (slack-team-groups team)
                         nconc groups)
                team)))
    (slack-room-display room team)))

(defun slack-channel-select ()
  "Prompt to pick a public channel and display it."
  (interactive)
  (let* ((team (slack-team-select))
         (_ (slack-team-ensure-conversations-loaded team))
         (room (slack-room-select
                (cl-loop for team in (list team)
                         for channels = (slack-team-channels team)
                         nconc channels)
                team)))
    (slack-room-display room team)))

(defun slack-channel-select-archived ()
  "Select an archived channel to display.
Archived channels count as hidden rooms, so the regular selection leaves
them out; they are fetched first, then offered on their own.  Once
fetched they stay in the team for the session, which is also what lets
`slack-open-url' open a link to an archived channel."
  (interactive)
  (message "Fetching archived slack channel asynchronously..." )
  (let ((team (slack-team-select)))
    (slack-channel-list-update-archived
     team
     #'(lambda (team)
         (slack-if-let* ((rooms (slack-channel-archived team))
                         (alist (slack-room-names rooms team))
                         (room (slack-select-from-list
                                   (alist "Select archived channel: "))))
             (slack-room-display room team)
           (slack-log "No archived channel found" team :level 'info))))))

(cl-defmethod slack-buffer-display-im ((this slack-user-profile-buffer))
  "Display THIS profile IM message."
  (let* ((user-id (oref this user-id))
         (team (slack-buffer-team this)))
    (slack-conversations-open team
                              :user-ids (list user-id)
                              :on-success (lambda (data)
                                            (if-let* ((room-id (plist-get (plist-get data :channel) :id))
                                                      (room (slack-room-find room-id team)))
                                                (slack-room-display room team)
                                              ;; if the room is not in our team cache, we cache the room and then open it
                                              (slack-conversations-info room-id team
                                                                        (lambda ()
                                                                          (let ((room (slack-room-find room-id team)))
                                                                            (slack-room-display room team)))))))))

(defun slack-user-profile-buffer-display-im ()
  "Display im buffer from user profile buffer."
  (interactive)
  (slack-if-let* ((buf slack-current-buffer))
      (slack-buffer-display-im buf)))

(defun slack-message-share ()
  "Share the message at point to another conversation."
  (interactive)
  (slack-if-let* ((buf slack-current-buffer))
      (slack-buffer-share-message buf (slack-get-ts))))

(defun slack-message-write-another-buffer ()
  "Open a compose buffer for the current room in a separate window."
  (interactive)
  (slack-if-let* ((buf slack-current-buffer))
      (slack-buffer-display-message-compose-buffer buf)))

(defun slack-message-edit ()
  "Open an edit buffer for the message at point."
  (interactive)
  (slack-if-let* ((buf slack-current-buffer))
      (slack-buffer-display-edit-message-buffer buf (slack-get-ts))))

(defun slack-thread-show-or-create ()
  "Open the thread on the message at point, creating a new one if needed."
  (interactive)
  (slack-if-let* ((buf slack-current-buffer))
      (if (slack-thread-message-buffer-p buf)
          (message "Already in thread")
        (slack-buffer-display-thread buf (slack-get-ts)))))

(defun slack-thread-reply ()
  "Open a thread for the message at point and start composing.
If already in a thread buffer, open a compose buffer directly.
Otherwise open (or create) the thread first, then compose."
  (interactive)
  (slack-if-let* ((buf slack-current-buffer))
      (if (slack-thread-message-buffer-p buf)
          (slack-buffer-display-message-compose-buffer buf)
        (slack-thread-reply--open-and-compose buf (slack-get-ts)))))

(defun slack-thread-reply--open-and-compose (buf ts)
  "Open a thread for TS in BUF, then open a compose buffer.
BUF is a `slack-message-buffer'."
  (slack-if-let* ((team (slack-buffer-team buf))
                  (room (slack-buffer-room buf))
                  (message (slack-room-find-message room ts)))
      (slack-if-let* ((thread-ts (slack-thread-ts message)))
          (slack-thread-show-messages
           message room team #'slack-thread-reply--compose)
        (slack-thread-reply--start-and-compose buf message ts))))

(defun slack-thread-reply--start-and-compose (buf message ts)
  "Start a new thread for MESSAGE at TS in BUF, then compose.
BUF is a `slack-message-buffer'."
  (when (slack-reply-broadcast-message-p message)
    (error "Can't start thread from broadcasted message"))
  (let ((thread-buf (slack-create-thread-message-buffer
                     (slack-buffer-room buf)
                     (slack-buffer-team buf)
                     ts)))
    (slack-buffer-display thread-buf)
    (slack-buffer-display-message-compose-buffer thread-buf)))

(defun slack-thread-reply--compose ()
  "Open a compose buffer for `slack-current-buffer'."
  (slack-buffer-display-message-compose-buffer slack-current-buffer))

(cl-defmethod slack-buffer-display-thread ((this slack-message-buffer) ts)
  "Open the thread associated with the message at TS in THIS buffer."
  (slack-if-let* ((team (slack-buffer-team this))
                  (room (slack-buffer-room this))
                  (message (slack-room-find-message room ts)))
      (slack-if-let* ((thread-ts (slack-thread-ts message)))
          (slack-thread-show-messages message room team)
        (slack-buffer-start-thread this message ts))))

(cl-defmethod slack-buffer-start-thread ((this slack-message-buffer) message ts)
  "Create and display a thread buffer rooted at MESSAGE with TS in THIS."
  (when (slack-reply-broadcast-message-p message)
    (error "Can't start thread from broadcasted message"))
  (let ((buf (slack-create-thread-message-buffer (slack-buffer-room this)
                                                 (slack-buffer-team this)
                                                 ts)))
    (slack-buffer-display buf)))

(cl-defmethod slack-thread-show-messages
    ((this slack-message) room team
     &optional success-callback error-callback)
  "Open messages for THIS message's thread in ROOM on TEAM.
Display cached replies immediately.  Call SUCCESS-CALLBACK in the exact
thread buffer after reply identity hydration.  Call ERROR-CALLBACK with
the failed state and error when loading fails."
  (let* ((thread-ts (slack-thread-ts this))
         (state (slack-thread-page-state room team thread-ts))
         (object
          (slack-create-thread-message-buffer
           room team thread-ts
           (if (slack-page-state-loaded-p state)
               (and (slack-page-state-has-more state) t)
             ;; Until the primary page identifies the pagination boundary,
             ;; cached live replies must not advance the next-page anchor.
             t)))
         (buffer (slack-buffer-buffer object)))
    (slack-buffer-present-page
     object state
     (lambda (generation success error)
       (slack-thread-replies
        this room team
        :on-primary-page
        (lambda (messages next-cursor has-more)
          (funcall success messages next-cursor has-more t))
        :after-success
        (lambda (_next-cursor _has-more)
          (slack-page-state-ready state generation))
        :on-error
        (lambda (&rest errors)
          (apply error errors))))
     #'slack-thread-message-buffer-render-page-state
     t)
    ;; Presenter callbacks intentionally belong only to the most recent visual
    ;; presentation.  These compatibility callbacks belong to every caller, so
    ;; register them separately while still tying each one to its exact buffer.
    (when (functionp success-callback)
      (slack-page-state-on-ready
       state
       (lambda (_ready-state)
         (when (slack-thread--current-page-buffer-p object buffer)
           (with-current-buffer buffer
             (funcall success-callback))))))
    (when (functionp error-callback)
      (slack-page-state-on-error
       state
       (lambda (failed-state error)
         (when (slack-thread--current-page-buffer-p object buffer)
           (with-current-buffer buffer
             (funcall error-callback failed-state error))))))
    object))

(defun slack-thread--current-page-buffer-p (object buffer)
  "Return non-nil when BUFFER is OBJECT's exact live page buffer."
  (and (buffer-live-p buffer)
       (slot-boundp object 'buf)
       (eq buffer (oref object buf))))

(defun slack-advice-delete-window (&optional window)
  "Notify the Slack buffer in WINDOW that its cursor is leaving."
  (let ((buf (window-buffer window)))
    (with-current-buffer buf
      (slack-if-let* ((buffer slack-current-buffer))
          (slack-buffer--subscribe-cursor-event buffer
                                                nil
                                                nil
                                                'left)))))

(defun slack-advice-select-window (org-func window &optional norecord)
  "Advice around `select-window' emitting cursor left/entered events.
ORG-FUNC, WINDOW and NORECORD are forwarded to the underlying
function.  Selecting the current window is not a cursor transition."
  (if (eq window (selected-window))
      (funcall org-func window norecord)
    (slack-if-let* ((win (selected-window))
                    (live-p (window-live-p win))
                    (buf (window-buffer win)))
        (with-current-buffer buf
          (slack-if-let* ((buffer slack-current-buffer))
              (slack-buffer--subscribe-cursor-event buffer
                                                    nil
                                                    nil
                                                    'left))))
    (prog1
        (funcall org-func window norecord)
      (slack-if-let* ((win (selected-window))
                      (live-p (window-live-p win))
                      (buf (window-buffer win)))
          (with-current-buffer buf
            (slack-if-let* ((buffer slack-current-buffer))
                (slack-buffer--subscribe-cursor-event buffer
                                                      nil
                                                      nil
                                                      'entered)))))))

(advice-add 'select-window :around 'slack-advice-select-window)
(advice-add 'delete-window :before 'slack-advice-delete-window)

(defun slack-messages-paginate--anchor-ts (direction page-messages message-ts)
  "Return the ts to anchor the next DIRECTION fetch at.
PAGE-MESSAGES are the messages of the page just fetched, in the order
returned by the API; MESSAGE-TS is the ts pagination started from.
For `before' the next fetch anchors at the oldest message shown; for
`after' it must anchor at the newest message of the fetched page —
re-using MESSAGE-TS would refetch the same first page forever and
never close the gap."
  (let ((page-ts (-sort #'string< (-map #'slack-ts page-messages))))
    (if (eq direction 'before)
        (or (nth 0 page-ts) message-ts)
      (or (-last-item page-ts) message-ts))))

(defun slack-messages-paginate
    (direction message-ts room team &optional after-success on-error)
  "Fetch and display messages in DIRECTION from MESSAGE-TS.
DIRECTION is `before' (older messages) or `after' (newer messages).
ROOM and TEAM identify the channel.  AFTER-SUCCESS is called when
done; ON-ERROR receives variadic transport errors on failure.  The
\"(load more)\" markers are tagged with their DIRECTION so the before
and after paginations never delete each other's marker."
  (let* ((ts-key (if (eq direction 'before) :latest :oldest))
         (object (slack-buffer-find 'slack-message-buffer team room))
         (buffer
          (and object
               (slot-boundp object 'buf)
               (buffer-live-p (oref object buf))
               (eq (current-buffer) (oref object buf))
               (oref object buf))))
    (cl-labels
        ((captured-buffer-p ()
           (and (buffer-live-p buffer)
                (slot-boundp object 'buf)
                (eq buffer (oref object buf))))
         (load-more-string (anchor-ts)
           (propertize "(load more)\n"
                       'face '(:underline t :weight bold)
                       'keymap (let ((map (make-sparse-keymap)))
                                 (define-key map (kbd "RET")
                                             (lambda ()
                                               (interactive)
                                               (request anchor-ts)))
                                 map)
                       'loading-message direction))
         (insert-load-more-or-end (anchor-ts load-more-p)
           (if load-more-p
               (let ((str (load-more-string anchor-ts)))
                 (let ((lui-time-stamp-position nil))
                   (lui-insert str t)))
             (let ((lui-time-stamp-position nil))
               (lui-insert "(no more messages)" t))))
         (own-loading-region-start ()
           (let ((pos (point-min))
                 (start nil))
             (while (and pos (not start))
               (let ((value (get-text-property pos 'loading-message)))
                 (if (or (eq value direction) (eq value t))
                     (setq start pos)
                   (setq pos
                         (next-single-property-change
                          pos 'loading-message)))))
             start))
         (update-buffer (messages anchor-ts load-more-p)
           (when (captured-buffer-p)
             (with-current-buffer buffer
               (slack-buffer-widen
                (let ((inhibit-read-only t))
                  (goto-char (point-min))
                  (slack-if-let* ((start (own-loading-region-start))
                                  (end
                                   (or (next-single-property-change
                                        start 'loading-message)
                                       (point-max))))
                      (progn
                        (slack-buffer-delete-overlay object)
                        (delete-region start end)
                        (set-marker lui-output-marker start))
                    (set-marker lui-output-marker (point-min)))
                  (if (eq direction 'before)
                      (progn
                        (insert-load-more-or-end anchor-ts load-more-p)
                        (slack-buffer-insert-messages
                         object messages t t))
                    (slack-buffer-insert-messages
                     object messages nil t)
                    (insert-load-more-or-end anchor-ts load-more-p))
                  (lui-recover-output-marker)
                  (slack-buffer-update-marker-overlay object))))))
         (fail (snapshot &rest errors)
           (slack-room-history-release-snapshot room snapshot)
           (when (functionp on-error)
             (apply on-error errors)))
         (success (messages _cursor snapshot requested-ts)
           (unwind-protect
               (condition-case pagination-error
                   (let* ((room-messages (oref room messages))
                          (room-message-ts-list
                           (-map #'slack-ts-to-time
                                 (hash-table-keys room-messages)))
                          (message-ts-ascending
                           (-sort #'time-less-p
                                  (-map #'slack-ts-to-time
                                        (-map #'slack-ts messages))))
                          (boundary-ts
                           (if (eq direction 'before)
                               (nth 0 message-ts-ascending)
                             (-last-item message-ts-ascending)))
                          (load-more-p
                           (and boundary-ts
                                (not (-contains-p
                                      room-message-ts-list boundary-ts))))
                          (anchor-ts
                           (slack-messages-paginate--anchor-ts
                            direction messages message-ts)))
                     ;; Write down what the room held before the far-away
                     ;; page lands, so the hole between the two stays known.
                     (slack-room-ensure-ranges room)
                     (slack-room-merge-history-extension
                      room messages team snapshot)
                     ;; The request was anchored at REQUESTED-TS, so the page
                     ;; is one block of history that reaches it.
                     (if (eq direction 'before)
                         (slack-room-record-fetched-range
                          room messages :latest requested-ts)
                       (slack-room-record-fetched-range
                        room messages :oldest requested-ts))
                     (update-buffer (slack-room-sorted-messages room)
                                    anchor-ts load-more-p)
                     (when (functionp after-success)
                       (funcall after-success)))
                 (error
                  (fail snapshot pagination-error)))
             (slack-room-history-release-snapshot room snapshot)))
         (request (anchor-ts)
           (let ((snapshot (slack-room-history-start-snapshot room)))
             (condition-case request-error
                 (slack-conversations-history
                  room team
                  ts-key anchor-ts
                  :inclusive "true"
                  :after-success
                  (lambda (messages cursor &optional _has-more)
                    (success messages cursor snapshot anchor-ts))
                  :on-error
                  (lambda (&rest errors)
                    (apply #'fail snapshot errors)))
               (error
                (fail snapshot request-error))))))
      (request message-ts))))

(defun slack-messages-before
    (message-ts room team &optional after-success on-error)
  "Fetch older messages before MESSAGE-TS in ROOM for TEAM.
AFTER-SUCCESS is called when done; ON-ERROR receives request errors."
  (slack-messages-paginate
   'before message-ts room team after-success on-error))

(defun slack-messages-after
    (message-ts room team &optional after-success on-error)
  "Fetch newer messages after MESSAGE-TS in ROOM for TEAM.
AFTER-SUCCESS is called when done; ON-ERROR receives request errors."
  (slack-messages-paginate
   'after message-ts room team after-success on-error))

(defun slack-open-message (team room ts thread-ts &optional goto-ts browser-fallback)
  "Open message or thread buffer for TEAM ROOM TS THREAD-TS.
THREAD-TS can be nil.  When GOTO-TS is non-nil, navigate to that
timestamp instead of the default.  When BROWSER-FALLBACK is
non-nil and the message is not found, open the permalink in the
default browser."
  (cl-labels ((fallback (&rest _ignored)
                (when browser-fallback
                  (slack-open-message--browser-fallback
                   ts thread-ts team room)))
              (go-to-link-position ()
                (unless (or (slack-buffer-goto (or goto-ts ts))
                            (and thread-ts
                                 (slack-buffer-goto thread-ts)))
                  (fallback))))
    (if thread-ts
        (slack-open-message--open-thread
         room thread-ts team #'go-to-link-position #'fallback)
      (slack-open-message--open-channel
       ts room team #'go-to-link-position #'fallback))))

(defun slack-open-message--browser-fallback (ts thread-ts team room)
  "Open browser permalink when TS is not at point.
Checks both TS and THREAD-TS against current position in TEAM ROOM."
  (when (and (not (equal ts (slack-get-ts)))
             (not (equal thread-ts (slack-get-ts)))
             slack-open-message-with-browser)
    (message "slack-open-message: message not available, browsing permalink")
    (browse-url-default-browser
     (slack-info-to-permalink
      (list :team-domain (oref team name)
            :room-id (oref room id)
            :ts ts
            :thread-ts thread-ts)))))

(defun slack-open-message--open-thread
    (room thread-ts team callback &optional on-error)
  "Open thread THREAD-TS in ROOM for TEAM.
Display the identified destination immediately, even when its parent is not
cached.  Call CALLBACK after the thread page is ready and ON-ERROR if it
fails."
  (let ((parent
         (or (ignore-errors
               (slack-room-find-message room thread-ts))
             (make-instance 'slack-message
                            :type "message"
                            :channel (oref room id)
                            :ts thread-ts
                            :thread_ts thread-ts)))
        failed-p)
    (unless (slack-thread-ts parent)
      (oset parent thread-ts thread-ts))
    (cl-labels ((fail (&rest errors)
                  (unless failed-p
                    (setq failed-p t)
                    (when (functionp on-error)
                      (apply on-error errors)))))
      (condition-case display-error
          (slack-thread-show-messages
           parent room team callback #'fail)
        (error (funcall #'fail nil display-error))))))

(defun slack-thread--sync-buffer (buf parent room)
  "Insert newly-fetched replies missing from an existing thread BUF.
PARENT is the thread's parent message in ROOM.  Does nothing when
the underlying Emacs buffer is not yet live (i.e. the buffer will
be initialized fresh by `slack-buffer-init-buffer').  Replies that
fill a gap in the middle of the displayed thread are inserted at
their chronological position rather than appended at the bottom."
  (when (slack-thread--buffer-live-p buf)
    (when-let ((replies (slack-message-replies parent room)))
      (dolist (m replies)
        (unless (slack-buffer-message-exists-p buf (slack-ts m))
          (slack-thread--insert-in-order buf m))))))

(defun slack-thread--insert-in-order (buf m)
  "Insert reply M into thread buffer BUF at its chronological position.
Newest replies go through `slack-buffer-update' (the usual
end-of-buffer insert with read-mark handling); gap-filling replies
are spliced in before the first displayed message newer than M, with
no read-mark side effects."
  (with-current-buffer (oref buf buf)
    (slack-if-let* ((pos (slack-thread--first-newer-ts-position (slack-ts m))))
        (progn
          (set-marker lui-output-marker pos)
          (slack-buffer-insert buf m t)
          (lui-recover-output-marker))
      (slack-buffer-update buf m))))

(defun slack-thread--first-newer-ts-position (ts)
  "Return the start of the first displayed region with a ts newer than TS."
  (let ((pos (point-min))
        (found nil))
    (while (and pos (not found))
      (let ((pts (get-text-property pos 'ts)))
        (if (and pts (string< ts pts))
            (setq found pos)
          (setq pos (next-single-property-change pos 'ts)))))
    found))

(defun slack-thread--buffer-live-p (buf)
  "Return non-nil if BUF has a live underlying Emacs buffer."
  (and (slot-boundp buf 'buf)
       (buffer-live-p (oref buf buf))))

(defun slack-open-message--open-channel
    (ts room team callback &optional on-error)
  "Open ROOM for TEAM at message TS.
Display the room first, wait for its initial page once, then call CALLBACK
when TS is available.  If necessary, fetch the before and after ranges
sequentially.  ON-ERROR receives explicit room or range failures."
  (let* ((current-room (or (slack-room-find (oref room id) team) room))
         (state (oref current-room history-state))
         (object
          (slack-create-message-buffer
           current-room
           (or (slack-page-state-continuation state) "") team))
         (buffer (slack-buffer-buffer object))
         finished-p)
    (cl-labels
        ((active-p ()
           (and (buffer-live-p buffer)
                (slot-boundp object 'buf)
                (eq buffer (oref object buf))))
         (finish ()
           (unless finished-p
             (setq finished-p t)
             (when (and (active-p) (functionp callback))
               (with-current-buffer buffer
                 (funcall callback)))))
         (fail (&rest errors)
           (unless finished-p
             (setq finished-p t)
             (when (and (active-p) (functionp on-error))
               (with-current-buffer buffer
                 (apply on-error errors)))))
         (after-before ()
           (when (and (not finished-p) (active-p))
             (with-current-buffer buffer
               (slack-messages-after
                ts current-room team #'finish #'fail))))
         (ready (&optional _ready-state)
           (when (and (not finished-p) (active-p))
             (with-current-buffer buffer
               (if (or (not slack-test-out-load-older-messages-p)
                       (-contains-p (oref current-room message-ids) ts))
                   (finish)
                 (slack-messages-before
                  ts current-room team #'after-before #'fail))))))
      (condition-case display-error
          (progn
            (slack-room-display current-room team)
            ;; Register independently of the presentation token so two deep-link
            ;; callers coalesced onto one room request both finish exactly once.
            (slack-page-state-on-ready state #'ready)
            (slack-page-state-on-error state #'fail))
        (error (funcall #'fail state display-error))))))

;;;###autoload
(defun slack-quote-and-reply (quote)
  "Prefix QUOTE to reply if region active on a slack message."
  (interactive
   (list
    (if (and (slack-get-ts) (region-active-p))
        (substring-no-properties (funcall region-extract-function))
      (error "Need region active on Slack message for this to work"))))
  (goto-char (point-max))
  (insert (concat
           (string-join
            (seq-map
             (lambda (it) (concat "> " it) )
             (string-split quote "\n"))
            "\n")
           "\n"))
  (goto-char (point-max)))

(defun slack-quote-and-reply-with-link (quote)
  "Prefix QUOTE and its link to reply if region active on a slack message."
  (interactive
   (list
    (if (region-active-p)
        (substring-no-properties (funcall region-extract-function))
      "")))
  (slack-message-copy-link
   (lambda (link)
     (goto-char (point-max))
     (insert (concat
              "from: "
              link
              "\n"
              (string-join
               (seq-map
                (lambda (it) (concat "> " it) )
                (string-split quote "\n"))
               "\n")
              "\n"
              ))
     (goto-char (point-max)))))

(defun slack-remove-preview (team-id channel-id ts &optional on-success)
  "Remove preview from message at TS in CHANNEL-ID for TEAM-ID.
Optionally pass ON-SUCCESS to run some effect after."
  (interactive (list
                (oref slack-current-buffer team-id)
                (oref slack-current-buffer room-id) (slack-get-ts)
                (lambda (&rest _args) (message "Removing of message preview completed"))))
  (let* ((team (slack-team-find team-id))
         (token (or (slack-team-enterprise-token team) (slack-team-token team))))
    (slack-request
     (slack-request-create
      (format "https://%sslack.com/api/chat.deleteAttachment"
              (if (slack-team-enterprise-token team)
                  (format "grid-%s.enterprise." (slack-team-name team))
                ""))
      team
      :type "POST"
      :success on-success
      :params `(("slack_route" . ,team-id)
                ("_x_version_ts" . "1732141953")
                ("_x_frontend_build_type" . "current")
                ("_x_desktop_ia" . "4")
                ("_x_gantry" . "true")
                ("fp" . "6a")
                ("_x_num_retries" . "0"))
      :data
      (concat "------WebKitFormBoundaryenLkWQrwnl4i4gnE\r\nContent-Disposition: form-data; name=\"token\"\r\n\r\n" token "\r\n------WebKitFormBoundaryenLkWQrwnl4i4gnE\r\nContent-Disposition: form-data; name=\"channel\"\r\n\r\n" channel-id "\r\n------WebKitFormBoundaryenLkWQrwnl4i4gnE\r\nContent-Disposition: form-data; name=\"ts\"\r\n\r\n" ts "\r\n------WebKitFormBoundaryenLkWQrwnl4i4gnE\r\nContent-Disposition: form-data; name=\"attachment\"\r\n\r\n1\r\n------WebKitFormBoundaryenLkWQrwnl4i4gnE\r\nContent-Disposition: form-data; name=\"_x_reason\"\r\n\r\ndelete-single-attachment\r\n------WebKitFormBoundaryenLkWQrwnl4i4gnE\r\nContent-Disposition: form-data; name=\"_x_mode\"\r\n\r\nonline\r\n------WebKitFormBoundaryenLkWQrwnl4i4gnE\r\nContent-Disposition: form-data; name=\"_x_sonic\"\r\n\r\ntrue\r\n------WebKitFormBoundaryenLkWQrwnl4i4gnE\r\nContent-Disposition: form-data; name=\"_x_app_name\"\r\n\r\nclient\r\n------WebKitFormBoundaryenLkWQrwnl4i4gnE--\r\n")
      :headers (list
                (cons "content-type"
                      "multipart/form-data; boundary=----WebKitFormBoundaryenLkWQrwnl4i4gnE"))))))

(provide 'slack-message-buffer)

;;; slack-message-buffer.el ends here
