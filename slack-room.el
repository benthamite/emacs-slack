;;; slack-room.el --- slack generic room interface    -*- lexical-binding: t; -*-

;; Copyright (C) 2015  南優也

;; Author: 南優也 <yuyaminami@minamiyuunari-no-MacBook-Pro.local>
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
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;;

;;; Code:

(require 'eieio)
(require 'lui)
(require 'dash)
(require 'slack-util)
(require 'slack-request)
(require 'slack-user)
(require 'slack-counts)
(require 'slack-page-state)

(declare-function slack-conversations-mark "slack-conversations" (room team ts &optional after-success))

(defface slack-room-unread-face
  '((t (:weight bold)))
  ;; '((t (:box (:line-width 1 :style released-button))))
  "Face used to mark a room as unread when selecting channels."
  :group 'slack)

(defvar slack-buffer-function)
(defvar slack-completing-read-function)
(defvar slack-display-team-name)
(defvar slack-current-buffer)
(defvar slack-buffer-create-on-notify)

(defclass slack-room ()
  ((id :initarg :id)
   (created :initarg :created :initform nil)
   (unread-count :initarg :unread_count :initform 0 :type integer)
   (unread-count-display :initarg :unread_count_display :initform 0 :type integer)
   (message-ids :initform '() :type list)
   (messages :initform (make-hash-table :test 'equal :size 300)) ;; pre-sized for typical active-channel history
   ;; See "Message ranges" below.
   (message-ranges :initform '() :type list)
   (history-start-reached :initform nil)
   (history-state :initform (slack-page-state-create))
   (history-prefetch-schedule :initform nil)
   (history-snapshots :initform nil)
   (message-revision :initform 0)
   (message-revisions :initform (make-hash-table :test 'equal))
   (last-read :initarg :last_read :type string :initform "0") ;; "0" = Slack API sentinel for "no messages read"
   ;; Threads followed in this room, as a list of thread root timestamps.
   ;; This is where Slack's subscriptions live, not on a message: a followed
   ;; thread can be older than anything we have loaded, and the root message
   ;; would then have nowhere to carry the flag.
   (subscribed-thread-tss :initform '() :type list)
   (topic :initarg :topic :initform nil)))

(cl-defgeneric slack-room-name (room team)
  "Return the human-readable name of ROOM for TEAM.")

(cl-defmethod slack-equalp ((this slack-room) other)
  "Return non-nil when THIS room equals the OTHER argument."
  (string= (oref this id)
           (oref other id)))

(cl-defmethod slack-merge ((this slack-room) other)
  "Except MESSAGES.
THIS is the slack-room instance.
OTHER is the other argument."
  (oset this id (oref other id))
  (oset this created (oref other created))
  (oset this unread-count (oref other unread-count))
  (oset this unread-count-display (oref other unread-count-display))
  (unless (string= "0" (oref other last-read))
    (oset this last-read (oref other last-read))))

(defun slack-room-create (payload class)
  "Create a room instance of CLASS from PAYLOAD."
  (let* ((attributes (slack-collect-slots class payload)))
    (apply #'make-instance class attributes)))

(cl-defmethod slack-room-subscribedp ((_room slack-room) _team)
  "Return non-nil when the current user is subscribed to the room."
  nil)

(cl-defmethod slack-room-muted-p ((_this slack-room) _team)
  "Return non-nil when the room is muted for the current user."
  nil)

(cl-defmethod slack-room-hidden-p ((room slack-room))
  "Return non-nil when the ROOM is hidden from the user."
  (slack-room-hiddenp room))

(defun slack-room-hiddenp (room)
  "Return non-nil when ROOM should be hidden from the channel list."
  (or (not (slack-room-member-p room))
      (slack-room-archived-p room)
      (not (slack-room-open-p room))))

(defun slack-room-names (rooms team &optional filter collecter)
  "Return a list of labeled ROOMS for TEAM sorted by latest activity.
Optional FILTER restricts the rooms; optional COLLECTER builds each entry."
  (cl-labels
      ((latest-ts (room)
                  (slack-room-latest room team))
       (sort-rooms (rooms)
                   (nreverse (cl-sort (append rooms nil)
                                      #'string< :key #'latest-ts))))
    (cl-loop for room in (sort-rooms (if filter
                                         (funcall filter rooms)
                                       rooms))
             as label = (slack-room-label room team)
             collect (if (functionp collecter)
                         (funcall collecter label room)
                       (cons label room)))))

(defun slack-room-select (rooms team)
  "Prompt for and return one of ROOMS from TEAM, excluding hidden rooms."
  (let* ((alist (slack-room-names
                 rooms team #'(lambda (rs) (cl-remove-if #'slack-room-hidden-p rs)))))
    (slack-select-from-list (alist "Select Channel: "))))

(defun slack-room-find-message (room ts)
  "Return the message in ROOM with timestamp TS, or nil if not found."
  (with-slots (messages) room
    (gethash ts messages)))

(defun slack-room-subscribed-thread-p (room thread-ts)
  "Whether ROOM follows the thread rooted at THREAD-TS.
Kept on the room so an answer is available even when the root is not loaded."
  (and room thread-ts
       (-contains-p (oref room subscribed-thread-tss) thread-ts)))

(defun slack-room-subscribe-thread (room thread-ts)
  "Record that ROOM follows the thread rooted at THREAD-TS."
  (unless (slack-room-subscribed-thread-p room thread-ts)
    (oset room subscribed-thread-tss
          (-sort #'string< (cons thread-ts (oref room subscribed-thread-tss))))))

(defun slack-room-unsubscribe-thread (room thread-ts)
  "Record that ROOM no longer follows the thread rooted at THREAD-TS."
  (oset room subscribed-thread-tss
        (-remove (lambda (ts) (string= ts thread-ts))
                 (oref room subscribed-thread-tss))))

(defun slack-room-forget-subscribed-threads (room)
  "Forget every followed thread of ROOM.
Only for a complete answer from the server: a thread we drop here is not
reported again, so whatever we do not know to add back is lost.  The flags
carried by loaded roots are cleared too, or they would outlive the list."
  (oset room subscribed-thread-tss '())
  (maphash (lambda (_ts message)
             (when (oref message subscribed)
               (oset message subscribed nil)))
           (oref room messages)))

(cl-defmethod slack-room-display-name ((room slack-room) team)
  "Return the display name for ROOM on TEAM, optionally prefixed by team name."
  (let ((room-name (slack-room-name room team)))
    (if slack-display-team-name
        (format "%s - %s"
                (slack-team-name team)
                room-name)
      room-name)))

(cl-defmethod slack-room-label-prefix ((_room slack-room) _team)
  "Return the label prefix used in channel pickers for ROOM in TEAM."
  "  ")

(cl-defmethod slack-room-mention-count-display ((room slack-room) team)
  "Return a parenthesized mention-count string for ROOM in TEAM, or empty."
  (let ((count (slack-room-mention-count room team)))
    (if (< 0 count) (format "(%s)" count) "")))

(cl-defmethod slack-room-mention-count ((this slack-room) team)
  "Return the unread mention count for THIS room.
TEAM is the team argument."
  (with-slots (counts) team
    (if counts
        (slack-counts-channel-mention-count counts this)
      0)))

(cl-defmethod slack-room-set-mention-count ((this slack-room) count team)
  "Set the unread mention COUNT for THIS room."
  (slack-if-let* ((counts (oref team counts)))
      (slack-counts-channel-set-mention-count counts
                                              this
                                              count)))

(cl-defmethod slack-room-set-has-unreads ((this slack-room) value team)
  "Set the has-unreads flag for THIS room.
VALUE is the value argument."
  (slack-if-let* ((counts (oref team counts)))
      (slack-counts-channel-set-has-unreads counts this value)))

(cl-defmethod slack-room-label ((room slack-room) team)
  "Return a display label for ROOM in TEAM, propertized if unread."
  (let ((str (format "%s %s%s"
                     (slack-room-label-prefix room team)
                     (slack-room-display-name room team)
                     (slack-room-mention-count-display room team))))
    (if (slack-room-has-unread-p room team)
        (propertize str 'face 'slack-room-unread-face)
      str)))

(cl-defmethod slack-room-name ((_room (eql nil)) _team)
  "Return nil when ROOM is nil."
  nil)

(cl-defmethod slack-room-name ((room slack-room) _team)
  "Return the human-readable name of the ROOM."
  (oref room name))

(defun slack-room-sort-messages (messages)
  "Return MESSAGES sorted chronologically by timestamp."
  (cl-sort messages #'string< :key #'slack-ts))

(cl-defmethod slack-room-sorted-messages ((room slack-room) &optional message-ids)
  "Return the messages in ROOM sorted by timestamp.
If MESSAGE-IDS is non-nil, use it instead of the room's full id list."
  (with-slots (messages) room
    (let ((ids (or message-ids (oref room message-ids)))
          (ret))
      (cl-loop for id in (reverse ids)
               do (slack-if-let* ((message (gethash id messages)))
                      (push message ret)))
      ret)))

(cl-defmethod slack-room-latest ((this slack-room) team)
  "Return the latest-message timestamp for room THIS in TEAM, or \"0\"."
  (with-slots (counts) team
    (or (when counts
          (slack-room--latest this counts))
        "0")))

(cl-defmethod slack-room--latest ((this slack-room) counts)
  "Return the timestamp of the latest message in THIS room.
COUNTS is the counts argument."
  (slack-counts-channel-latest counts this))

(cl-defmethod slack-room--update-latest ((this slack-room) counts ts)
  "Update the latest-message timestamp cached on THIS room.
COUNTS is the counts argument."
  (slack-counts-channel-update-latest counts this ts))

;;; Message ranges
;;
;; WHY THIS EXISTS, IN PLAIN WORDS
;;
;; `messages' is a bag of messages keyed by timestamp.  A bag cannot tell you
;; whether two messages are neighbours in the channel or have ten thousand
;; unloaded messages between them.  That is fine while we only ever load the
;; newest page and then page backwards, but as soon as the user jumps to an old
;; message (from search, say) the bag holds islands:
;;
;;     bag: {msg3, msg7}            <- are 3 and 7 neighbours?  No way to know.
;;
;; A range answers exactly that.  It is a cons (OLDEST-TS . LATEST-TS) meaning
;; "every message between these two, inclusive, has been downloaded":
;;
;;     ranges: ((ts3 . ts3) (ts7 . ts7))    two islands, one hole between them
;;
;; The hole between two ranges is what the message buffer draws as
;; "load older / load newer".  Filling a hole means downloading a chunk and
;; adding its range:
;;
;;     add (ts2 . ts3)  =>  ((ts2 . ts3) (ts7 . ts7))    hole is smaller
;;     add (ts4 . ts5)  =>  ((ts2 . ts5) (ts7 . ts7))    hole is smaller still
;;     add (ts5 . ts7)  =>  ((ts2 . ts7))                hole gone, one island
;;
;; That last line is the whole trick: we never diff message lists to notice
;; that a newly loaded chunk rejoined the rest of the history.  The ranges
;; overlap, and overlapping ranges get merged into one, so the hole (and its
;; buttons) simply stops existing.
;;
;; Slack cooperates: ask for a window with oldest=A and latest=B, and if the
;; reply says has_more=false then that window is complete.  In that case record
;; (A . B) itself instead of the first/last timestamp that came back - that is
;; what makes neighbouring ranges touch and merge.  Recording only what came
;; back would leave a hole with nothing in it, and its buttons would never go
;; away.
;;
;; Timestamps are strings like "1657626419.612969", so plain `string<' orders
;; them correctly and is used throughout.

(defun slack-ranges-normalize (ranges)
  "Sort RANGES oldest first and merge any that overlap or touch.

>> (slack-ranges-normalize (list '(\"d\" . \"e\") '(\"a\" . \"b\")))
=> ((\"a\" . \"b\") (\"d\" . \"e\"))"

  (let ((sorted (cl-sort (cl-remove-if #'null (copy-sequence ranges))
                         #'string< :key #'car))
        (ret '()))
    (dolist (range sorted)
      (let ((prev (car ret)))
        (if (and prev (not (string< (cdr prev) (car range))))
            ;; RANGE starts at or before the end of the previous block, so the
            ;; two are really one block: stretch the previous one if needed.
            (when (string< (cdr prev) (cdr range))
              (setcdr prev (cdr range)))
          (push (cons (car range) (cdr range)) ret))))
    (nreverse ret)))

(defun slack-ranges-add (ranges oldest latest)
  "Return RANGES with the block running from OLDEST to LATEST merged in.

>> (slack-ranges-add '((\"e\" . \"f\")) \"a\" \"d\")
=> ((\"a\" . \"d\") (\"e\" . \"f\"))"
  (slack-ranges-normalize
   (if (or (null oldest) (null latest))
       ranges
     (let ((lo (if (string< latest oldest) latest oldest))
           (hi (if (string< latest oldest) oldest latest)))
       (cons (cons lo hi) ranges)))))

(defun slack-ranges-gaps (ranges)
  "Return the holes between RANGES as a list of (TOP-TS . BOTTOM-TS).
TOP-TS is the newest message we have before the hole and BOTTOM-TS the oldest
message we have after it, so the missing messages lie strictly between them.

>> (slack-ranges-gaps '((\"a\" . \"d\") (\"f\" . \"g\")))
=> ((\"d\" . \"f\"))"
  (cl-loop for rest on (slack-ranges-normalize ranges)
           while (cdr rest)
           collect (cons (cdar rest)
                         (caadr rest))))

(defun slack-ranges-contain-p (ranges ts)
  "Return non-nil when TS falls inside one of RANGES.

>> (slack-ranges-contain-p '((\"a\" . \"e\")) \"d\")
=> (\"a\" . \"e\")

>> (slack-ranges-contain-p '((\"a\" . \"e\")) \"z\")
=> nil"
  (cl-find-if #'(lambda (range)
                  (and (not (string< ts (car range)))
                       (not (string< (cdr range) ts))))
              ranges))

(defun slack-ranges-clip (ranges oldest-kept)
  "Return RANGES with everything older than OLDEST-KEPT removed.
Call this after dropping old messages from the store, otherwise the ranges
would claim we still have history that we just threw away.

>> (slack-ranges-clip '((\"a\" . \"c\") (\"e\" . \"d\")) \"b\")
=> ((\"b\" . \"c\") (\"e\" . \"d\"))"
  (when oldest-kept
    (cl-loop for range in (slack-ranges-normalize ranges)
             ;; whole block is older than what we kept: forget it
             unless (string< (cdr range) oldest-kept)
             collect (if (string< (car range) oldest-kept)
                         (cons oldest-kept (cdr range))
                       range))))

(defun slack-messages-oldest-ts (messages)
  (car (cl-sort (mapcar #'slack-ts messages) #'string<)))

(defun slack-messages-latest-ts (messages)
  (car (last (cl-sort (mapcar #'slack-ts messages) #'string<))))

(cl-defmethod slack-room-ranges ((room slack-room))
  "Blocks of contiguous history loaded for ROOM, oldest first.
When nothing was ever recorded but messages exist, treat them as one block:
that is how the buffer behaved before ranges existed."
  (or (oref room message-ranges)
      (slack-if-let* ((ids (oref room message-ids)))
          (list (cons (car ids) (car (last ids)))))))

(cl-defmethod slack-room-gaps ((room slack-room))
  "Holes in ROOM's loaded history, as (TOP-TS . BOTTOM-TS) pairs."
  (slack-ranges-gaps (slack-room-ranges room)))

(cl-defmethod slack-room-ensure-ranges ((room slack-room))
  "Write down what ROOM holds right now, if nothing was written down yet.
Call this before adding messages that are NOT next to the ones already there,
otherwise the fallback in `slack-room-ranges' would look at the store after the
newcomers landed and cheerfully declare the whole thing one contiguous block,
hiding the very hole we are about to create."
  (unless (oref room message-ranges)
    (oset room message-ranges (slack-room-ranges room)))
  (oref room message-ranges))

(cl-defmethod slack-room-add-range ((room slack-room) oldest latest)
  "Record that ROOM has every message between OLDEST and LATEST."
  (oset room message-ranges
        (slack-ranges-add (slack-room-ranges room) oldest latest))
  (oref room message-ranges))

(cl-defmethod slack-room-range-messages ((room slack-room) range)
  "Messages of ROOM inside RANGE, oldest first."
  (cl-loop for ts in (oref room message-ids)
           if (and (not (string< ts (car range)))
                   (not (string< (cdr range) ts)))
           collect (slack-room-find-message room ts) into ret
           finally return (cl-remove-if #'null ret)))

(cl-defmethod slack-room-extend-latest-range ((room slack-room) ts)
  "Stretch ROOM's newest block up to TS.
Used for messages arriving live: while the websocket is connected we see every
new message, so nothing can be missing between the previous newest and TS."
  (slack-if-let* ((ranges (oref room message-ranges))
                  (newest (car (last ranges))))
      (when (string< (cdr newest) ts)
        (setcdr newest ts))))

(cl-defmethod slack-room-record-fetched-range ((room slack-room) messages
                                               &key oldest latest reached-start)
  "Record the block of history just fetched for ROOM.
MESSAGES is what came back.  OLDEST and LATEST are the window bounds you asked
Slack for: pass one only when you know the reply covered it (the request was
anchored there, or has_more came back nil), because then the block reaches that
bound even if no message sits exactly on it.  REACHED-START means there is
nothing older left to fetch."
  (let ((lo (or oldest (slack-messages-oldest-ts messages)))
        (hi (or latest (slack-messages-latest-ts messages))))
    (when (and lo hi)
      (slack-room-add-range room lo hi)))
  (when reached-start
    (oset room history-start-reached t))
  (oref room message-ranges))

(cl-defmethod slack-room-delete-message ((this slack-room) ts)
  "Delete the message with timestamp TS from room THIS."
  (slack-room-touch-message-revision this ts)
  (remhash ts (oref this messages))
  (oset this
        message-ids
        (cl-remove-if #'(lambda (e) (string= ts e))
                      (oref this message-ids))))

(cl-defmethod slack-room-push-message ((this slack-room) message team)
  "Add MESSAGE to room THIS in TEAM and update the latest-ts cache."
  (let ((ts (slack-ts message)))
    (slack-room-touch-message-revision this ts)
    (puthash ts message (oref this messages))
    (cl-pushnew ts (oref this message-ids)
                :test #'string=)
    ;; Slack timestamps (e.g. "1680000000.000100") sort correctly
    ;; as strings, keeping message-ids in chronological order.
    (oset this message-ids
          (cl-sort (oref this message-ids) #'string<))

    (slack-room-extend-latest-range this ts)

    (slack-if-let* ((counts (oref team counts)))
        (slack-room--update-latest this counts ts))))

(cl-defmethod slack-room-clear-messages ((room slack-room))
  "Remove all messages cached on ROOM."
  (maphash (lambda (ts _message)
             (slack-room-touch-message-revision room ts))
           (oref room messages))
  (oset room messages (make-hash-table :test 'equal :size 300))
  (oset room message-ids '())
  (oset room message-ranges '())
  (oset room history-start-reached nil))


(cl-defmethod slack-room-trim-messages ((room slack-room) &optional (n 100))
  "Keep only the last N messages in ROOM.
Defaults to 100. Used to reduce memory after closing buffers."
  (with-slots (messages message-ids) room
    (let* ((len (length message-ids))
           (keep-ids (if (> len n)
                         (last message-ids n)
                       message-ids))
           (oldest-kept (car keep-ids))
           (new-ht (make-hash-table :test 'equal :size (max n 10))))
      (dolist (ts keep-ids)
        (slack-if-let* ((m (gethash ts messages)))
            (puthash ts m new-ht)))
      (oset room messages new-ht)
      (oset room message-ids (cl-sort keep-ids #'string<))
      ;; We just threw history away, so the ranges must forget it too,
      ;; otherwise they would promise messages the store no longer holds.
      (when (> len (length keep-ids))
        (oset room message-ranges
              (slack-ranges-clip (oref room message-ranges) oldest-kept))
        (oset room history-start-reached nil))
      (slack-room-prune-message-revisions room))))

(cl-defmethod slack-room-set-messages ((room slack-room) messages team)
  "Store MESSAGES on ROOM for TEAM and refresh the latest-ts cache."
  (cl-loop for m in messages
           do (let ((ts (slack-ts m)))
                (slack-room-touch-message-revision room ts)
                (puthash ts m (oref room messages))
                (cl-pushnew ts (oref room message-ids)
                            :test #'string=)))
  (oset room
        message-ids
        (cl-sort (oref room message-ids) #'string<))

  (slack-if-let* ((counts (oref team counts))
                  (latest (car (last (oref room message-ids)))))
      (slack-room--update-latest room counts latest)))

(defun slack-room-touch-message-revision (room ts)
  "Record one cache mutation for timestamp TS in ROOM."
  (cl-incf (oref room message-revision))
  (puthash ts
           (oref room message-revision)
           (oref room message-revisions)))

(defun slack-room-history-start-snapshot (room)
  "Return ROOM's timestamp-to-revision snapshot for a history request."
  (let ((snapshot (make-hash-table :test 'equal)))
    (maphash (lambda (ts revision) (puthash ts revision snapshot))
             (oref room message-revisions))
    (push snapshot (oref room history-snapshots))
    snapshot))

(defun slack-room-history-release-snapshot (room snapshot)
  "Release ROOM's active history SNAPSHOT and prune obsolete revisions."
  (when (memq snapshot (oref room history-snapshots))
    (oset room history-snapshots
          (delq snapshot (oref room history-snapshots)))
    (slack-room-prune-message-revisions room)
    t))

(defun slack-room-prune-message-revisions (room)
  "Remove revisions from ROOM that no live message or request needs."
  (unless (oref room history-snapshots)
    (let (obsolete)
      (maphash
       (lambda (ts _revision)
         (unless (gethash ts (oref room messages))
           (push ts obsolete)))
       (oref room message-revisions))
      (dolist (ts obsolete)
        (remhash ts (oref room message-revisions))))))

(defun slack-room-cancel-history-prefetch (room)
  "Cancel scheduled background history prefetch for ROOM."
  (when-let* ((schedule (oref room history-prefetch-schedule)))
    (oset room history-prefetch-schedule nil)
    (when (car schedule)
      (cancel-timer (car schedule)))
    t))

(defun slack-room-merge-history-page (room messages team start-snapshot)
  "Merge history MESSAGES into ROOM without overwriting concurrent events.
START-SNAPSHOT maps timestamps to cache revisions at request start; TEAM owns
the room caches."
  (let ((response-ids (make-hash-table :test 'equal)))
    (dolist (message messages)
      (puthash (slack-ts message) t response-ids))
    (dolist (old-message
             (slack-page-state-value (oref room history-state)))
      (let ((ts (slack-ts old-message)))
        (when (and (not (gethash ts response-ids))
                   (equal (gethash ts start-snapshot)
                          (gethash ts (oref room message-revisions))))
          (slack-room-delete-message room ts)))))
  (dolist (message messages)
    (let ((ts (slack-ts message)))
      (when (slack-room-history-message-mergeable-p
             room ts start-snapshot)
        (slack-room-set-messages room (list message) team))))
  (oset room message-ids (cl-sort (oref room message-ids) #'string<))
  (when-let* ((counts (oref team counts))
              (latest (car (last (oref room message-ids)))))
    (slack-room--update-latest room counts latest)))

(defun slack-room-merge-history-extension (room messages team start-snapshot)
  "Append history MESSAGES to ROOM without overwriting concurrent events.
START-SNAPSHOT maps timestamps to cache revisions at request start; TEAM owns
the room caches."
  (dolist (message messages)
    (let ((ts (slack-ts message)))
      (when (slack-room-history-message-mergeable-p
             room ts start-snapshot)
        (slack-room-set-messages room (list message) team)))))

(defun slack-room-history-message-mergeable-p (room ts start-snapshot)
  "Return non-nil when HTTP may merge TS into ROOM from START-SNAPSHOT."
  (let ((current-revision
         (gethash ts (oref room message-revisions))))
    (or (null current-revision)
        (and (slack-room-find-message room ts)
             (equal current-revision (gethash ts start-snapshot))))))

(cl-defmethod slack-room-update-mark ((room slack-room) team ts)
  "Update the read mark for ROOM in TEAM to timestamp TS."
  (slack-conversations-mark room team ts))

(cl-defmethod slack-room-member-p ((_room slack-room))
  "Return non-nil when the current user is a member of the room." t)

(cl-defmethod slack-room-archived-p ((_room slack-room))
  "Return non-nil when the room has been archived." nil)

(cl-defmethod slack-room-open-p ((_room slack-room))
  "Return non-nil when the room is currently open." t)

(cl-defmethod slack-room-equal-p ((room slack-room) other)
  "Return non-nil when ROOM and OTHER have the same identifier."
  (string= (oref room id) (oref other id)))

(cl-defmethod slack-room-inc-unread-count ((room slack-room))
  "Increment the displayed unread-message count for ROOM by one."
  (cl-incf (oref room unread-count-display)))


(cl-defmethod slack-room-member-p ((_this slack-room))
  "Return non-nil when the current user is a member of the room."
  t)

(cl-defmethod slack-room-find ((_id null) _team)
  "Return nil when ID is nil."
  nil)

(cl-defmethod slack-room-find ((id string) team)
  "Return the string matching the given identifier in TEAM.
ID is the id argument."
  (if (and id team)
      (cl-labels ((find-room (room)
                             (string= id (oref room id))))
        (cond
         ((string-prefix-p "Q" id) (cl-find-if #'find-room (oref team search-results)))
         (t
          (or (gethash id (oref team channels))
              (gethash id (oref team groups))
              (gethash id (oref team ims))))))))

(cl-defmethod slack-room-has-unread-p ((this slack-room) team)
  "Return non-nil when room THIS has unread messages in TEAM."
  (with-slots (counts) team
    (when counts
      (slack-room--has-unread-p this counts))))

(cl-defmethod slack-room--has-unread-p ((this slack-room) counts)
  "Return non-nil when THIS room has unread messages.
COUNTS is the counts argument."
  (slack-counts-channel-unread-p counts this))

(cl-defmethod slack-mpim-p ((_this slack-room))
  "Return non-nil when the room is a multi-party IM."
  nil)

(cl-defmethod slack-room-members ((_this slack-room))
  "Return the list of members of the room."
  nil)

(cl-defmethod slack-room-set-members ((_this slack-room) _members)
  "Store the loaded member list on the room.")

(cl-defmethod slack-room-members-loaded-p ((_this slack-room))
  "Return non-nil when the room's member list is cached."
  nil)

(cl-defmethod slack-room-members-loaded ((_this slack-room))
  "Return the cached member list of the room, or nil.")

(cl-defmethod slack-team-set-room ((this slack-team) room)
  "Store ROOM on team THIS, dispatching by room class."
  (cl-case (eieio-object-class-name room)
    (slack-channel (slack-team-set-channels this (list room)))
    (slack-group (slack-team-set-groups this (list room)))
    (slack-im (slack-team-set-ims this (list room)))))

(defun slack-team--merge-into-table (table items)
  "Merge ITEMS into TABLE, updating existing entries or inserting new ones."
  (cl-loop for item in items
           do (slack-if-let* ((old (gethash (oref item id) table)))
                  (slack-merge old item)
                (puthash (oref item id) item table))))

(cl-defmethod slack-team-set-channels ((this slack-team) channels)
  "Merge CHANNELS into the channels table of team THIS."
  (slack-team--merge-into-table (oref this channels) channels))

(cl-defmethod slack-team-set-groups ((this slack-team) groups)
  "Merge GROUPS into the groups table of team THIS."
  (slack-team--merge-into-table (oref this groups) groups))

(cl-defmethod slack-team-set-ims ((this slack-team) ims)
  "Merge IMS into the ims table of team THIS."
  (slack-team--merge-into-table (oref this ims) ims))

(provide 'slack-room)
;;; slack-room.el ends here
