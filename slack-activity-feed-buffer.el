;;; slack-activity-feed-buffer.el ---                -*- lexical-binding: t; -*-

;; Copyright (C) 2024

;; Author:  <andrea-dev@hotmail.com>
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

;; This buffer allow you to see the latest activity in slack. You can invoke it with `slack-activity-feed-show'.

;;; Code:

(require 'eieio)
(require 'cl-lib)
(require 'slack-util)
(require 'slack-buffer)
(require 'slack-room-buffer)
(require 'slack-search)
(require 'slack-room)
(require 'slack-message-buffer)
(require 'slack-team)
(require 'dash)
(require 'seq)
(require 's)

(declare-function slack-conversations-history "slack-conversations")
(declare-function slack-conversations-replies "slack-conversations")
(declare-function slack-conversations-info "slack-conversations")
(declare-function slack-conversations-mark "slack-conversations")
(declare-function slack-message-create "slack-create-message")
(declare-function slack-message-replace-buffer "slack-message-buffer")
(declare-function slack-emoji-resolve "slack-emoji")

(defun slack-team-ensure-registered (team)
  "Ensure TEAM is the canonical object in the global lookup tables.
Fixes the case where `slack-team-find' would return a stale team
object that lacks rooms or has an unbound id slot."
  (condition-case nil
      (let ((id (oref team id))
            (token (oref team token)))
        (when (and id token)
          (puthash token team slack-teams-by-token)
          (puthash id token slack-tokens-by-id)))
    (error nil)))

(defvar slack-activity-feed-url "https://slack.com/api/activity.feed")
(defvar slack-activity-feed-mark-read-url "https://slack.com/api/activity.markRead")
(defvar slack-activity-feed-mode-show-only-unread nil
  "What the activity feed shows.
Nil shows all activity and t only unread activity.  A name from
`slack-activity-feed-views' shows that view.")
(defcustom slack-activity-feed-watch-channels nil
  "List of channels whose recent messages are included in Activity.
Each entry may be a channel ID such as \"C123\" or a channel name
without its leading #."
  :type '(repeat string)
  :group 'slack)
(defcustom slack-activity-feed-watch-channel-limit 50
  "Maximum number of recent messages fetched per watched channel."
  :type 'integer
  :group 'slack)

(defcustom slack-activity-feed-render-batch-size 5
  "Number of Activity Feed rows to render per incremental batch."
  :type 'integer
  :group 'slack)

(defconst slack-activity-feed-multipart-boundary "----WebKitFormBoundaryh7x3DqJqAIvkEcie")

(cl-defstruct (slack-activity-feed-event-journal
               (:constructor slack-activity-feed-event-journal-create))
  (sequence 0)
  entries
  active-tokens)

(defvar slack-activity-feed--event-journals
  (make-hash-table :test #'eq :weakness 'key)
  "Weak mapping from Slack teams to watched-message event journals.")

(defun slack-activity-feed--watch-channel-limit ()
  "Return the watched-channel history limit as a Slack API string."
  (if (numberp slack-activity-feed-watch-channel-limit)
      (number-to-string slack-activity-feed-watch-channel-limit)
    slack-activity-feed-watch-channel-limit))

(defun slack-activity-feed-toggle-unread ()
  "Toggle between showing all activity and only unread, then refresh.
This leaves any view chosen with `slack-activity-feed-switch-view'."
  (interactive)
  (setq slack-activity-feed-mode-show-only-unread
        (not (slack-activity-feed--mode-unread-only-p)))
  (message (if slack-activity-feed-mode-show-only-unread
               "Showing unread only..."
             "Showing all activity..."))
  (slack-activity-feed-refresh))

(defconst slack-activity-feed-types-all
  "at_user,at_user_group,at_channel,at_everyone,keyword,list_record_assigned,list_user_mentioned,list_todo_notification,list_approval_request,list_approval_reviewed,unjoined_channel_mention,at_user,unjoined_channel_mention,at_channel,at_everyone,at_user_group,keyword,thread_v2,message_reaction,bot_dm_bundle,dm,prejoin_dm_welcome_party_alert,internal_channel_invite,external_channel_invite,external_dm_invite,quietly_added_to_channel,channel,saved_reminder,list_record_edited"
  "Activity types requested for the broad views (all/unreads/vip/...).")

(defconst slack-activity-feed-types-threads "thread_v2"
  "Activity types requested for the threads views.")

(defconst slack-activity-feed-types-mentions
  "at_user,unjoined_channel_mention,at_channel,at_everyone,at_user_group,keyword"
  "Activity types requested for the mentions view.")

(defcustom slack-activity-feed-starred-channel-section-ids nil
  "Channel section id(s) used by the `starred' activity feed view.
Set this to the id of your \"starred channels\" sidebar section (a
string) or a list of ids.  You can discover the id by inspecting the
`activity.feed' request your Slack web client sends for the starred
view.  When nil, the `starred' view behaves like `all'."
  :type '(choice (const :tag "None" nil)
                 (string :tag "Section id")
                 (repeat :tag "Section ids" string))
  :group 'slack)

(defcustom slack-activity-feed-views
  (list
   (cons 'all          `(:types ,slack-activity-feed-types-all :mode "chrono_v1"))
   (cons 'unreads      `(:types ,slack-activity-feed-types-all :mode "chrono_v1"
                                :unread-only t))
   (cons 'vip          `(:types ,slack-activity-feed-types-all :mode "chrono_v1"
                                :priority-only t))
   (cons 'vip-unreads  `(:types ,slack-activity-feed-types-all :mode "chrono_v1"
                                :unread-only t :priority-only t))
   (cons 'threads      `(:types ,slack-activity-feed-types-threads :mode "chrono_v1"))
   (cons 'threads-unreads `(:types ,slack-activity-feed-types-threads :mode "chrono_v1"
                                  :unread-only t))
   (cons 'mentions-unreads `(:types ,slack-activity-feed-types-mentions :mode "chrono_v1"
                                   :unread-only t))
   (cons 'starred
         (lambda ()
           `(:types ,slack-activity-feed-types-all :mode "chrono_v1"
                    :channel-section-ids ,slack-activity-feed-starred-channel-section-ids))))
  "Alist mapping a view name (symbol) to its request params.
Each value is either a plist of params (`:types', `:mode', `:unread-only',
`:priority-only', `:channel-section-ids') or a function returning such a
plist (evaluated each time the view is fetched).  Add your own views
here or with `add-to-list'."
  :type '(alist :key-type symbol :value-type (sexp :tag "params plist or function"))
  :group 'slack)

(defcustom slack-activity-feed-default-view 'all
  "Default view offered by `slack-activity-feed-show' and
`slack-activity-feed-switch-view' when you just press RET."
  :type 'symbol
  :group 'slack)

(defun slack-activity-feed--view-params (view)
  "Return the params plist for VIEW.
VIEW is a symbol from `slack-activity-feed-views', or a params plist,
or a function returning a params plist."
  (let ((spec (if (symbolp view)
                  (cdr (assq view slack-activity-feed-views))
                view)))
    (cond
     ((functionp spec) (funcall spec))
     ((listp spec) spec)
     (t nil))))

(defun slack-activity-feed--fields (team params)
  "Build the alist of multipart form fields for the request from PARAMS."
  (let ((section-ids (plist-get params :channel-section-ids)))
    `(("token" . ,(or (slack-team-enterprise-token team) (slack-team-token team)))
      ("limit" . "20")
      ("types" . ,(plist-get params :types))
      ("mode" . ,(or (plist-get params :mode) "chrono_v1"))
      ("archive_only" . "false")
      ,@(when section-ids
          (list (cons "channel_section_ids" section-ids)))
      ("unread_only" . ,(if (plist-get params :unread-only) "true" "false"))
      ("priority_only" . ,(if (plist-get params :priority-only) "true" "false"))
      ("only_salesforce_channels" . "false")
      ("exclude_automations" . "false")
      ("automations_only" . "false")
      ("is_activity_inbox" . "true"))))

(defun slack-activity-feed--build-body (fields &optional cursor)
  "Build a multipart/form-data body from FIELDS (an alist of name . value).
Nil-valued fields are skipped.  A list value is joined with commas.
CURSOR is the optional pagination cursor."
  (let* ((boundary "----WebKitFormBoundaryemacsSlackActivityFeed")
         (delim (concat "--" boundary))
         (part (lambda (name value)
                 (when value
                   (let ((v (if (listp value)
                                 (mapconcat #'identity value ",")
                               value)))
                     (concat delim "\r\n"
                             "Content-Disposition: form-data; name=\""
                             name "\"\r\n\r\n" v "\r\n"))))))
    (concat
     (mapconcat (lambda (f) (or (funcall part (car f) (cdr f)) ""))
                fields "")
     (or (funcall part "cursor" cursor) "")
     (funcall part "_x_reason" "fetchActivityFeed")
     (funcall part "_x_mode" "online")
     (funcall part "_x_sonic" "true")
     (funcall part "_x_app_name" "client")
     delim "--\r\n")))

(defun slack-activity-feed--boundary ()
  "The multipart boundary string used by `slack-activity-feed-request'."
  "----WebKitFormBoundaryemacsSlackActivityFeed")

(cl-defun slack-activity-feed--mode-view
    (&optional (mode slack-activity-feed-mode-show-only-unread))
  "Return the view that Activity Feed MODE names, or nil.
MODE is nil for all activity, t for unread only, or a view name from
`slack-activity-feed-views'."
  (and mode (not (eq mode t)) mode))

(cl-defun slack-activity-feed--mode-unread-only-p
    (&optional (mode slack-activity-feed-mode-show-only-unread))
  "Return non-nil when Activity Feed MODE shows only unread activity."
  (if (slack-activity-feed--mode-view mode)
      (and (plist-get (slack-activity-feed--view-params mode) :unread-only)
           t)
    (and mode t)))

(defun slack-activity-feed--jbool (jf)
  "Return nil if JF is JSON false, t otherwise."
  (not (eq jf :json-false)))

(defun slack-activity-feed--request-data (token mode &optional cursor)
  "Build multipart form data for the activity feed request.
TOKEN is the token argument.
MODE is the mode argument."
  (let ((fields (delq nil
                      (list (cons "token" token)
                            (cons "limit" "20")
                            (cons "types" "thread_v2,dm,generic_system_alert,message_reaction,internal_channel_invite,list_record_edited,bot_dm_bundle,at_user,at_user_group,at_channel,at_everyone,keyword,list_record_assigned,list_user_mentioned,external_channel_invite,shared_workspace_invite,external_dm_invite")
                            (cons "mode" mode)
                            (and cursor (cons "cursor" cursor))
                            (cons "_x_reason" "fetchActivityFeed")
                            (cons "_x_mode" "online")
                            (cons "_x_sonic" "true")
                            (cons "_x_app_name" "client")))))
    (concat
     (mapconcat #'(lambda (field)
                    (format "--%s\r\nContent-Disposition: form-data; name=\"%s\"\r\n\r\n%s\r\n"
                            slack-activity-feed-multipart-boundary
                            (car field)
                            (cdr field)))
                fields
                "")
     (format "--%s--\r\n" slack-activity-feed-multipart-boundary))))

(defun slack-activity-feed--parse-item (item-data)
  "Parse a single ITEM-DATA plist from the activity.feed API response."
  (let* ((i (plist-get item-data :item))
         (type (plist-get i :type))
         (m (plist-get i :message))
         (r (plist-get i :reaction))
         (bundle-payload (plist-get (plist-get i :bundle_info) :payload))
         (bundle-msg (plist-get bundle-payload :message))
         ;; thread_v2: thread entry with channel_id, thread_ts, latest_ts
         (thread-entry (plist-get bundle-payload :thread_entry))
         ;; dm: DM entry with latest_message containing ts and channel
         (dm-entry (plist-get (plist-get bundle-payload :dm_entry) :latest_message))
         ;; generic_system_alert: channel invite with click_target_id
         (alert-payload (plist-get i :generic_system_alert_payload))
         ;; Resolve ts and channel from whichever source is available
         (ts (or (plist-get m :ts)
                 (plist-get bundle-msg :ts)
                 (plist-get thread-entry :latest_ts)
                 (plist-get dm-entry :ts)))
         (channel (or (plist-get m :channel)
                      (plist-get bundle-msg :channel)
                      (plist-get thread-entry :channel_id)
                      (plist-get dm-entry :channel)
                      (plist-get alert-payload :click_target_id)))
         (thread-ts (or (plist-get m :thread_ts)
                        (plist-get thread-entry :thread_ts))))
    (make-instance
     'slack-activity
     :is-unread (slack-activity-feed--jbool (plist-get item-data :is_unread))
     :feed-ts (format "%s" (plist-get item-data :feed_ts))
     :feed-key (when-let ((k (plist-get item-data :key))) (format "%s" k))
     :item (make-instance
            'activity-item
            :type type
            :message (make-instance
                      'activity-message
                      :ts (format "%s" (or ts "0"))
                      :channel (format "%s" (or channel "unknown"))
                      :is-broadcast (slack-activity-feed--jbool
                                     (plist-get m :is_broadcast))
                      :thread-ts (when thread-ts (format "%s" thread-ts))
                      :author-id (when-let ((id (or (plist-get m :author_user_id)
                                                    (plist-get bundle-msg :author_user_id))))
                                   (format "%s" id)))
            :reaction (when r (make-instance
                               'activity-reaction
                               :user (format "%s" (plist-get r :user))
                               :name (format "%s" (plist-get r :name))))))))

(defun slack-activity-feed--cached-message (ts room)
  "Return cached message TS from ROOM, or nil."
  (when (and room ts)
    (condition-case nil
        (slack-room-find-message room ts)
      (error nil))))

(defun slack-activity-feed--find-message (ts messages)
  "Return message TS from MESSAGES, or nil."
  (cl-find-if
   (lambda (message)
     (equal (slack-ts message) ts))
   messages))

(defun slack-activity-feed--prefetch-messages (activities team callback
                                                          &optional messages-callback
                                                          unavailable-callback)
  "Prefetch uncached messages for ACTIVITIES in parallel, then call CALLBACK.
Fires async API requests for all messages not already in cache,
and invokes CALLBACK (with no arguments) once every request has
completed (or immediately if all messages are cached).
When MESSAGES-CALLBACK is non-nil, call it with ROOM and the fetched
messages after each successful fetch.
When UNAVAILABLE-CALLBACK is non-nil, call it with the activity whose
message could not be fetched.
TEAM is the team argument."
  (let* ((pending (list 0))   ; boxed counter for mutation in closures
         (items
          (cl-loop
           for activity in activities
           for item = (oref activity item)
           collect (let ((msg (oref item message)))
                     (list activity
                           (oref msg source-message)
                           (oref msg ts)
                           (oref msg channel)
                           (oref msg thread-ts))))))
    ;; Count how many need fetching
    (dolist (entry items)
      (let* ((source-message (nth 1 entry))
             (ts (nth 2 entry))
             (channel (nth 3 entry))
             (room (slack-room-find channel team)))
        (when (and (not source-message)
                   room
                   (not (equal ts "0"))
                   (not (equal channel "unknown"))
                   (not (slack-activity-feed--cached-message ts room)))
          (cl-incf (car pending)))))
    (if (= 0 (car pending))
        ;; All cached — render immediately
        (funcall callback)
      ;; Fire parallel async requests
      (dolist (entry items)
        (let* ((activity (nth 0 entry))
               (source-message (nth 1 entry))
               (ts (nth 2 entry))
               (channel (nth 3 entry))
               (thread-ts (nth 4 entry))
               (room (slack-room-find channel team)))
          (when (and (not source-message)
                     room
                     (not (equal ts "0"))
                     (not (equal channel "unknown"))
                     (not (slack-activity-feed--cached-message ts room)))
            ;; conversations.replies accepts any message ts and returns
            ;; the message with its thread_ts, so it also covers replies
            ;; whose Activity payload omits thread_ts (message_reaction,
            ;; at_user).  conversations.history cannot return replies.
            (condition-case err
                (slack-conversations-replies
                 room (or thread-ts ts) team
                 :oldest ts
                 :inclusive "true"
                 :limit "1"
                 :after-success
                 (lambda (messages &rest _)
                   (if (slack-activity-feed--find-message ts messages)
                       (let ((matching-messages
                              (list (slack-activity-feed--find-message
                                     ts messages))))
                         (slack-room-set-messages
                          room matching-messages team)
                         (when (functionp messages-callback)
                           (funcall messages-callback
                                    room matching-messages)))
                     (when (functionp unavailable-callback)
                       (funcall unavailable-callback activity)))
                   (when (= 0 (cl-decf (car pending)))
                     (funcall callback)))
                 :on-error
                 (lambda (&rest _)
                   (when (functionp unavailable-callback)
                     (funcall unavailable-callback activity))
                   (when (= 0 (cl-decf (car pending)))
                     (funcall callback))))
              (error
               (message "slack-activity-feed: prefetch error for %s: %S" ts err)
               (when (functionp unavailable-callback)
                 (funcall unavailable-callback activity))
               (when (= 0 (cl-decf (car pending)))
                 (funcall callback))))))))))

(defun slack-activity-feed--prefetch-rooms (activities team callback)
  "Prefetch uncached rooms for ACTIVITIES in TEAM, then call CALLBACK.
Fire async `slack-conversations-info' requests for channel IDs not
in the local cache.  CALLBACK is invoked with no arguments once
every request completes, or immediately when all rooms are cached."
  (let* ((pending (list 0))
         (seen (make-hash-table :test #'equal))
         (missing-ids
          (cl-loop
           for activity in activities
           for item = (oref activity item)
           for channel = (oref (oref item message) channel)
           unless (or (null channel)
                      (gethash channel seen)
                      (equal channel "unknown")
                      (slack-room-find channel team))
           collect (progn (puthash channel t seen) channel))))
    (if (null missing-ids)
        (funcall callback)
      (setcar pending (length missing-ids))
      (dolist (channel-id missing-ids)
        (condition-case err
            (slack-conversations-info
             channel-id team
             (lambda ()
               (when (= 0 (cl-decf (car pending)))
                 (funcall callback)))
             (lambda (&rest _)
               (when (= 0 (cl-decf (car pending)))
                 (funcall callback))))
          (error
           (message "slack-activity-feed: room prefetch error for %s: %S"
                    channel-id err)
           (when (= 0 (cl-decf (car pending)))
             (funcall callback))))))))

(defun slack-activity-feed--watched-room (channel team)
  "Return the watched room named or identified by CHANNEL in TEAM.
Private channels live in the team's groups table, so search it too;
an unresolved entry is logged instead of being silently dropped."
  (or (slack-room-find channel team)
      (cl-loop for room being the hash-values of (oref team channels)
               when (string= channel (slack-room-name room team))
               return room)
      (cl-loop for room being the hash-values of (oref team groups)
               when (string= channel (slack-room-name room team))
               return room)
      (prog1 nil
        (slack-log (format "Watched channel not found: %s" channel)
                   team :level 'warn))))

(defun slack-activity-feed--watched-rooms (team)
  "Return the configured Activity watch rooms for TEAM."
  (delq nil
        (delete-dups
         (mapcar (lambda (channel)
                   (slack-activity-feed--watched-room channel team))
                 slack-activity-feed-watch-channels))))

(defun slack-activity-feed--watched-room-p (room team)
  "Return non-nil when ROOM is watched for Activity in TEAM."
  (memq room (slack-activity-feed--watched-rooms team)))

(defun slack-activity-feed--message-unread-p (message room)
  "Return non-nil when MESSAGE is newer than ROOM's last-read marker."
  (let ((last-read (oref room last-read))
        (ts (slack-ts message)))
    (or (string= "0" last-read)
        (string< last-read ts))))

(defun slack-activity-feed-watch-channel-message (message room team)
  "Update Activity unread state for a watched-channel MESSAGE.
ROOM is the room containing MESSAGE, and TEAM is the Slack team."
  (when (and (slack-activity-feed--watched-room-p room team)
             (slack-activity-feed--message-unread-p message room))
    (setq slack-has-unreads t
          slack-unread-count (1+ (or slack-unread-count 0)))
    (let ((activity (slack-activity-feed--message-activity message room)))
      (slack-activity-feed--event-journal-record team activity)
      (slack-activity-feed--cache-update-activity team activity))
    (force-mode-line-update)))

(defun slack-activity-feed--message-activity (message room)
  "Return an Activity entry for MESSAGE from ROOM."
  (let ((ts (slack-ts message)))
    (make-instance
     'slack-activity
     :is-unread (slack-activity-feed--message-unread-p message room)
     :feed-ts ts
     :item (make-instance
            'activity-item
            :type "channel_message"
            :message (make-instance
                      'activity-message
                      :ts ts
                      :channel (oref room id)
                      :is-broadcast nil
                      :thread-ts (and (slot-boundp message 'thread-ts)
                                      (oref message thread-ts))
                      :author-id (slack-message-sender-id message)
                      :source-message message)
            :reaction nil))))

(defun slack-activity-feed--fetch-watched-activities (team callback)
  "Fetch watched-channel Activity entries for TEAM, then call CALLBACK.
CALLBACK receives a list of `slack-activity' objects."
  (let* ((rooms (slack-activity-feed--watched-rooms team))
         (pending (list (length rooms)))
         (activities nil))
    (if (null rooms)
        (funcall callback nil)
      (cl-labels
          ((finish ()
                   (when (= 0 (cl-decf (car pending)))
                     (funcall callback activities)))
           (fetch-history
            (room)
            (slack-conversations-history
             room team
             :limit (slack-activity-feed--watch-channel-limit)
             :after-success
             (lambda (messages &rest _)
               (slack-room-set-messages room messages team)
               (setq activities
                     (nconc activities
                            (mapcar (lambda (message)
                                      (slack-activity-feed--message-activity
                                       message room))
                                    messages)))
               (finish))
             :on-error
             (lambda (&rest _)
               (finish)))))
        (dolist (room rooms)
          (slack-conversations-info
           (oref room id)
           team
           (lambda ()
             (fetch-history room))
           (lambda (&rest _)
             (fetch-history room))))))))

(defun slack-activity-feed--activity-key (activity)
  "Return the deduplication key for ACTIVITY."
  (let ((message (oref (oref activity item) message)))
    (cons (oref message channel)
          (oref message ts))))

(defun slack-activity-feed--merge-activities (activities extra-activities)
  "Merge ACTIVITIES and EXTRA-ACTIVITIES, newest first."
  (let ((seen (make-hash-table :test 'equal))
        (merged (copy-sequence activities)))
    (dolist (activity activities)
      (puthash (slack-activity-feed--activity-key activity) t seen))
    (dolist (activity extra-activities)
      (let ((key (slack-activity-feed--activity-key activity)))
        (unless (gethash key seen)
          (puthash key t seen)
          (push activity merged))))
    (sort merged
          (lambda (a b)
            (> (string-to-number (oref a feed-ts))
               (string-to-number (oref b feed-ts)))))))

(defun slack-activity-feed--filter-mode-activities (activities)
  "Return ACTIVITIES visible in the current Activity Feed mode."
  (if (slack-activity-feed--mode-unread-only-p)
      (cl-remove-if-not
       (lambda (activity)
         (oref activity is-unread))
       activities)
    activities))

(defun slack-activity-feed--fetch-mode-watched-activities (team mode callback)
  "Fetch TEAM's watched-channel entries for Activity Feed MODE.
CALLBACK receives a list of `slack-activity' objects.  A view shows only
what Slack returns for it, so CALLBACK then receives nil."
  (if (slack-activity-feed--mode-view mode)
      (funcall callback nil)
    (slack-activity-feed--fetch-watched-activities team callback)))

(defun slack-activity-feed--with-watched-activities (activities team callback)
  "Call CALLBACK with ACTIVITIES plus watched-channel entries for TEAM."
  (slack-activity-feed--fetch-watched-activities
   team
   (lambda (extra-activities)
     (funcall callback
              (slack-activity-feed--filter-mode-activities
               (slack-activity-feed--merge-activities
                activities extra-activities))))))

(cl-defun slack-activity-feed--page-key
    (&optional (mode slack-activity-feed-mode-show-only-unread))
  "Return the durable Activity Feed key for MODE."
  (list 'activity-feed mode))

(defun slack-activity-feed--cache-key (team)
  "Return a callback-safe Activity Feed cache key for TEAM."
  (slack-team-ensure-registered team)
  (list (oref team id) slack-activity-feed-mode-show-only-unread))

(defun slack-activity-feed--cache-get (team)
  "Return TEAM's cached Activity Feed snapshot."
  (slack-page-state-value
   (slack-team-page-state team (slack-activity-feed--page-key))))

(defun slack-activity-feed--store-snapshot
    (team mode activities pagination &optional expected-generation)
  "Store ACTIVITIES and PAGINATION for TEAM's Activity Feed MODE.
Return nil without superseding an in-flight or unexpected generation.
When EXPECTED-GENERATION is non-nil, require it to remain current."
  (let* ((snapshot (list :activities activities
                         :pagination pagination
                         :updated-at (current-time)))
         (state (slack-team-page-state
                 team (slack-activity-feed--page-key mode))))
    (when (and (not (slack-page-state-in-flight-p state))
               (or (null expected-generation)
                   (= expected-generation
                      (slack-page-state-generation state))))
      (slack-page-state-store
       state snapshot pagination
       (and pagination (not (string-empty-p pagination))))
      snapshot)))

(defun slack-activity-feed--cache-put (team activities pagination)
  "Cache ACTIVITIES and PAGINATION for TEAM."
  (slack-activity-feed--store-snapshot
   team slack-activity-feed-mode-show-only-unread activities pagination))

(defun slack-activity-feed--cache-put-key
    (key activities pagination &optional expected-generation)
  "Cache ACTIVITIES and PAGINATION under Activity Feed cache KEY.
EXPECTED-GENERATION, when non-nil, rejects a stale asynchronous write."
  (let ((team (slack-team-find (car key))))
    (unless team
      (error "Cannot resolve Activity Feed team %S" (car key)))
    (slack-activity-feed--store-snapshot
     team (cadr key) activities pagination expected-generation)))

(defun slack-activity-feed--cache-keys-for-team (team)
  "Return Activity Feed cache keys currently stored for TEAM."
  (let (keys)
    (maphash
     (lambda (key _state)
       (when (eq (car-safe key) 'activity-feed)
         (push key keys)))
     (oref team page-states))
    keys))

(defun slack-activity-feed--activity-keys (activities)
  "Return stable identity keys for ACTIVITIES."
  (mapcar #'slack-activity-feed--activity-key activities))

(defun slack-activity-feed--snapshot-changed-p (old new)
  "Return non-nil when Activity Feed snapshot OLD differs from NEW."
  (not (equal (and old (slack-activity-feed--activity-keys
                       (plist-get old :activities)))
              (and new (slack-activity-feed--activity-keys
                       (plist-get new :activities))))))

(defvar slack-activity-feed--all-buffer nil
  "The all-workspaces Activity Feed buffer object, or nil.")

(defun slack-activity-feed--team-buffers (team)
  "Return the Activity Feed buffer objects that can show TEAM's entries.
These are TEAM's own feed buffer and the all-workspaces feed buffer."
  (delq nil (list (slack-buffer-find 'slack-activity-feed-buffer team)
                  slack-activity-feed--all-buffer)))

(defun slack-activity-feed--visible-p (team)
  "Return non-nil when a buffer showing TEAM's Activity Feed is visible."
  (cl-some (lambda (buffer)
             (when-let* ((buf (and (slot-boundp buffer 'buf) (oref buffer buf))))
               (and (buffer-live-p buf) (get-buffer-window buf t))))
           (slack-activity-feed--team-buffers team)))

(defun slack-activity-feed--selected-team ()
  "Return the Activity Feed buffer team or select the current Slack team."
  (if (and (boundp 'slack-current-buffer)
           slack-current-buffer
           (object-of-class-p slack-current-buffer
                              'slack-activity-feed-buffer))
      (slack-buffer-team slack-current-buffer)
    (slack-team-select)))

(defun slack-activity-feed--refresh-cache (team &optional after-refresh quiet)
  "Refresh TEAM's Activity Feed cache without changing visible buffers.
Call AFTER-REFRESH with the old and new snapshots when done.  If
QUIET is nil, notify when a visible Activity Feed has newer cached
content."
  ;; Capture the feed mode and cache key now: the request is async,
  ;; and any let-binding of the mode variable has unwound by the time
  ;; the callbacks run, which would store this snapshot under the
  ;; wrong cache key.
  (let* ((mode slack-activity-feed-mode-show-only-unread)
         (key (slack-activity-feed--cache-key team))
         (state (slack-team-page-state
                 team (slack-activity-feed--page-key mode)))
         (generation (slack-page-state-generation state))
         (old-snapshot
          (slack-page-state-value state)))
    (slack-activity-feed-request
     team
     (lambda (data)
       (let ((activities (mapcar #'slack-activity-feed--parse-item
                                 (plist-get data :items)))
             (pagination (plist-get (plist-get data :response_metadata)
                                    :next_cursor)))
         (slack-activity-feed--fetch-mode-watched-activities
          team mode
          (lambda (extra-activities)
            (let ((new-snapshot
                   (slack-activity-feed--cache-put-key
                    key
                    (let ((slack-activity-feed-mode-show-only-unread mode))
                      (slack-activity-feed--filter-mode-activities
                       (slack-activity-feed--merge-activities
                        activities extra-activities)))
                    pagination generation)))
              (when new-snapshot
                (when (and (not quiet)
                           (slack-activity-feed--visible-p team)
                           (slack-activity-feed--snapshot-changed-p
                            old-snapshot new-snapshot))
                  (message
                   (concat "Activity feed has newer cached results; "
                           "press g to refresh.")))
                (when after-refresh
                  (funcall after-refresh old-snapshot new-snapshot)))))))))))

(defun slack-activity-feed--cache-update-activity (team activity)
  "Merge ACTIVITY into any existing Activity Feed cache snapshots for TEAM."
  (let ((changed nil))
    (dolist (key (slack-activity-feed--cache-keys-for-team team))
      (let* ((state (slack-team-page-state team key))
             (snapshot (slack-page-state-value state))
             (old-activities (plist-get snapshot :activities)))
        (unless (or (slack-activity-feed--mode-view (cadr key))
                    (and (cadr key) (not (oref activity is-unread))))
          (let ((new-activities
                 (slack-activity-feed--apply-event-activities
                  old-activities (list activity))))
            (unless (equal (slack-activity-feed--activity-keys old-activities)
                           (slack-activity-feed--activity-keys new-activities))
              (if (slack-page-state-in-flight-p state)
                  (when (and (slack-page-state-loaded-p state) snapshot)
                    (setf (plist-get snapshot :activities) new-activities
                          (slack-page-state-updated-at state) (current-time))
                    (setq changed t))
                (when (slack-activity-feed--store-snapshot
                       team (cadr key) new-activities
                       (plist-get snapshot :pagination))
                  (setq changed t))))))))
    (when (and changed (slack-activity-feed--visible-p team))
      (message "Activity feed has newer cached results; press g to refresh."))
    changed))

(defun slack-activity-feed--apply-event-activities (activities events)
  "Replay watched-message EVENTS over ACTIVITIES in occurrence order."
  (dolist (activity events activities)
    (setq activities
          (slack-activity-feed--merge-activities
           (list activity) activities))))

(defun slack-activity-feed--event-journal-register (team)
  "Register an Activity Feed request for TEAM and return its event token."
  (let* ((journal (slack-activity-feed--event-journal team))
         (token
          (cons journal (slack-activity-feed-event-journal-sequence journal))))
    (push token (slack-activity-feed-event-journal-active-tokens journal))
    token))

(defun slack-activity-feed--event-journal-release (team token)
  "Release TEAM's Activity Feed event TOKEN and prune retained events."
  (when token
    (let ((journal (gethash team slack-activity-feed--event-journals)))
      (when (eq journal (car-safe token))
        (setf (slack-activity-feed-event-journal-active-tokens journal)
              (delq token
                    (slack-activity-feed-event-journal-active-tokens journal)))
        (slack-activity-feed--event-journal-prune journal)))))

(defun slack-activity-feed--event-journal-record (team activity)
  "Record TEAM's watched-message ACTIVITY for every active feed request."
  (let ((journal (gethash team slack-activity-feed--event-journals)))
    (when (and journal
               (slack-activity-feed-event-journal-active-tokens journal))
      (let ((sequence
             (1+ (slack-activity-feed-event-journal-sequence journal))))
        (setf (slack-activity-feed-event-journal-sequence journal) sequence)
        (push (cons sequence activity)
              (slack-activity-feed-event-journal-entries journal))))))

(defun slack-activity-feed--event-journal-events-since (team token)
  "Return TEAM's watched-message events recorded after TOKEN."
  (let ((journal (gethash team slack-activity-feed--event-journals)))
    (unless (eq journal (car-safe token))
      (error "Activity Feed event token belongs to another team"))
    (mapcar
     #'cdr
     (nreverse
      (cl-remove-if-not
       (lambda (entry) (> (car entry) (cdr token)))
       (copy-sequence
        (slack-activity-feed-event-journal-entries journal)))))))

(defun slack-activity-feed--event-journal (team)
  "Return TEAM's watched-message event journal, creating it when absent."
  (or (gethash team slack-activity-feed--event-journals)
      (let ((journal (slack-activity-feed-event-journal-create)))
        (puthash team journal slack-activity-feed--event-journals)
        journal)))

(defun slack-activity-feed--event-journal-prune (journal)
  "Discard entries from JOURNAL that no active request can need."
  (let ((tokens (slack-activity-feed-event-journal-active-tokens journal)))
    (setf (slack-activity-feed-event-journal-entries journal)
          (if tokens
              (let ((oldest (apply #'min (mapcar #'cdr tokens))))
                (cl-remove-if
                 (lambda (entry) (<= (car entry) oldest))
                 (slack-activity-feed-event-journal-entries journal)))
            nil))))

(defun slack-activity-feed--cache-merge-activities
    (team activities &optional expected-generations)
  "Merge ACTIVITIES into existing Activity Feed cache snapshots for TEAM.
EXPECTED-GENERATIONS is an alist of keys and generations captured before an
asynchronous request; states missing from it or since advanced are skipped."
  (let ((changed nil))
    (dolist (key (slack-activity-feed--cache-keys-for-team team))
      (let* ((state (slack-team-page-state team key))
             (expected (and expected-generations
                            (assoc key expected-generations)))
             (generation (and expected (cdr expected)))
             (snapshot (slack-page-state-value state))
             (old-activities (plist-get snapshot :activities))
             (new-activities
              (slack-activity-feed--merge-activities
               activities old-activities)))
        (unless (or (slack-activity-feed--mode-view (cadr key))
                    (and expected-generations
                         (or (null expected)
                             (/= generation
                                 (slack-page-state-generation state))))
                    (equal (slack-activity-feed--activity-keys old-activities)
                           (slack-activity-feed--activity-keys new-activities)))
          (when (slack-activity-feed--store-snapshot
                 team (cadr key) new-activities
                 (plist-get snapshot :pagination) generation)
            (setq changed t)))))
    (when (and changed (slack-activity-feed--visible-p team))
      (message "Activity feed has newer cached results; press g to refresh."))
    changed))

(defvar slack-activity-refresh-debounce)

(defvar slack-activity-feed--event-refresh-time 0
  "Time of the last event-driven Activity cache refresh.")

(defun slack-activity-feed-refresh-cache-from-event (team)
  "Refresh existing Activity Feed cache snapshots for TEAM after an event.
This updates cache data only; it does not redraw visible Activity
Feed buffers.  Refreshes are debounced with
`slack-activity-refresh-debounce': message and reaction events can
arrive several times per second in a busy workspace, and each
unthrottled refresh issues one activity.feed request per cached
snapshot plus per-watched-channel history calls."
  (let ((now (float-time)))
    (when (< slack-activity-refresh-debounce
             (- now slack-activity-feed--event-refresh-time))
      (setq slack-activity-feed--event-refresh-time now)
      (dolist (key (slack-activity-feed--cache-keys-for-team team))
        (let ((state (slack-team-page-state team key))
              (slack-activity-feed-mode-show-only-unread (cadr key)))
          (unless (slack-page-state-in-flight-p state)
            (slack-activity-feed--refresh-cache team)))))))

(defun slack-activity-feed-request (team &optional after-success cursor on-error)
  "Request activity feed for CHANNEL-ID of TEAM.
Run an action on the data returned with AFTER-SUCCESS.
CURSOR is the cursor argument.  ON-ERROR is invoked on API or
transport failure so callers can clear their pending state.
When `slack-activity-feed-mode-show-only-unread' names a view from
`slack-activity-feed-views', request that view."
  (let* ((request-mode slack-activity-feed-mode-show-only-unread)
         (view-params (and (slack-activity-feed--mode-view request-mode)
                           (slack-activity-feed--view-params request-mode))))
    (cl-labels
        ((fail (&rest args)
           (when (functionp on-error)
             (apply on-error args)))
         (on-success (&key data &allow-other-keys)
           (slack-request-handle-error
            (data "slack-activity-feed-request" #'fail)
            (if after-success
                (funcall after-success data)))))
      (slack-request
       (slack-request-create
        slack-activity-feed-url
        team
        :type "POST"
        :success #'on-success
        :error (lambda (&rest args) (apply #'fail args))
        :data (lambda (token)
                (if view-params
                    (let ((fields (slack-activity-feed--fields
                                   team view-params)))
                      (setcdr (assoc "token" fields) token)
                      (slack-activity-feed--build-body fields cursor))
                  (let ((mode (if (slack-activity-feed--mode-unread-only-p
                                   request-mode)
                                  "priority_unreads_v1"
                                "chrono_reads_and_unreads")))
                    (slack-activity-feed--request-data token mode cursor))))
        :headers (list
                  (cons "content-type"
                        (format "multipart/form-data; boundary=%s"
                                (if view-params
                                    (slack-activity-feed--boundary)
                                  slack-activity-feed-multipart-boundary)))))))))

(defclass slack-activity-feed ()
  ((activities :initarg :activities :initform nil :type (or null list))
   (pagination :initarg :pagination :initform nil :type (or null string))
   (last :initarg :last :initform nil :type (or null integer))
   (view :initarg :view :initform nil :type (or null symbol)
         :documentation "The `slack-activity-feed-views' name used to fetch
this feed, reused for pagination.")))

(defun slack-activity-feed--prepare-buffer ()
  "Apply Activity Feed display invariants in the current buffer."
  (setq-local lui-max-buffer-size nil))

(defvar slack-activity-feed-buffer-message-keymap
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map slack-message-keymap)
    (define-key map (kbd "u") #'slack-activity-feed-toggle-unread)
    map)
  "Keymap for message regions in `slack-activity-feed-buffer-mode'.
Inherits from `slack-message-keymap'; bindings here shadow the
shared message commands only on activity feed entries.")

(define-derived-mode slack-activity-feed-buffer-mode slack-buffer-mode "Slack Activity Feed"
  "Major mode for the Slack activity feed.

Message-region bindings (active when point is on an activity entry):
\\{slack-activity-feed-buffer-message-keymap}
Buffer-wide bindings:
\\{slack-activity-feed-buffer-mode-map}"
  (add-hook 'lui-pre-output-hook 'slack-mrkdwn-add-face nil t)
  (add-hook 'lui-pre-output-hook 'slack-display-inline-action t t)
  (add-hook 'post-command-hook #'slack-buffer--maybe-load-more-at-end nil t)
  (setq-local revert-buffer-function
              (lambda (_ignore-auto _noconfirm)
                (slack-activity-feed-refresh)))
  (setq-local slack-buffer-message-keymap slack-activity-feed-buffer-message-keymap)
  (cursor-sensor-mode)
  (slack-activity-feed--prepare-buffer))

(defclass slack-activity-feed-buffer (slack-room-buffer)
  ((activity-feed :initarg :activity-feed :type slack-activity-feed)
   (cached-team :initarg :cached-team :initform nil)
   (page-key :initarg :page-key :initform nil)
   (render-timer :initarg :render-timer :initform nil)))

(cl-defmethod slack-buffer-team ((this slack-activity-feed-buffer))
  "Return the team for THIS buffer, preferring the cached reference."
  (or (oref this cached-team) (cl-call-next-method)))

(cl-defmethod slack-buffer-room ((this slack-activity-feed-buffer))
  "Return the room for THIS message at point.
Unlike single-room buffers, the activity feed shows messages from
many rooms.  The room is resolved from text properties at or near
point.  As a last resort, the TS at point is matched against the
cached activity list to recover the channel."
  (let* ((team (or (slack-activity-feed--team-at (point))
                   (slack-buffer-team this)))
         (room-id (or (slack-activity-feed--room-id-at (point))
                      (slack-activity-feed--room-id-from-ts
                       this (get-text-property (point) 'ts)))))
    (when (and room-id team)
      (slack-room-find room-id team))))

(defun slack-activity-feed--property-at (pos property)
  "Return text PROPERTY from POS or the nearest entry text around it.
Checks POS itself, the current line, then searches backward and
forward by property boundaries."
  (or (get-text-property pos property)
      (save-excursion
        (goto-char pos)
        (cl-loop for i from (pos-bol) to (pos-eol)
                 for value = (get-text-property i property)
                 if value return value))
      (let ((prev (previous-single-property-change pos property)))
        (and prev (> prev (point-min))
             (get-text-property (1- prev) property)))
      (let ((next (next-single-property-change pos property)))
        (and next (get-text-property next property)))))

(defun slack-activity-feed--room-id-at (pos)
  "Return room-id from text properties at or near POS."
  (slack-activity-feed--property-at pos 'room-id))

(defun slack-activity-feed--team-at (pos)
  "Return the Slack team recorded on the feed entry at or near POS."
  (when-let* ((id (slack-activity-feed--property-at pos 'team-id)))
    (slack-team-find id)))

(defun slack-activity-feed--room-id-from-ts (buffer ts)
  "Look up the channel for TS from BUFFER's cached activity list.
Falls back to the activity feed data structure when text
properties are unreliable."
  (when ts
    (cl-loop for activity in (oref (oref buffer activity-feed) activities)
             for msg = (oref (oref activity item) message)
             when (equal (oref msg ts) ts)
             return (oref msg channel))))

(defun slack-activity-feed--activity-from-ts (buffer ts)
  "Return the activity in BUFFER whose message timestamp is TS."
  (cl-loop for activity in (oref (oref buffer activity-feed) activities)
           for msg = (oref (oref activity item) message)
           when (equal (oref msg ts) ts)
           return activity))

(cl-defmethod slack-buffer-name ((_class (subclass slack-activity-feed-buffer)) team)
  "Return the display buffer name for the activity feed buffer.
TEAM is the team argument."
  (format "*slack: %s Activity Feed*"
          (oref team name)))

(cl-defmethod slack-buffer-name ((this slack-activity-feed-buffer))
  "Return the display buffer name for THIS buffer."
  (format "*slack: %s Activity Feed*"
          (slack-team-name (slack-buffer-team this))))

(cl-defmethod slack-buffer-key ((_class (subclass slack-activity-feed-buffer)))
  "Return the class-level buffer key for the activity feed buffer."
  "activity feed")

(cl-defmethod slack-buffer-key ((_this slack-activity-feed-buffer))
  "Return the lookup key identifying the buffer for the activity feed buffer."
  (slack-buffer-key 'slack-activity-feed-buffer))

(cl-defmethod slack-team-buffer-key ((_class (subclass slack-activity-feed-buffer)))
  "Return the team-scoped class-level buffer key for the activity feed buffer."
  'slack-activity-feed-buffer)

(defun slack-activity-feed--cancel-render-timer (buffer)
  "Cancel BUFFER's pending incremental render timer."
  (when-let ((timer (and (slot-boundp buffer 'render-timer)
                         (oref buffer render-timer))))
    (cancel-timer timer)
    (oset buffer render-timer nil)))

(defun slack-activity-feed--insert-activity-batch (buffer activities)
  "Insert ACTIVITIES into BUFFER's live Emacs buffer.
Does nothing when the underlying buffer has been killed:
`slack-buffer-buffer' would re-create and fully re-render it, after
which the pending render chain would append its batches again."
  (when (and activities (buffer-live-p (oref buffer buf)))
    (with-current-buffer (oref buffer buf)
      (slack-buffer-with-deferred-hooks
        (dolist (activity activities)
          (slack-buffer-insert buffer activity))))))

(defun slack-activity-feed--render-activities (buffer activities)
  "Render ACTIVITIES into BUFFER incrementally."
  (slack-activity-feed--cancel-render-timer buffer)
  (let* ((batch-size (max 1 slack-activity-feed-render-batch-size))
         (initial (seq-take activities batch-size))
         (remaining (nthcdr (length initial) activities)))
    (slack-activity-feed--insert-activity-batch buffer initial)
    (when remaining
      (cl-labels
          ((render-next
            ()
            (if (not (buffer-live-p (oref buffer buf)))
                (oset buffer render-timer nil)
              (let* ((batch (seq-take remaining batch-size))
                     (batch-length (length batch)))
                (setq remaining (nthcdr batch-length remaining))
                (slack-activity-feed--insert-activity-batch buffer batch)
                (if remaining
                    (oset buffer render-timer
                          (run-at-time 0.01 nil #'render-next))
                  (oset buffer render-timer nil))))))
        (oset buffer render-timer
              (run-at-time 0.01 nil #'render-next))))))

(defun slack-activity-feed--replace-live-contents (buffer activities)
  "Replace BUFFER's live Lui output with ACTIVITIES."
  (slack-activity-feed--cancel-render-timer buffer)
  (when (buffer-live-p (oref buffer buf))
    (with-current-buffer (oref buffer buf)
      (let ((point-state (slack-feed--capture-point-state)))
        (unwind-protect
            (slack-buffer-widen
             (let ((inhibit-read-only t))
               (delete-region (point-min) lui-output-marker))
             (goto-char (point-min))
             (slack-activity-feed--render-activities buffer activities))
          (slack-feed--restore-point-state point-state))))))

(defun slack-activity-feed-render-page-state (buffer state)
  "Render BUFFER from Activity Feed STATE."
  (let* ((snapshot (slack-page-state-value state))
         (activities (plist-get snapshot :activities))
         (pagination (plist-get snapshot :pagination)))
    (oset buffer activity-feed
          (make-instance 'slack-activity-feed
                         :activities activities
                         :pagination pagination
                         :last nil))
    (slack-activity-feed--replace-live-contents buffer activities)
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (point-min))
        (slack-buffer-insert-page-status buffer state)))))

(defun slack-create-activity-feed-buffer (activity-feed team)
  "Create and return a new activity feed buffer instance from PAYLOAD.
ACTIVITY-FEED is the activity-feed argument.
TEAM is the team argument."
  (slack-team-ensure-registered team)
  (let ((existing (slack-buffer-find 'slack-activity-feed-buffer team)))
    (if (and existing
             (buffer-live-p (oref existing buf)))
        (progn
          (slack-activity-feed--cancel-render-timer existing)
          (oset existing activity-feed activity-feed)
          (oset existing cached-team team)
          (with-current-buffer (oref existing buf)
            (slack-activity-feed--prepare-buffer))
          (slack-activity-feed--replace-live-contents
           existing (oref activity-feed activities))
          existing)
      (make-instance 'slack-activity-feed-buffer
                     :team-id (oref team id)
                     :room-id "__activity-feed__"
                     :cached-team team
                     :activity-feed activity-feed))))

(defclass activity-message ()
  ((ts :initarg :ts :type string)
   (channel :initarg :channel :type string)
   (is-broadcast :initarg :is-broadcast :type boolean)
   (thread-ts :initarg :thread-ts :type (or null string))
   (author-id :initarg :author-id :type (or null string))
   (source-message :initarg :source-message :initform nil
                   :type (or null slack-message))
   (source-message-unavailable :initarg :source-message-unavailable
                               :initform nil
                               :type boolean)))

(cl-defmethod slack-activity-message-to-string ((this activity-message) team &optional activity-type)
  "Format THIS activity-message of TEAM as a string for presentation.
ACTIVITY-TYPE is the activity type string (e.g. \"thread_reply\")."
  (with-slots (channel ts is-broadcast thread-ts author-id source-message
                       source-message-unavailable) this
    (condition-case err ;; this is to find out more easily messages that we fail to handle
        (let* ((room (slack-room-find channel team))
               (room-name (or (condition-case err
                                  (slack-room-name room team)
                                (error
                                 (message "slack-activity: room name lookup failed: %S" err)
                                 nil))
                              "name not available - try to update channel list"))
               (location (format "%s%s"
                                 (if (slack-channel-p room) "#" "@")
                                 room-name))
               (type-prefix (pcase activity-type
                              ((or "thread_reply" "thread_v2") "Thread in ")
                              ((or "at_user" "at_user_group" "at_channel" "at_everyone")
                               "Mentioned in ")
                              ("internal_channel_invite" "Invited to ")
                              ((or "external_channel_invite" "shared_workspace_invite")
                               "Invited to ")
                              ("external_dm_invite" "DM invite from ")
                              ("message_reaction" "Reacted in ")
                              ("keyword" "Keyword match in ")
                              ("generic_system_alert" "Alert in ")
                              (_ "")))
               (context-header (propertize (concat type-prefix location)
                                           'face 'slack-search-result-message-header-face))
               (fetched-msg
                (or source-message
                    (slack-activity-feed--cached-message ts room))))
          (propertize (concat context-header "\n"
                              (if fetched-msg
                                  (slack-message-to-string fetched-msg team)
                                (if source-message-unavailable
                                    "Message unavailable."
                                  "Loading message...")))
                      'ts ts
                      'team-id (oref team id)
                      'room-id (oref room id)
                      'thread-ts thread-ts))
      (error
       (format "Error loading activity. Please report this message at https://github.com/emacs-slack/emacs-slack/issues:\n%s"
               (list this err))))))

(defclass activity-reaction ()
  ((user :initarg :user :type string)
   (name :initarg :name :type string)))

(cl-defmethod slack-activity-reaction-to-string ((this activity-reaction) team)
  "Format THIS activity reaction for TEAM as a display string.
Eagerly resolves the emoji shortcode to Unicode when available."
  (with-slots (user name) this
    (format "  %s reacted with %s"
            (or (slack-user-name user team) user)
            (slack-emoji-resolve name))))

(defclass activity-item ()
  ((type :initarg :type :type string)
   (message :initarg :message :type activity-message)
   (reaction :initarg :reaction :type (or null activity-reaction))))

(cl-defmethod slack-activity-item-to-string ((this activity-item) team)
  "Convert THIS activity for TEAM into a string."
  (with-slots (type message reaction) this
    (concat
     (slack-activity-message-to-string message team type)
     (when reaction (concat "\n" (slack-activity-reaction-to-string reaction team))))))

(defclass slack-activity ()
  ((is-unread :initarg :is-unread :type boolean)
   (feed-ts :initarg :feed-ts :type string)
   (feed-key :initarg :feed-key :initform nil :type (or null string))
   (team-id :initarg :team-id :initform nil :type (or null string)
            :documentation "Workspace of this entry, when known.
The all-workspaces feed sets it; per-workspace feeds leave it nil
and use their buffer's team.")
   (item :initarg :item :type activity-item)))

(defun slack-activity-feed--activity-team (buffer activity)
  "Return the Slack team of ACTIVITY shown in feed BUFFER."
  (or (when-let* ((id (oref activity team-id)))
        (slack-team-find id))
      (slack-buffer-team buffer)))

(defun slack-activity-feed--activity-message-string (activity team)
  "Return ACTIVITY's message body string for TEAM."
  (let* ((item (oref activity item))
         (msg (oref item message))
         (reaction (oref item reaction)))
    (with-slots (channel ts source-message source-message-unavailable) msg
      (let* ((room (slack-room-find channel team))
             (fetched-msg
              (or source-message
                  (slack-activity-feed--cached-message ts room))))
        (concat (if fetched-msg
                    (slack-message-to-string fetched-msg team)
                  (if source-message-unavailable
                      "Message unavailable."
                    "Loading message..."))
                (when reaction
                  (concat "\n" (slack-activity-reaction-to-string
                                reaction team))))))))

(cl-defmethod slack-activity-to-string ((this slack-activity) team)
  "Render activity THIS on TEAM as a single-line string with an unread marker."
  (with-slots (is-unread item) this
    (format "%s %s" (if is-unread "*" " ") (slack-activity-item-to-string item team))))

(cl-defmethod slack-buffer--replace ((this slack-activity-feed-buffer) ts)
  "Replace the message with TS in THIS buffer.
Resolves the room from text properties at the TS position,
falling back to nearby positions if needed."
  (slack-if-let* ((buf (slack-buffer-buffer this)))
    (with-current-buffer buf
      (let ((pos (text-property-any (point-min) (point-max) 'ts ts)))
        (when pos
          (slack-if-let* ((team (or (slack-activity-feed--team-at pos)
                                    (slack-buffer-team this)))
                          (room-id (slack-activity-feed--room-id-at pos))
                          (room (slack-room-find room-id team))
                          (message (slack-room-find-message room ts)))
              (slack-buffer-replace this message)))))))

(cl-defmethod slack-buffer-replace ((this slack-activity-feed-buffer) message)
  "Replace the rendered activity row body for MESSAGE in THIS buffer."
  (let* ((ts (slack-ts message))
         (channel (and (slot-boundp message 'channel)
                       (oref message channel)))
         (activity
          (cl-loop for activity in (oref (oref this activity-feed) activities)
                   for msg = (oref (oref activity item) message)
                   when (and (equal (oref msg ts) ts)
                             (or (null channel)
                                 (equal (oref msg channel) channel)))
                   return activity)))
    (when activity
      (let ((activity-message (oref (oref activity item) message)))
        (oset activity-message source-message message)
        (oset activity-message source-message-unavailable nil)
        (slack-activity-feed--replace-activity this activity)))))

(defun slack-activity-feed--replace-activity (feed-buffer activity)
  "Replace ACTIVITY's rendered row in FEED-BUFFER."
  (let* ((team (slack-activity-feed--activity-team feed-buffer activity))
         (item (oref activity item))
         (activity-message (oref item message))
         (ts (oref activity-message ts))
         (room (slack-room-find (oref activity-message channel) team))
         (room-id (when room (oref room id)))
         (rendered
          (slack-buffer--render-native-emoji-string
           (slack-activity-feed--activity-message-string activity team))))
    (with-current-buffer (slack-buffer-buffer feed-buffer)
      (let ((inhibit-read-only t))
        (lui-replace
         (slack-buffer--apply-message-keymap rendered)
         (lambda ()
           (equal (get-text-property (point) 'ts) ts)))
        (let ((beg (text-property-any (point-min) (point-max) 'ts ts)))
          (when beg
            (let ((end (or (next-single-property-change beg 'ts)
                           (point-max))))
              (add-text-properties
               beg end
               (list 'ts ts
                     'team-id (oref team id)
                     'room-id (or room-id (oref activity-message channel))
                     'thread-ts (oref activity-message thread-ts)
                     'activity-type (oref item type)
                     'activity-feed-ts (oref activity feed-ts)
                     'activity-feed-key (oref activity feed-key))))))))))

(cl-defmethod slack-message-replace-buffer :after ((this slack-message) team)
  "Also update the activity feed buffer when a message changes.
Resolves the room from the message's channel slot rather than
relying on buffer text properties."
  (slack-if-let* ((channel (oref this channel))
                  (room (slack-room-find channel team))
                  (message (slack-room-find-message room (slack-ts this))))
      (dolist (af-buffer (slack-activity-feed--team-buffers team))
        (when-let* ((buf (and (slot-boundp af-buffer 'buf) (oref af-buffer buf)))
                   ((buffer-live-p buf)))
          (with-current-buffer buf
            (slack-buffer-replace af-buffer message))))))

(defun slack-activity-feed--replace-buffer-messages (buffer messages)
  "Update BUFFER's live Activity Feed rows for fetched MESSAGES."
  (when (buffer-live-p (oref buffer buf))
    (with-current-buffer (oref buffer buf)
      (dolist (message messages)
        (slack-buffer-replace buffer message)))))

(defun slack-activity-feed--replace-prefetched-messages (team messages)
  "Update TEAM's visible Activity Feed rows for fetched MESSAGES."
  (when-let ((buffer (slack-buffer-find 'slack-activity-feed-buffer team)))
    (slack-activity-feed--replace-buffer-messages buffer messages)))

(defun slack-activity-feed--mark-message-unavailable (activity)
  "Mark ACTIVITY's durable source message as unavailable."
  (let ((activity-message (oref (oref activity item) message)))
    (oset activity-message source-message-unavailable t)))

(defun slack-activity-feed--replace-buffer-unavailable (buffer activity)
  "Replace unavailable ACTIVITY's row in live BUFFER."
  (when (buffer-live-p (oref buffer buf))
    (with-current-buffer (oref buffer buf)
      (slack-activity-feed--replace-activity buffer activity))))

(defun slack-activity-feed--replace-unavailable-message (team activity)
  "Mark ACTIVITY's source message unavailable in TEAM's visible feed."
  (slack-activity-feed--mark-message-unavailable activity)
  (when-let ((buffer (slack-buffer-find 'slack-activity-feed-buffer team)))
    (slack-activity-feed--replace-buffer-unavailable buffer activity)))

(defun slack-activity-feed--find-activity (feed-buffer feed-ts)
  "Return FEED-BUFFER's activity with FEED-TS, or nil."
  (when (and feed-buffer
             feed-ts
             (slot-boundp feed-buffer 'activity-feed))
    (cl-loop for activity in (oref (oref feed-buffer activity-feed) activities)
             when (equal (oref activity feed-ts) feed-ts)
             return activity)))

(defun slack-activity-feed--decrement-unread-summary ()
  "Decrement the local Activity unread summary after one item is read."
  (when (and (boundp 'slack-unread-count)
             (numberp slack-unread-count)
             (< 0 slack-unread-count))
    (setq slack-unread-count (1- slack-unread-count)))
  (when (and (boundp 'slack-has-unreads)
             (numberp slack-unread-count)
             (= 0 slack-unread-count))
    (setq slack-has-unreads nil))
  (force-mode-line-update))

(defun slack-activity-feed--cache-mark-read (team feed-ts)
  "Mark FEED-TS read in TEAM's Activity Feed cache.
Return non-nil when at least one cached snapshot changed.  Normal
snapshots keep the activity and clear its unread state; unread-only
snapshots remove the activity so reopening that view does not show a
read item."
  (let ((changed nil))
    (when (and team feed-ts)
      (dolist (key (slack-activity-feed--cache-keys-for-team team))
        (let* ((snapshot
                (slack-page-state-value (slack-team-page-state team key)))
               (activities (plist-get snapshot :activities)))
          (if (slack-activity-feed--mode-unread-only-p (cadr key))
              (let ((new-activities
                     (cl-remove-if
                      (lambda (activity)
                        (equal (oref activity feed-ts) feed-ts))
                      activities)))
                (unless (= (length activities) (length new-activities))
                  (when (slack-activity-feed--store-snapshot
                         team (cadr key) new-activities
                         (plist-get snapshot :pagination))
                    (setq changed t))))
            (dolist (activity activities)
              (when (and (equal (oref activity feed-ts) feed-ts)
                         (oref activity is-unread))
                (oset activity is-unread nil)
                (setq changed t)))))))
    changed))

(cl-defgeneric slack-activity-feed--row-label (buffer team)
  "Return the text that prefixes TEAM's entry headers in feed BUFFER.")

(cl-defmethod slack-activity-feed--row-label
  ((_buffer slack-activity-feed-buffer) _team)
  "Return no prefix: a single-workspace feed names its team in the buffer name."
  "")

(cl-defmethod slack-buffer-insert ((this slack-activity-feed-buffer) activity &rest _args)
  "Insert a rendered representation of THIS buffer into the current buffer.
ACTIVITY is the activity argument."
  (let* ((team (slack-activity-feed--activity-team this activity))
         (time (slack-ts-to-time (oref activity feed-ts)))
         (is-unread (oref activity is-unread))
         (item (oref activity item))
         (type (oref item type))
         (msg (oref item message)))
    (with-slots (channel ts thread-ts source-message) msg
        (condition-case err
            (let* ((room (slack-room-find channel team))
                   (room-id (when room (oref room id)))
                   (room-name (if room
                                  (or (condition-case err
                                          (slack-room-name room team)
                                        (error
                                         (message "slack-activity: room name lookup failed: %S" err)
                                         nil))
                                      "name not available")
                                channel))
                   (location (format "%s%s"
                                     (if (and room (slack-channel-p room)) "#" "@")
                                     room-name))
                   (type-prefix (pcase type
                                  ((or "thread_reply" "thread_v2") "Thread in ")
                                  ((or "at_user" "at_user_group" "at_channel" "at_everyone")
                                   "Mentioned in ")
                                  ("internal_channel_invite" "Invited to ")
                                  ((or "external_channel_invite" "shared_workspace_invite")
                                   "Invited to ")
                                  ("external_dm_invite" "DM invite from ")
                                  ("message_reaction" "Reacted in ")
                                  ("keyword" "Keyword match in ")
                                  ("generic_system_alert" "Alert in ")
                                  (_ "")))
                   (context-header
                    (concat (propertize (if is-unread "\u25cf " "  ")
                                        'face (when is-unread
                                                'slack-activity-unread-face))
                            (propertize (concat
                                         (slack-activity-feed--row-label this team)
                                         type-prefix location)
                                        'face 'slack-search-result-message-header-face
                                        'room-id (or room-id channel)
                                        'team-id (oref team id)
                                        'keymap slack-channel-button-keymap)))
                   (message-str
                    (slack-activity-feed--activity-message-string
                     activity team)))
              ;; Context header: no timestamp, no fill
              (let ((lui-time-stamp-position nil))
                (lui-insert context-header t))
              ;; Message: with timestamp, consistent with channel buffers
              (let ((lui-time-stamp-time time)
                    (lui-time-stamp-format "[%Y-%m-%d %H:%M] "))
                (lui-insert-with-text-properties
                 (slack-buffer--apply-message-keymap
                  (slack-buffer--render-native-emoji-string message-str))
                 'ts ts
                 'team-id (oref team id)
                 'room-id (or room-id channel)
                 'thread-ts thread-ts
                 'activity-type type
                 'activity-feed-ts (oref activity feed-ts)
                 'activity-feed-key (oref activity feed-key)))
              ;; Blank separator
              (let ((lui-time-stamp-position nil))
                (lui-insert "" t)))
          (error
           (let ((lui-time-stamp-position nil))
             (lui-insert (format "Error loading activity: %s"
                                 (error-message-string err))
                         t)))))))

(cl-defmethod slack-buffer-has-next-page-p ((this slack-activity-feed-buffer))
  "Tell if there is another page of results for THIS SLACK-ACTIVITY-FEED-BUFFER."
  (let* ((team (slack-buffer-team this))
         (key (or (oref this page-key)
                  (slack-activity-feed--page-key)))
         (state (slack-team-page-state team key))
         (continuation (slack-page-state-continuation state)))
    (and (slack-page-state-has-more state)
         continuation
         (not (string-empty-p continuation)))))

(cl-defmethod slack-buffer-insert-history ((this slack-activity-feed-buffer))
  "Insert historical messages into the buffer for THIS buffer."
  (with-slots (activity-feed) this
    (let* ((cur-point (point))
           (activities (-drop (oref activity-feed last) (oref activity-feed activities))))
      (cl-loop for m in activities
               do (slack-buffer-insert this m))
      (goto-char cur-point))
    ))

(cl-defmethod slack-buffer-request-history
    ((this slack-activity-feed-buffer) after-success &optional on-error)
  "Request older history for THIS buffer from the Slack API.
AFTER-SUCCESS receives non-nil only when the requested mode remains visible.
ON-ERROR is the failure callback."
  (with-slots (activity-feed) this
    (let* ((source-feed activity-feed)
           (team (slack-buffer-team this))
           (key (or (oref this page-key)
                    (slack-activity-feed--page-key)))
           (mode (cadr key))
           (state (slack-team-page-state team key))
           (snapshot (slack-page-state-value state))
           (old-activities
            (copy-sequence (plist-get snapshot :activities)))
           (generation (slack-page-state-generation state))
           (cursor (slack-page-state-continuation state))
           (slack-activity-feed-mode-show-only-unread mode))
      (slack-activity-feed-request
       team
       (lambda (data)
         (let ((normalized
                (slack-request-normalize-response
                 (lambda ()
                   (let* ((new-activities
                           (slack-activity-feed--filter-mode-activities
                            (mapcar #'slack-activity-feed--parse-item
                                    (plist-get data :items))))
                          (all-activities
                           (append old-activities new-activities))
                          (pagination
                           (plist-get (plist-get data :response_metadata)
                                      :next_cursor))
                          (new-activity-feed
                           (make-instance
                            'slack-activity-feed
                            :activities all-activities
                            :pagination pagination
                            :last (length old-activities)))
                          (stored
                           (slack-activity-feed--store-snapshot
                            team mode all-activities pagination generation)))
                     (list new-activities all-activities
                           new-activity-feed stored)))
                 on-error)))
           (when normalized
             (pcase-let ((`(,new-activities ,all-activities
                             ,new-activity-feed ,stored)
                          (cdr normalized)))
               (if stored
                   (let* ((current-page-p
                           (and (buffer-live-p (oref this buf))
                                (equal key (oref this page-key))
                                (eq source-feed (oref this activity-feed))))
                          (visible-matches-state-p
                           (and current-page-p
                                (not (oref this render-timer))
                                (equal (oref source-feed activities)
                                       old-activities))))
                     (when current-page-p
                       (oset this activity-feed new-activity-feed)
                       (unless visible-matches-state-p
                         (slack-activity-feed--replace-live-contents
                          this all-activities)))
                     (slack-activity-feed--prefetch-rooms
                      new-activities team
                      (lambda ()
                        (slack-activity-feed--prefetch-messages
                         new-activities team #'ignore)))
                     (funcall after-success visible-matches-state-p))
                 (funcall after-success nil))))))
       cursor on-error))))

(cl-defmethod slack-buffer-init-buffer ((this slack-activity-feed-buffer))
  "Initialize and return the display buffer for THIS buffer."
  (let ((buffer (cl-call-next-method)))
    (with-current-buffer buffer
      (slack-activity-feed-buffer-mode)
      (slack-buffer-set-current-buffer this)
      (with-slots (activity-feed) this
        (slack-activity-feed--render-activities
         this
         (oref activity-feed activities))))
    buffer))

(cl-defmethod slack-buffer-delete-load-more-string ((_this slack-activity-feed-buffer))
  "Remove the \"load more\" marker from the buffer for the activity feed
buffer.")

(cl-defmethod slack-buffer-prepare-marker-for-history ((_this slack-activity-feed-buffer))
  "Position point so history can be inserted in the activity feed buffer.")

(cl-defmethod slack-buffer-load-more ((this slack-activity-feed-buffer))
  "Load and append the next page of activity feed results.
THIS is the slack-activity-feed-buffer instance."
  (let* ((team (slack-buffer-team this))
         (key (or (oref this page-key)
                  (slack-activity-feed--page-key)))
         (state (slack-team-page-state team key)))
    (when (and (slack-buffer-has-next-page-p this)
               (not slack-buffer--loading-more-p)
               (not (slack-page-state-in-flight-p state)))
      (setq slack-buffer--loading-more-p t)
      (cl-labels
          ((after-success
            (current-page-p)
            (when (buffer-live-p (oref this buf))
              (with-current-buffer (oref this buf)
                (unwind-protect
                    (when current-page-p
                      (slack-buffer-insert--history this))
                  (setq slack-buffer--loading-more-p nil)))))
           (on-error
            (&rest _)
            (when (buffer-live-p (oref this buf))
              (with-current-buffer (oref this buf)
                (setq slack-buffer--loading-more-p nil)))))
        (condition-case request-error
            (slack-buffer-request-history this #'after-success #'on-error)
          (error
           (on-error request-error)
           (signal (car request-error) (cdr request-error))))))))

(cl-defmethod slack-buffer-insert--history ((this slack-activity-feed-buffer))
  "Insert loaded history items into the buffer for THIS buffer."
  (slack-buffer-insert-history this)
  (unless (slack-buffer-has-next-page-p this)
    (let ((lui-time-stamp-position nil))
      (lui-insert "(no more messages)\n" t))))

(cl-defmethod slack-buffer-display ((this slack-activity-feed-buffer))
  "Display THIS unless its buffer is already visible."
  (unless (get-buffer-window (slack-buffer-buffer this) t)
    (cl-call-next-method)))

(defun slack-activity-feed--display-activities (activities team pagination)
  "Prefetch and display ACTIVITIES for TEAM with PAGINATION."
  (let ((activity-feed
         (make-instance 'slack-activity-feed
                        :activities activities
                        :pagination pagination)))
    (let ((buffer (slack-create-activity-feed-buffer activity-feed team)))
      (slack-buffer-display buffer)
      (message "Activity feed ready; fetching room metadata..."))
    (slack-activity-feed--prefetch-rooms
     activities team
     (lambda ()
       (message "Activity feed room metadata fetched; fetching message content...")
       (slack-activity-feed--prefetch-messages
        activities team
       (lambda ()
          (message "Activity feed message content fetched."))
        (lambda (_room messages)
          (slack-activity-feed--replace-prefetched-messages
           team messages))
        (lambda (activity)
          (slack-activity-feed--replace-unavailable-message
           team activity)))))))

(defun slack-activity-feed--show-data (data team)
  "Render Activity feed DATA for TEAM."
  (let ((activities (slack-activity-feed--filter-mode-activities
                     (mapcar #'slack-activity-feed--parse-item
                             (plist-get data :items))))
        (pagination (plist-get (plist-get data :response_metadata)
                               :next_cursor)))
    (slack-activity-feed--display-activities activities team pagination)
    (slack-activity-feed--fetch-mode-watched-activities
     team slack-activity-feed-mode-show-only-unread
     (lambda (extra-activities)
       (let ((snapshot
              (slack-activity-feed--cache-put
               team
               (slack-activity-feed--filter-mode-activities
                (slack-activity-feed--merge-activities
                 activities extra-activities))
               pagination)))
         (when (and (slack-activity-feed--visible-p team)
                    (slack-activity-feed--snapshot-changed-p nil snapshot))
           (message
            "Activity feed has newer cached results; press g to refresh.")))))))

(defun slack-activity-feed--display-snapshot (snapshot team)
  "Display cached Activity Feed SNAPSHOT for TEAM."
  (slack-activity-feed--display-activities
   (plist-get snapshot :activities)
   team
   (plist-get snapshot :pagination)))

(defun slack-activity-feed--active-page-p (buffer state generation)
  "Return non-nil when BUFFER presents STATE at GENERATION."
  (and (slack-activity-feed--current-generation-p state generation)
       (buffer-live-p (oref buffer buf))
       (eq state
           (car-safe
            (buffer-local-value
             'slack-buffer-page-presentation-token (oref buffer buf))))))

(defun slack-activity-feed--current-generation-p (state generation)
  "Return non-nil when STATE is hydrating its committed GENERATION."
  (and (= generation (slack-page-state-generation state))
       (= generation (slack-page-state-committed-generation state))
       (slack-page-state-in-flight-p state)))

(defun slack-activity-feed--hydrate-page
    (buffer team state generation mode snapshot &optional after-hydration)
  "Hydrate BUFFER's SNAPSHOT for TEAM and STATE GENERATION in MODE.
Call AFTER-HYDRATION before finishing the current generation."
  (let ((barrier
         (slack-async-barrier-create
          3
          (lambda ()
            (unwind-protect
                (when (functionp after-hydration)
                  (condition-case hydration-error
                      (funcall after-hydration)
                    (error
                     (message
                      "slack-activity-feed: final hydration error: %S"
                      hydration-error))))
              (slack-page-state-ready state generation))))))
    (cl-labels
        ((render-current ()
           (when (slack-activity-feed--active-page-p
                  buffer state generation)
             (with-current-buffer (oref buffer buf)
               (slack-activity-feed-render-page-state buffer state))))
         (hydrate-messages (activities)
           (if (not (slack-activity-feed--current-generation-p
                     state generation))
               (slack-async-barrier-done barrier)
             (condition-case hydration-error
                 (slack-activity-feed--prefetch-messages
                  activities team
                  (lambda () (slack-async-barrier-done barrier))
                  (lambda (_room messages)
                    (condition-case hydration-error
                        (when (slack-activity-feed--active-page-p
                               buffer state generation)
                          (slack-activity-feed--replace-buffer-messages
                           buffer messages))
                      (error
                       (message
                        "slack-activity-feed: message row hydration error: %S"
                        hydration-error))))
                  (lambda (activity)
                    (condition-case hydration-error
                        (when (slack-activity-feed--current-generation-p
                               state generation)
                          (slack-activity-feed--mark-message-unavailable
                           activity)
                          (when (slack-activity-feed--active-page-p
                                 buffer state generation)
                            (slack-activity-feed--replace-buffer-unavailable
                             buffer activity)))
                      (error
                       (message
                        "slack-activity-feed: unavailable row hydration error: %S"
                        hydration-error)))))
               (error
                (message "slack-activity-feed: message hydration error: %S"
                         hydration-error)
                (slack-async-barrier-done barrier)))))
         (hydrate-rooms (activities)
           (if (not (slack-activity-feed--current-generation-p
                     state generation))
               (progn
                 (slack-async-barrier-done barrier)
                 (slack-async-barrier-done barrier))
             (condition-case hydration-error
                 (slack-activity-feed--prefetch-rooms
                  activities team
                  (lambda ()
                    (slack-async-barrier-done barrier)
                    (hydrate-messages activities)))
               (error
                (message "slack-activity-feed: room hydration error: %S"
                         hydration-error)
                (slack-async-barrier-done barrier)
                (hydrate-messages activities)))))
         (merge-watched (extra-activities)
           (when (slack-activity-feed--current-generation-p state generation)
             (condition-case hydration-error
                 (progn
                   (let ((slack-activity-feed-mode-show-only-unread mode))
                     (setf (plist-get snapshot :activities)
                           (slack-activity-feed--filter-mode-activities
                            (slack-activity-feed--merge-activities
                             (plist-get snapshot :activities)
                             extra-activities))))
                   (render-current))
               (error
                (message "slack-activity-feed: watched hydration error: %S"
                         hydration-error))))
           (slack-async-barrier-done barrier)
           (if (slack-activity-feed--current-generation-p state generation)
               (hydrate-rooms (plist-get snapshot :activities))
             (slack-async-barrier-finish barrier))))
      (condition-case hydration-error
          (slack-activity-feed--fetch-mode-watched-activities
           team mode #'merge-watched)
        (error
         (message "slack-activity-feed: watched hydration error: %S"
                  hydration-error)
         (merge-watched nil))))))

(defun slack-activity-feed--page-loader (buffer team state mode)
  "Return the Activity Feed page loader for BUFFER, TEAM, STATE, and MODE."
  (lambda (generation success failure)
    (let ((slack-activity-feed-mode-show-only-unread mode)
          (event-token (slack-activity-feed--event-journal-register team)))
      (cl-labels
          ((release-events ()
             (when event-token
               (slack-activity-feed--event-journal-release team event-token)
               (setq event-token nil)))
           (fail (&rest errors)
             (release-events)
             (apply failure errors))
           (finish-hydration (snapshot)
             (unwind-protect
                 (when (slack-activity-feed--current-generation-p
                        state generation)
                   (let ((slack-activity-feed-mode-show-only-unread mode))
                     (setf (plist-get snapshot :activities)
                           (slack-activity-feed--filter-mode-activities
                            (slack-activity-feed--apply-event-activities
                             (plist-get snapshot :activities)
                             (slack-activity-feed--event-journal-events-since
                              team event-token))))))
               (release-events)))
           (on-data (data)
             (let ((normalized
                    (slack-request-normalize-response
                     (lambda ()
                       (let* ((activities
                               (slack-activity-feed--filter-mode-activities
                                (slack-activity-feed--apply-event-activities
                                 (mapcar #'slack-activity-feed--parse-item
                                         (plist-get data :items))
                                 (slack-activity-feed--event-journal-events-since
                                  team event-token))))
                              (pagination
                               (plist-get
                                (plist-get data :response_metadata)
                                :next_cursor))
                              (snapshot
                               (list :activities activities
                                     :pagination pagination
                                     :updated-at (current-time))))
                         (list snapshot pagination
                               (and pagination
                                    (not (string-empty-p pagination))))))
                     #'fail)))
               (when normalized
                 (pcase-let ((`(,snapshot ,pagination ,has-more)
                              (cdr normalized)))
                   (if (funcall success snapshot pagination has-more t)
                       (slack-activity-feed--hydrate-page
                        buffer team state generation mode snapshot
                        (lambda () (finish-hydration snapshot)))
                     (release-events)))))))
        (condition-case request-error
            (slack-activity-feed-request team #'on-data nil #'fail)
          (error
           (release-events)
           (signal (car request-error) (cdr request-error))))))))

(defun slack-activity-feed--present (team &optional refresh)
  "Present TEAM's Activity Feed, using REFRESH for an existing snapshot."
  (slack-team-ensure-registered team)
  (let* ((mode slack-activity-feed-mode-show-only-unread)
         (key (slack-activity-feed--page-key mode))
         (state (slack-team-page-state team key))
         (snapshot (slack-page-state-value state))
         (activity-feed
          (make-instance 'slack-activity-feed
                         :view (slack-activity-feed--mode-view mode)
                         :activities (plist-get snapshot :activities)
                         :pagination (plist-get snapshot :pagination)
                         :last nil))
         (buffer (slack-create-activity-feed-buffer activity-feed team)))
    (oset buffer page-key key)
    (slack-buffer-present-page
     buffer state
     (slack-activity-feed--page-loader buffer team state mode)
     #'slack-activity-feed-render-page-state refresh)
    buffer))

(defun slack-activity-feed--read-view ()
  "Prompt for an activity feed view, returning the chosen symbol."
  (let* ((names (mapcar #'car slack-activity-feed-views))
         (default (cond ((slack-activity-feed--mode-view))
                        (slack-activity-feed-mode-show-only-unread 'unreads)
                        (t slack-activity-feed-default-view)))
         (choice (funcall slack-completing-read-function
                          "Activity feed view: " names nil t nil nil
                          (symbol-name default))))
    (intern choice)))

;;;###autoload
(defun slack-activity-feed-show (&optional view)
  "Show Slack activity feed.
VIEW is a name from `slack-activity-feed-views'; interactively, a prefix
argument prompts for one.  Without VIEW, show the feed as it was last
shown: all activity, only unread, or the view last chosen."
  (interactive (list (and current-prefix-arg
                          (slack-activity-feed--read-view))))
  (when view
    (setq slack-activity-feed-mode-show-only-unread view))
  (slack-activity-feed--present
   (slack-activity-feed--selected-team) t))

(defun slack-activity-feed-switch-view (&optional view)
  "Re-fetch the activity feed for VIEW.
Interactively, prompt for a view.  Convenient to filter between views
(e.g. `unreads', `vip', `threads', `mentions-unreads') without leaving
the activity feed.  `slack-activity-feed-toggle-unread' returns to all
activity or only unread."
  (interactive (list (slack-activity-feed--read-view)))
  (when view
    (setq slack-activity-feed-mode-show-only-unread view))
  (slack-activity-feed-refresh))

(defun slack-activity-feed-refresh ()
  "Refresh and redisplay the Slack activity feed explicitly.
In a feed buffer, reload that feed; elsewhere, show the selected
workspace's feed."
  (interactive)
  (if (and (boundp 'slack-current-buffer)
           slack-current-buffer
           (object-of-class-p slack-current-buffer
                              'slack-activity-feed-buffer))
      (slack-activity-feed--reload slack-current-buffer)
    (slack-activity-feed--present
     (slack-activity-feed--selected-team) t)))

(cl-defgeneric slack-activity-feed--reload (buffer)
  "Reload Activity Feed BUFFER from Slack.")

(cl-defmethod slack-activity-feed--reload ((buffer slack-activity-feed-buffer))
  "Reload the single-workspace Activity Feed BUFFER."
  (slack-activity-feed--present (slack-buffer-team buffer) t))

(cl-defmethod slack-feed--open ((buf slack-activity-feed-buffer) ts)
  "Open the activity feed entry at TS in BUF."
  (if-let* ((activity (slack-activity-feed--activity-from-ts buf ts))
            (room-id (get-text-property (point) 'room-id))
            (team (slack-activity-feed--activity-team buf activity))
            (room (slack-room-find room-id team)))
      (progn
        (slack-team-ensure-registered team)
        (slack-activity-feed--mark-read team)
        (slack-activity-feed--resolve-thread-ts
         (oref (oref activity item) message) room team
         (lambda (thread-ts)
           (slack-open-message team room (or thread-ts ts) thread-ts ts))))
    (error "Not possible to jump to message")))

(cl-defmethod slack-buffer-display-thread ((buf slack-activity-feed-buffer) ts)
  "Open the activity feed thread at TS in BUF."
  (if-let* ((activity (slack-activity-feed--activity-from-ts buf ts))
            (msg (oref (oref activity item) message))
            (team (slack-activity-feed--activity-team buf activity))
            (room (slack-room-find (oref msg channel) team)))
      (progn
        (slack-team-ensure-registered team)
        (slack-activity-feed--mark-read team)
        (slack-activity-feed--resolve-thread-ts
         msg room team
         (lambda (thread-ts)
           (let ((thread-ts (or thread-ts ts)))
             (slack-open-message team room thread-ts thread-ts ts)))))
    (error "Not possible to jump to thread")))

(defun slack-activity-feed--message-thread-ts (message)
  "Return the thread timestamp of MESSAGE, or nil when it is unthreaded."
  (or (and (slot-boundp message 'thread-ts)
           (oref message thread-ts))
      (and (slot-boundp message 'replies)
           (oref message replies)
           (slack-ts message))))

(defun slack-activity-feed--resolve-thread-ts (activity-message room team callback)
  "Call CALLBACK with the thread timestamp of ACTIVITY-MESSAGE, or nil.
ROOM and TEAM locate the message.  The Slack API omits `thread_ts'
from message_reaction, at_user and similar Activity payloads, even
for thread replies and parents.  Read it from the fetched or cached
message when available; otherwise ask conversations.replies, which
accepts any message timestamp and returns the message's thread_ts.
Signal a user error when the message cannot be fetched."
  (with-slots (ts thread-ts source-message) activity-message
    (let ((known (or source-message
                     (slack-activity-feed--cached-message ts room))))
      (cond
       (thread-ts (funcall callback thread-ts))
       (known
        (funcall callback (slack-activity-feed--message-thread-ts known)))
       (t
        (slack-conversations-replies
         room ts team
         :oldest ts
         :inclusive "true"
         :limit "1"
         :after-success
         (lambda (messages &rest _)
           (if-let ((found (slack-activity-feed--find-message ts messages)))
               (funcall callback
                        (slack-activity-feed--message-thread-ts found))
             (message "slack-activity-feed: message %s not found" ts)))
         :on-error
         (lambda (&rest _)
           (message "slack-activity-feed: could not fetch message %s" ts))))))))

(defun slack-activity-feed--mark-read (team)
  "Mark the feed item at point read in TEAM.
Params are read from the activity's text properties planted by
`slack-buffer-insert'.  Activity API rows use `activity.markRead';
watched-channel rows without Activity keys use
`conversations.mark'.  Only after Slack confirms success does the
local `slack-activity' object flip `is-unread' to nil and the
visual unread bullet on the header line get erased."
  (let* ((feed-key (get-text-property (point) 'activity-feed-key))
         (feed-ts (get-text-property (point) 'activity-feed-ts))
         (type (get-text-property (point) 'activity-type))
         (channel (slack-activity-feed--room-id-at (point)))
         (ts (or (get-text-property (point) 'ts)
                 (slack-get-ts)))
         (thread-ts (get-text-property (point) 'thread-ts))
         (feed-buffer slack-current-buffer)
         (source-buffer (current-buffer))
         (pos (point)))
    (cond
     (feed-key
      (let ((params (append (list (cons "feed_ts" feed-ts)
                                  (cons "type" type)
                                  (cons "channel" channel)
                                  (cons "key" feed-key))
                            (when thread-ts
                              (list (cons "thread_ts" thread-ts))))))
        (slack-request
         (slack-request-create
          slack-activity-feed-mark-read-url
          team
          :type "POST"
          :params params
          :success (cl-function
                    (lambda (&key data &allow-other-keys)
                      (slack-request-handle-error
                       (data "slack-activity-feed-mark-read")
                       (slack-activity-feed--on-marked-read
                        team feed-buffer source-buffer pos feed-ts))))))))
     ((and channel ts)
      (when-let ((room (slack-room-find channel team)))
        ;; Watched-channel rows include already-read messages; marking
        ;; an older row would move the server-side read cursor
        ;; backward and flag everything after it unread in all Slack
        ;; clients. Only the local entry state needs clearing then.
        (if (not (or (string= "0" (oref room last-read))
                     (string< (oref room last-read) ts)))
            (slack-activity-feed--on-marked-read
             team feed-buffer source-buffer pos feed-ts)
          (slack-conversations-mark
           room team ts
           (lambda ()
             (when (or (string= "0" (oref room last-read))
                       (string< (oref room last-read) ts))
               (oset room last-read ts))
             (slack-activity-feed--on-marked-read
              team feed-buffer source-buffer pos feed-ts)
             (slack-counts-update team)))))))))

(defun slack-activity-feed--on-marked-read
    (team feed-buffer source-buffer pos feed-ts)
  "Reflect TEAM's server-confirmed mark-read for FEED-TS in FEED-BUFFER.
SOURCE-BUFFER is the buffer the user invoked the mark from; POS
is the cursor position at invocation.  Flip the matching visible
and cached `slack-activity' read state and erase the header bullet
for that entry."
  (let ((changed nil))
    (when (and feed-buffer (slot-boundp feed-buffer 'activity-feed))
      (when-let ((activity (slack-activity-feed--find-activity
                            feed-buffer feed-ts)))
        (when (oref activity is-unread)
          (oset activity is-unread nil)
          (setq changed t))))
    (when feed-buffer
      (setq changed
            (or (slack-activity-feed--cache-mark-read team feed-ts)
                changed)))
    (when changed
      (slack-activity-feed--decrement-unread-summary)))
  (when (buffer-live-p source-buffer)
    (with-current-buffer source-buffer
      (save-excursion
        (goto-char pos)
        (slack-activity-feed--erase-unread-bullet)))))

(defun slack-activity-feed--erase-unread-bullet ()
  "Replace the unread bullet on the current activity item's header line.
The bullet sits on the context-header line immediately before the
message body.  When point is inside the body, locate that line from
the start of the body's `ts' region; the body itself may contain
blank lines, so the nearest blank line is not an item boundary."
  (let ((ts (get-text-property (point) 'ts))
        (inhibit-read-only t))
    (when ts
      (when (and (> (point) (point-min))
                 (equal ts (get-text-property (1- (point)) 'ts)))
        (goto-char (previous-single-property-change (point) 'ts)))
      (forward-line -1))
    (goto-char (line-beginning-position))
    (when (search-forward "\u25cf" (line-end-position) t)
      (replace-match " "))))

(define-key slack-activity-feed-buffer-mode-map (kbd "RET") 'slack-feed-open-at-point)
(define-key slack-activity-feed-buffer-mode-map (kbd "n") 'slack-feed-goto-next)
(define-key slack-activity-feed-buffer-mode-map (kbd "p") 'slack-feed-goto-prev)
(define-key slack-activity-feed-buffer-mode-map (kbd "u") 'slack-activity-feed-toggle-unread)
(define-key slack-activity-feed-buffer-mode-map (kbd "g") 'slack-activity-feed-refresh)
(define-key slack-activity-feed-buffer-mode-map (kbd "v") 'slack-activity-feed-switch-view)

(defun slack-activity-feed-refresh-unread-summary ()
  "Update `slack-has-unreads' and `slack-unread-count' from Activity feed.
Calls `activity.feed' in unread-only mode for each registered
team, counts the items, and sets the global indicator variables.
Works over HTTP and does not require an active WebSocket."
  (let ((total-count 0)
        (any-unreads nil)
        (pending (list 0)))
    (maphash
     (lambda (_token team)
       (when (slack-team-connectedp team)
         (cl-incf (car pending))
         (slack-activity-feed--fetch-unread-count
          team
          (lambda (count)
            (when (< 0 count)
              (setq any-unreads t)
              (cl-incf total-count count))
            (when (= 0 (cl-decf (car pending)))
              (setq slack-has-unreads any-unreads
                    slack-unread-count total-count)
              (force-mode-line-update))))))
     slack-teams-by-token)
    (when (= 0 (car pending))
      (setq slack-has-unreads nil
            slack-unread-count 0)
      (force-mode-line-update))))

(defun slack-activity-feed--unread-count (activities)
  "Return the number of unread entries in ACTIVITIES."
  (cl-loop for activity in activities
           count (oref activity is-unread)))

(defun slack-activity-feed--fetch-unread-count (team callback)
  "Fetch unread Activity item count for TEAM.
CALLBACK receives a single integer argument.  The cache key is
captured while the unread mode binding is in effect: the request is
async, so computing the key inside the callbacks would use the
  global mode and clobber the other mode's snapshot."
  (let* ((slack-activity-feed-mode-show-only-unread t)
         (key (slack-activity-feed--cache-key team))
         (state (slack-team-page-state
                 team (slack-activity-feed--page-key t)))
         (generation (slack-page-state-generation state))
         (expected-generations
          (mapcar
           (lambda (page-key)
             (cons page-key
                   (slack-page-state-generation
                    (slack-team-page-state team page-key))))
           (slack-activity-feed--cache-keys-for-team team))))
    (slack-activity-feed-request
     team
     (lambda (data)
       (let ((pagination (plist-get (plist-get data :response_metadata)
                                    :next_cursor)))
         (slack-activity-feed--with-watched-activities
          (mapcar #'slack-activity-feed--parse-item
                  (plist-get data :items))
          team
          (lambda (activities)
            (let ((unread-activities
                   (cl-remove-if-not
                    (lambda (activity)
                      (oref activity is-unread))
                    activities)))
              (when (slack-activity-feed--cache-put-key
                     key unread-activities pagination generation)
                (slack-activity-feed--cache-merge-activities
                 team unread-activities expected-generations))
              (funcall callback (length unread-activities)))))))
     nil
     ;; Treat a failed fetch as zero unreads so the pending counter
     ;; in the unread-summary refresh still reaches zero; otherwise
     ;; one failing team freezes the modeline summary forever.
     (lambda (&rest _args)
       (funcall callback 0)))))

;;; All-workspaces Activity Feed
;;
;; `slack-activity-feed-show-all' merges the Activity Feed of every
;; connected workspace into one buffer, newest first.  Each workspace
;; is paginated separately, so the merged list is only complete down
;; to the oldest point that every workspace with more pages has
;; reached; older loaded entries stay hidden until loading more pages
;; reveals them in order.

(defclass slack-activity-feed-all-buffer (slack-activity-feed-buffer)
  ((sources :initform nil
            :documentation "Alist of team ID to that workspace's page plist.
Each plist holds :activities (every loaded entry), :cursor (the
next-page cursor, or nil) and :reached (the oldest feed time the
loaded Activity pages cover, or nil when unknown).")
   (failed :initform nil
           :documentation "Names of workspaces whose Activity failed to load.")
   (mode :initform nil
         :documentation "Value of `slack-activity-feed-mode-show-only-unread' at load.")
   (generation :initform 0
               :documentation "Load counter; callbacks of older loads compare against it."))
  "Activity Feed buffer merging every connected workspace.")

(defconst slack-activity-feed-all-buffer-name
  "*slack: All Workspaces Activity Feed*"
  "Name of the all-workspaces Activity Feed buffer.")

(cl-defmethod slack-buffer-name
  ((_class (subclass slack-activity-feed-all-buffer)) &optional _team)
  "Return the all-workspaces Activity Feed buffer name."
  slack-activity-feed-all-buffer-name)

(cl-defmethod slack-buffer-name ((_this slack-activity-feed-all-buffer))
  "Return the all-workspaces Activity Feed buffer name."
  slack-activity-feed-all-buffer-name)

(cl-defmethod slack-buffer-team ((this slack-activity-feed-all-buffer))
  "Return the team of the entry at point in THIS buffer, or nil.
Commands shared with room buffers (reactions, links, actions) ask
the buffer for its team; here that is the workspace of the entry
they act on."
  (when-let* ((buf (and (slot-boundp this 'buf) (oref this buf)))
             ((buffer-live-p buf)))
    (with-current-buffer buf
      (slack-activity-feed--team-at (point)))))

(cl-defmethod slack-team-set-buffer ((this slack-activity-feed-all-buffer))
  "Register THIS as the all-workspaces Activity Feed buffer."
  (setq slack-activity-feed--all-buffer this))

(cl-defmethod slack-buffer-create-kill-hook ((this slack-activity-feed-all-buffer))
  "Return a `kill-buffer-hook' that unregisters THIS."
  (lambda ()
    (when (eq slack-activity-feed--all-buffer this)
      (setq slack-activity-feed--all-buffer nil))))

(cl-defmethod slack-activity-feed--row-label
  ((_buffer slack-activity-feed-all-buffer) team)
  "Return TEAM's name in brackets."
  (format "[%s] " (slack-team-name team)))

(cl-defmethod slack-activity-feed--reload ((buffer slack-activity-feed-all-buffer))
  "Reload every workspace in the all-workspaces feed BUFFER."
  (slack-activity-feed-all--load buffer))

(defun slack-activity-feed--feed-time (activity)
  "Return ACTIVITY's feed time as a number."
  (string-to-number (oref activity feed-ts)))

(defun slack-activity-feed-all--more-p (source)
  "Return non-nil when workspace page plist SOURCE has more pages."
  (let ((cursor (plist-get source :cursor)))
    (and cursor (not (string-empty-p cursor)))))

(defun slack-activity-feed-all--cutoff (sources)
  "Return the feed time down to which the merged SOURCES are complete.
A workspace with more pages may still hold entries newer than an
older entry already loaded from another workspace, so the merged
list is complete only down to the newest of the points those
workspaces have reached.  Return nil when none has more pages."
  (let ((reached (cl-loop for (_id . source) in sources
                          when (and (slack-activity-feed-all--more-p source)
                                    (plist-get source :reached))
                          collect (plist-get source :reached))))
    (when reached
      (apply #'max reached))))

(defun slack-activity-feed-all--visible-activities (sources)
  "Return the entries of SOURCES that can be shown, newest first."
  (let ((cutoff (slack-activity-feed-all--cutoff sources)))
    (cl-remove-if
     (lambda (activity)
       (and cutoff (< (slack-activity-feed--feed-time activity) cutoff)))
     (sort (cl-loop for (_id . source) in sources
                    append (copy-sequence (plist-get source :activities)))
           (lambda (a b)
             (> (slack-activity-feed--feed-time a)
                (slack-activity-feed--feed-time b)))))))

(defun slack-activity-feed-all--limiting-source (sources)
  "Return the entry of SOURCES whose next page limits the merged list.
That is the workspace with more pages that has reached the least far
back, or nil when no workspace has more pages."
  (let (best)
    (pcase-dolist (`(,id . ,source) sources)
      (when (and (slack-activity-feed-all--more-p source)
                 (or (null best)
                     (> (or (plist-get source :reached) most-positive-fixnum)
                        (or (plist-get (cdr best) :reached)
                            most-positive-fixnum))))
        (setq best (cons id source))))
    best))

(defun slack-activity-feed-all--teams ()
  "Return the connected Slack teams, sorted by name."
  (let ((teams (cl-remove-if-not #'slack-team-connectedp
                                 (hash-table-values slack-teams-by-token))))
    (mapc #'slack-team-ensure-registered teams)
    (sort teams (lambda (a b)
                  (string< (slack-team-name a) (slack-team-name b))))))

(defun slack-activity-feed-all--by-team (activities)
  "Return ACTIVITIES grouped into an alist of team to entries."
  (cl-loop for (id . group) in (seq-group-by
                                (lambda (activity) (oref activity team-id))
                                activities)
           for team = (and id (slack-team-find id))
           when team collect (cons team group)))

(defun slack-activity-feed-all--fetch-page (team mode cursor callback)
  "Fetch TEAM's Activity page at CURSOR for the all-workspaces feed.
MODE is the value of `slack-activity-feed-mode-show-only-unread' to
fetch with.  Call CALLBACK with a plist of :activities, :cursor and
:reached, or with nil when the request fails.  The first page (nil
CURSOR) also includes TEAM's watched-channel entries."
  (let ((team-id (oref team id))
        (slack-activity-feed-mode-show-only-unread mode))
    (cl-labels
        ((deliver (page-activities extra-activities next-cursor)
           (condition-case err
               (let ((activities
                      (let ((slack-activity-feed-mode-show-only-unread mode))
                        (slack-activity-feed--filter-mode-activities
                         (slack-activity-feed--merge-activities
                          page-activities extra-activities)))))
                 (dolist (activity activities)
                   (oset activity team-id team-id))
                 (funcall callback
                          (list :activities activities
                                :cursor next-cursor
                                :reached
                                (when page-activities
                                  (apply #'min
                                         (mapcar #'slack-activity-feed--feed-time
                                                 page-activities))))))
             (error
              (message "slack-activity-feed: %s page error: %S"
                       (slack-team-name team) err)
              (funcall callback nil))))
         (on-data (data)
           (let ((page-activities
                  (condition-case err
                      (mapcar #'slack-activity-feed--parse-item
                              (plist-get data :items))
                    (error
                     (message "slack-activity-feed: %s parse error: %S"
                              (slack-team-name team) err)
                     :failed)))
                 (next-cursor (plist-get (plist-get data :response_metadata)
                                         :next_cursor)))
             (cond
              ((eq page-activities :failed) (funcall callback nil))
              (cursor (deliver page-activities nil next-cursor))
              (t (slack-activity-feed--fetch-mode-watched-activities
                  team mode
                  (lambda (extra-activities)
                    (deliver page-activities extra-activities
                             next-cursor))))))))
      (slack-activity-feed-request
       team #'on-data cursor
       (lambda (&rest _) (funcall callback nil))))))

(defun slack-activity-feed-all--current-p (buffer generation)
  "Return non-nil when BUFFER is live and still on load GENERATION."
  (and (= generation (oref buffer generation))
       (buffer-live-p (oref buffer buf))))

(defun slack-activity-feed-all--set-status (buffer text)
  "Show TEXT as BUFFER's status line, or remove the line when TEXT is nil."
  (when (buffer-live-p (oref buffer buf))
    (with-current-buffer (oref buffer buf)
      (save-excursion
        (slack-buffer-remove-page-status buffer)
        (when text
          (let ((inhibit-read-only t))
            (goto-char (point-min))
            (insert (propertize (concat text "\n")
                                'slack-page-status 'status))))))))

(defun slack-activity-feed-all--status-text (buffer)
  "Return BUFFER's status line after a load, or nil."
  (when-let* ((failed (oref buffer failed)))
    (format "Could not load Activity from: %s"
            (string-join (reverse failed) ", "))))

(defun slack-activity-feed-all--prefetch-rooms (activities callback)
  "Prefetch the rooms of ACTIVITIES in their workspaces, then call CALLBACK."
  (let* ((groups (slack-activity-feed-all--by-team activities))
         (pending (length groups)))
    (if (null groups)
        (funcall callback)
      (pcase-dolist (`(,team . ,group) groups)
        (condition-case err
            (slack-activity-feed--prefetch-rooms
             group team
             (lambda ()
               (when (= 0 (cl-decf pending))
                 (funcall callback))))
          (error
           (message "slack-activity-feed: room prefetch error: %S" err)
           (when (= 0 (cl-decf pending))
             (funcall callback))))))))

(defun slack-activity-feed-all--hydrate (buffer generation activities)
  "Fetch the messages of ACTIVITIES into BUFFER while on GENERATION."
  (pcase-dolist (`(,team . ,group)
                 (slack-activity-feed-all--by-team activities))
    (condition-case err
        (slack-activity-feed--prefetch-messages
         group team #'ignore
         (lambda (_room messages)
           (when (slack-activity-feed-all--current-p buffer generation)
             (slack-activity-feed--replace-buffer-messages buffer messages)))
         (lambda (activity)
           (slack-activity-feed--mark-message-unavailable activity)
           (when (slack-activity-feed-all--current-p buffer generation)
             (slack-activity-feed--replace-buffer-unavailable
              buffer activity))))
      (error
       (message "slack-activity-feed: message hydration error: %S" err)))))

(defun slack-activity-feed-all--render (buffer)
  "Replace BUFFER's contents with its visible merged entries."
  (let ((activities (slack-activity-feed-all--visible-activities
                     (oref buffer sources))))
    (oset buffer activity-feed
          (make-instance 'slack-activity-feed :activities activities))
    (slack-activity-feed--replace-live-contents buffer activities)
    (slack-activity-feed-all--set-status
     buffer (slack-activity-feed-all--status-text buffer))
    activities))

(defun slack-activity-feed-all--load (buffer)
  "Load the first Activity page of every connected workspace into BUFFER."
  (let ((teams (slack-activity-feed-all--teams)))
    (unless teams
      (user-error "No connected Slack workspace"))
    (let* ((generation (1+ (oref buffer generation)))
           (mode slack-activity-feed-mode-show-only-unread)
           (pending (length teams))
           (pages nil))
      (oset buffer generation generation)
      (oset buffer mode mode)
      (oset buffer sources nil)
      (slack-activity-feed-all--set-status buffer "Loading Slack data…")
      (cl-labels
          ((finish ()
             (oset buffer sources
                   (cl-loop for team in teams
                            for page = (alist-get (oref team id) pages
                                                  nil nil #'equal)
                            when page collect (cons (oref team id) page)))
             (oset buffer failed
                   (cl-loop for team in teams
                            unless (assoc (oref team id) pages)
                            collect (slack-team-name team)))
             (slack-activity-feed-all--prefetch-rooms
              (slack-activity-feed-all--visible-activities
               (oref buffer sources))
              (lambda ()
                (when (slack-activity-feed-all--current-p buffer generation)
                  (slack-activity-feed-all--hydrate
                   buffer generation
                   (slack-activity-feed-all--render buffer)))))))
        (dolist (team teams)
          (let ((team-id (oref team id)))
            (slack-activity-feed-all--fetch-page
             team mode nil
             (lambda (page)
               (when (= generation (oref buffer generation))
                 (when page
                   (push (cons team-id page) pages))
                 (when (= 0 (cl-decf pending))
                   (finish)))))))))))

(cl-defmethod slack-buffer-has-next-page-p ((this slack-activity-feed-all-buffer))
  "Return non-nil when any workspace in THIS has more pages."
  (cl-some (lambda (entry) (slack-activity-feed-all--more-p (cdr entry)))
           (oref this sources)))

(defun slack-activity-feed-all--add-page (buffer team-id page)
  "Append PAGE to the loaded pages of TEAM-ID in BUFFER."
  (let* ((entry (assoc team-id (oref buffer sources)))
         (source (cdr entry)))
    (setcdr entry
            (list :activities (append (plist-get source :activities)
                                      (plist-get page :activities))
                  :cursor (plist-get page :cursor)
                  :reached (or (plist-get page :reached)
                               (plist-get source :reached))))))

(defun slack-activity-feed-all--reveal
    (buffer generation old-activities after)
  "Show BUFFER's newly visible entries below OLD-ACTIVITIES.
Entries are appended when the visible list still starts with
OLD-ACTIVITIES; otherwise the whole buffer is redrawn.  GENERATION
guards the asynchronous room and message fetches.  Call AFTER once
the entries are shown or the reveal is abandoned."
  (let* ((activities (slack-activity-feed-all--visible-activities
                      (oref buffer sources)))
         (new (nthcdr (length old-activities) activities)))
    (slack-activity-feed-all--prefetch-rooms
     new
     (lambda ()
       (unwind-protect
           (slack-activity-feed-all--show-revealed
            buffer generation old-activities activities new)
         (funcall after))))))

(defun slack-activity-feed-all--show-revealed
    (buffer generation old-activities activities new)
  "Show ACTIVITIES in BUFFER, which already shows OLD-ACTIVITIES.
NEW is the tail of ACTIVITIES after OLD-ACTIVITIES.  Do nothing
unless BUFFER is still on load GENERATION."
  (when (slack-activity-feed-all--current-p buffer generation)
         (with-current-buffer (oref buffer buf)
           (if (and (<= (length old-activities) (length activities))
                    (cl-every #'eq old-activities activities))
               (progn
                 (oset buffer activity-feed
                       (make-instance 'slack-activity-feed
                                      :activities activities
                                      :last (length old-activities)))
                 (slack-buffer-insert--history buffer))
             (setq new (slack-activity-feed-all--render buffer))))
         (slack-activity-feed-all--hydrate buffer generation new)))

(cl-defmethod slack-buffer-load-more ((this slack-activity-feed-all-buffer))
  "Load older Activity until THIS shows more entries or nothing is left.
Each step fetches the next page of the workspace that limits how far
back the merged list is complete."
  (when (and (buffer-live-p (oref this buf))
             (slack-buffer-has-next-page-p this)
             (not (buffer-local-value 'slack-buffer--loading-more-p
                                      (oref this buf))))
    (let ((generation (oref this generation))
          (mode (oref this mode))
          (old-activities (oref (oref this activity-feed) activities)))
      (with-current-buffer (oref this buf)
        (setq slack-buffer--loading-more-p t))
      (cl-labels
          ((done ()
             (when (buffer-live-p (oref this buf))
               (with-current-buffer (oref this buf)
                 (setq slack-buffer--loading-more-p nil))))
           (step ()
             (if-let* ((entry (slack-activity-feed-all--limiting-source
                               (oref this sources)))
                       (team (slack-team-find (car entry))))
                 (slack-activity-feed-all--fetch-page
                  team mode (plist-get (cdr entry) :cursor)
                  (lambda (page)
                    (cond
                     ((not (slack-activity-feed-all--current-p
                            this generation))
                      (done))
                     ((null page)
                      (message "Could not load more Activity from %s"
                               (slack-team-name team))
                      (done))
                     (t
                      (slack-activity-feed-all--add-page
                       this (car entry) page)
                      (if (and (slack-buffer-has-next-page-p this)
                               (<= (length (slack-activity-feed-all--visible-activities
                                            (oref this sources)))
                                   (length old-activities)))
                          (step)
                        (slack-activity-feed-all--reveal
                         this generation old-activities #'done))))))
               (done))))
        (condition-case err
            (step)
          (error
           (done)
           (signal (car err) (cdr err))))))))

(defun slack-activity-feed-all--buffer ()
  "Return the all-workspaces Activity Feed buffer object, creating it."
  (if (and slack-activity-feed--all-buffer
           (buffer-live-p (oref slack-activity-feed--all-buffer buf)))
      slack-activity-feed--all-buffer
    (make-instance 'slack-activity-feed-all-buffer
                   :team-id nil
                   :room-id "__activity-feed-all__"
                   :activity-feed (make-instance 'slack-activity-feed))))

(defun slack-activity-feed-show-all ()
  "Show the Activity Feed of every connected workspace, newest first.
Entries from all workspaces are interleaved by time and labeled with
their workspace name."
  (interactive)
  (unless (slack-activity-feed-all--teams)
    (user-error "No connected Slack workspace"))
  (let ((buffer (slack-activity-feed-all--buffer)))
    (slack-buffer-display buffer)
    (slack-activity-feed-all--load buffer)))

(provide 'slack-activity-feed-buffer)
;;; slack-activity-feed-buffer.el ends here
