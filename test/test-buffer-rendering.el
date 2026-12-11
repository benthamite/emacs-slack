;;; test-buffer-rendering.el --- tests for buffer rendering pipeline  -*- lexical-binding: t; -*-

;; Tests for the buffer rendering system: lui buffer creation, timestamp
;; alignment, text property propagation, message header sizing, and
;; stars-buffer insert/replace operations.

;;; Code:

(require 'ert)
;; Before anything else: no test may open a browser, reach the network
;; or read the Keychain (see `slack-test-guard.el').
(load (expand-file-name "slack-test-guard"
                        (file-name-directory
                         (or load-file-name buffer-file-name)))
      nil t)
(require 'cl-lib)
(require 'eieio)
(require 'slack)
(require 'slack-team)
(require 'slack-channel)
(require 'slack-usergroup)
(require 'slack-message)
(require 'slack-user-message)
(require 'slack-message-formatter)
(require 'slack-message-faces)
(require 'slack-star)
(require 'slack-stars-buffer)
(require 'slack-activity-feed-buffer)
(require 'slack-search-result-buffer)
(require 'slack-scheduled-messages-buffer)
(require 'slack-pinned-items-buffer)
(require 'slack-dialog-buffer)
(require 'slack-buffer)
(require 'slack-room)
(require 'slack-user)

(defvar slack-channel-button-keymap nil)
(setq slack-render-image-p nil)

(defmacro slack-test-setup (&rest body)
  "Set up mock Slack objects and evaluate BODY."
  (declare (indent 0) (debug t))
  `(let* ((channel-id "C11111")
          (channel-name "TestChannel")
          (channel (make-instance 'slack-channel
                                  :id channel-id
                                  :name channel-name))
          (user-id "U11111")
          (user-name "TestUser")
          (real-name "RealName")
          (display-name "Display name")
          (user (list :name user-name :id user-id
                      :profile (list :display_name_normalized display-name
                                     :real_name_normalized real-name)))
          (usergroup-id "S88888")
          (usergroup-handle "TestUsergroup")
          (usergroup (make-instance 'slack-usergroup
                                    :id usergroup-id
                                    :handle usergroup-handle))
          (team (make-instance 'slack-team
                               :id "T99999"
                               :token "xoxb-test-token"
                               :self-id "U38383838"
                               :channels (let ((h (make-hash-table :test 'equal)))
                                           (puthash channel-id channel h)
                                           h)
                               :users (let ((h (make-hash-table :test 'equal)))
                                        (puthash (plist-get user :id) user h)
                                        h)
                               :usergroups (list usergroup))))
     ,@body))

(defun slack-test--register-team (team)
  "Register TEAM in global lookup tables for test duration."
  (puthash (oref team id) (oref team token) slack-tokens-by-id)
  (puthash (oref team token) team slack-teams-by-token))

(defun slack-test--unregister-team (team)
  "Remove TEAM from global lookup tables."
  (remhash (oref team id) slack-tokens-by-id)
  (remhash (oref team token) slack-teams-by-token))

;;; ---- Helper functions ----

(defun slack-test--make-message (ts &optional text user-id channel thread-ts)
  "Create a `slack-user-message' with timestamp TS.
TEXT is the message body, USER-ID the sender, CHANNEL the room
id, and THREAD-TS the parent thread timestamp.  All optional
arguments default to sensible test values."
  (make-instance 'slack-user-message
                 :type "message"
                 :ts ts
                 :text (or text "hello")
                 :user (or user-id "U11111")
                 :channel (or channel "C11111")
                 :thread_ts thread-ts
                 :reactions nil))

(defmacro slack-test--with-lui-buffer (&rest body)
  "Execute BODY inside a temporary lui-mode buffer with slack settings.
The buffer uses `lui-mode' with `lui-fill-type' set to nil (as
slack buffers do).  The buffer is killed after BODY completes."
  (declare (indent 0) (debug t))
  `(let ((buf (generate-new-buffer " *slack-test-lui*")))
     (unwind-protect
         (with-current-buffer buf
           (lui-mode)
           (setq-local lui-fill-type nil)
           (setq-local lui-time-stamp-only-when-changed-p nil)
           (setq-local lui-time-stamp-position 'right)
           ,@body)
       (when (buffer-live-p buf)
         (kill-buffer buf)))))

(defmacro slack-test--with-slack-buffer-mode (&rest body)
  "Execute BODY inside a temporary `slack-buffer-mode' buffer.
The buffer is killed after BODY."
  (declare (indent 0) (debug t))
  `(let ((buf (generate-new-buffer " *slack-test-buf*")))
     (unwind-protect
         (with-current-buffer buf
           (slack-buffer-mode)
           (setq-local lui-time-stamp-only-when-changed-p nil)
           ,@body)
       (when (buffer-live-p buf)
         (tracking-remove-buffer buf)
         (kill-buffer buf)))))

(defun slack-test--timestamp-column (line-number)
  "Return the column where the `lui-time-stamp' region starts on LINE-NUMBER.
The region includes padding spaces before the visible timestamp
text.  Returns nil if no timestamp is found on that line."
  (save-excursion
    (goto-char (point-min))
    (forward-line (1- line-number))
    (let ((eol (line-end-position))
          (pos (line-beginning-position)))
      (while (and (< pos eol)
                  (not (get-text-property pos 'lui-time-stamp)))
        (setq pos (1+ pos)))
      (when (get-text-property pos 'lui-time-stamp)
        (goto-char pos)
        (current-column)))))

(defun slack-test--find-ts-position (ts)
  "Return the buffer position where text property `ts' equals TS.
Returns nil if TS is not found."
  (let ((pos (point-min))
        (found nil))
    (while (and (not found) (< pos (point-max)))
      (if (equal (get-text-property pos 'ts) ts)
          (setq found pos)
        (setq pos (next-single-property-change pos 'ts nil (point-max)))))
    found))

(defun slack-test--text-properties-at-ts (ts)
  "Return the text properties at the position where `ts' equals TS.
Returns nil if TS is not found in the buffer."
  (when-let ((pos (slack-test--find-ts-position ts)))
    (text-properties-at pos)))

(defun slack-test--has-margin-timestamp ()
  "Return non-nil if the buffer has a right-margin timestamp.
Searches for a character with the `lui-time-stamp' property whose
`display' property indicates a margin placement.  The display
spec has the form ((margin right-margin) TS-STRING)."
  (let ((pos (point-min))
        (found nil))
    (while (and (not found) (< pos (point-max)))
      (if (get-text-property pos 'lui-time-stamp)
          (let ((disp (get-text-property pos 'display)))
            (if (and (consp disp)
                     (consp (car disp))
                     (eq (caar disp) 'margin))
                (setq found pos)
              (setq pos (next-single-property-change
                         pos 'lui-time-stamp nil (point-max)))))
        (setq pos (next-single-property-change
                   pos 'lui-time-stamp nil (point-max)))))
    found))

;;; ---- 1. Timestamp alignment (right position) ----

(ert-deftest slack-test-timestamp-short-line-target-column ()
  "Short first line: timestamp region starts at text end, padding reaches target.
The lui-time-stamp property covers padding + timestamp text.
For a short line, the region starts at the text end column and
padding fills to fill-column + 2."
  (slack-test--with-lui-buffer
    (let ((lui-time-stamp-position 'right)
          (lui-fill-column 70)
          (lui-time-stamp-format "[00:00]")
          (lui-time-stamp-time (encode-time 0 0 0 1 1 2025)))
      (lui-insert-with-text-properties "short")
      (let ((col (slack-test--timestamp-column 1)))
        (should col)
        (should (= col (length "short")))))))

(ert-deftest slack-test-timestamp-target-is-fill-column-plus-two ()
  "For `right' position, the visible timestamp starts at fill-column + 2.
The `lui-formatted-time-stamp' property records the timestamp
text.  The first line should end with padding + that text,
totaling to fill-column + 2 + timestamp-length."
  (slack-test--with-lui-buffer
    (let ((lui-time-stamp-position 'right)
          (lui-fill-column 50)
          (lui-time-stamp-format "[00:00]")
          (lui-time-stamp-time (encode-time 0 0 0 1 1 2025)))
      (lui-insert-with-text-properties "x")
      (goto-char (point-min))
      (end-of-line)
      (should (= (current-column) (+ 52 (length "[00:00]")))))))

(ert-deftest slack-test-timestamp-numeric-position ()
  "A numeric `lui-time-stamp-position' determines the target column.
The first line should end at position + timestamp-length."
  (slack-test--with-lui-buffer
    (let ((lui-time-stamp-position 40)
          (lui-time-stamp-format "[00:00]")
          (lui-time-stamp-time (encode-time 0 0 0 1 1 2025)))
      (lui-insert-with-text-properties "hi")
      (goto-char (point-min))
      (end-of-line)
      (should (= (current-column) (+ 40 (length "[00:00]")))))))

(ert-deftest slack-test-timestamp-long-line-fallback ()
  "Long first line exceeding target gets indent of 1.
This documents the lui.el behavior where indent falls back to 1
when the first line exceeds the target column."
  (slack-test--with-lui-buffer
    (let* ((lui-time-stamp-position 'right)
           (lui-fill-column 20)
           (lui-time-stamp-format "[00:00]")
           (lui-time-stamp-time (encode-time 0 0 0 1 1 2025))
           (long-text (make-string 30 ?x)))
      (lui-insert-with-text-properties long-text)
      (let ((col (slack-test--timestamp-column 1)))
        (should col)
        (should (= col (length long-text)))))))

(ert-deftest slack-test-timestamp-exact-boundary ()
  "First line at exactly the target column gets indent of 1."
  (slack-test--with-lui-buffer
    (let* ((lui-time-stamp-position 'right)
           (lui-fill-column 20)
           (target-col (+ 2 20))
           (lui-time-stamp-format "[00:00]")
           (lui-time-stamp-time (encode-time 0 0 0 1 1 2025))
           (text (make-string target-col ?x)))
      (lui-insert-with-text-properties text)
      (let ((col (slack-test--timestamp-column 1)))
        (should col)
        (should (= col (length text)))))))

(ert-deftest slack-test-timestamp-property-present ()
  "Inserted text has the `lui-time-stamp' text property."
  (slack-test--with-lui-buffer
    (let ((lui-time-stamp-position 'right)
          (lui-fill-column 70)
          (lui-time-stamp-format "[test]")
          (lui-time-stamp-time (encode-time 0 0 0 1 1 2025)))
      (lui-insert-with-text-properties "hello")
      (let ((pos (point-min))
            (found nil))
        (while (and (not found) (< pos (point-max)))
          (when (get-text-property pos 'lui-time-stamp)
            (setq found t))
          (setq pos (1+ pos)))
        (should found)))))

;;; ---- 1b. Timestamp alignment for long first lines ----

;;; ---- 2. Text property propagation in stars buffer ----

(ert-deftest slack-test-stars-buffer-insert-sets-ts ()
  "Stars buffer insert sets the `ts' text property."
  (slack-test-setup
    (slack-test--register-team team)
    (unwind-protect
        (slack-test--with-slack-buffer-mode
          (let* ((msg (slack-test--make-message "1710000000.000100")))
            (slack-buffer-insert
             (make-instance 'slack-stars-buffer :team-id (oref team id))
             msg)
            (should (slack-test--find-ts-position "1710000000.000100"))))
      (slack-test--unregister-team team))))

(ert-deftest slack-test-stars-buffer-insert-sets-team-id ()
  "Stars buffer insert sets the `team-id' text property."
  (slack-test-setup
    (slack-test--register-team team)
    (unwind-protect
        (slack-test--with-slack-buffer-mode
          (let* ((msg (slack-test--make-message "1710000000.000100")))
            (slack-buffer-insert
             (make-instance 'slack-stars-buffer :team-id (oref team id))
             msg)
            (let ((props (slack-test--text-properties-at-ts "1710000000.000100")))
              (should (plist-get props 'team-id))
              (should (string= (plist-get props 'team-id) "T99999")))))
      (slack-test--unregister-team team))))

(ert-deftest slack-test-stars-buffer-insert-sets-room-id ()
  "Stars buffer insert sets the `room-id' text property."
  (slack-test-setup
    (slack-test--register-team team)
    (unwind-protect
        (slack-test--with-slack-buffer-mode
          (let* ((msg (slack-test--make-message "1710000000.000100"
                                                "hello" "U11111" "C11111")))
            (slack-buffer-insert
             (make-instance 'slack-stars-buffer :team-id (oref team id))
             msg)
            (let ((props (slack-test--text-properties-at-ts "1710000000.000100")))
              (should (plist-get props 'room-id))
              (should (string= (plist-get props 'room-id) "C11111")))))
      (slack-test--unregister-team team))))

(ert-deftest slack-test-stars-buffer-insert-sets-thread-ts ()
  "Stars buffer insert sets the `thread-ts' text property."
  (slack-test-setup
    (slack-test--register-team team)
    (unwind-protect
        (slack-test--with-slack-buffer-mode
          (let* ((msg (slack-test--make-message "1710000000.000200"
                                                "reply" "U11111" "C11111"
                                                "1710000000.000100")))
            (slack-buffer-insert
             (make-instance 'slack-stars-buffer :team-id (oref team id))
             msg)
            (let ((props (slack-test--text-properties-at-ts "1710000000.000200")))
              (should (plist-get props 'thread-ts))
              (should (string= (plist-get props 'thread-ts)
                               "1710000000.000100")))))
      (slack-test--unregister-team team))))

(ert-deftest slack-test-stars-buffer-insert-thread-ts-nil-for-parent ()
  "Stars buffer insert sets `thread-ts' to nil for non-threaded messages."
  (slack-test-setup
    (slack-test--register-team team)
    (unwind-protect
        (slack-test--with-slack-buffer-mode
          (let* ((msg (slack-test--make-message "1710000000.000100"
                                                "parent msg" "U11111" "C11111")))
            (slack-buffer-insert
             (make-instance 'slack-stars-buffer :team-id (oref team id))
             msg)
            (let ((props (slack-test--text-properties-at-ts "1710000000.000100")))
              (should-not (plist-get props 'thread-ts)))))
      (slack-test--unregister-team team))))

(ert-deftest slack-test-stars-buffer-insert-all-properties-present ()
  "Stars buffer insert sets all four required text properties."
  (slack-test-setup
    (slack-test--register-team team)
    (unwind-protect
        (slack-test--with-slack-buffer-mode
          (let* ((msg (slack-test--make-message "1710000000.000200"
                                                "reply" "U11111" "C11111"
                                                "1710000000.000100")))
            (slack-buffer-insert
             (make-instance 'slack-stars-buffer :team-id (oref team id))
             msg)
            (let ((props (slack-test--text-properties-at-ts "1710000000.000200")))
              (should (plist-member props 'ts))
              (should (plist-member props 'team-id))
              (should (plist-member props 'room-id))
              (should (plist-member props 'thread-ts)))))
      (slack-test--unregister-team team))))

;;; ---- 3. Message header length ----

(ert-deftest slack-test-header-basic-shorter-than-fill-column ()
  "A basic header with just a username is shorter than fill-column."
  (slack-test-setup
    (let ((msg (slack-test--make-message "1710000000.000100"))
          (slack-render-image-p nil))
      (let ((header (slack-message-header msg team)))
        (should (< (length header) fill-column))))))

(ert-deftest slack-test-header-has-header-face ()
  "The header string has the `slack-message-output-header' face."
  (slack-test-setup
    (let ((msg (slack-test--make-message "1710000000.000100"))
          (slack-render-image-p nil))
      (let ((header (slack-message-header msg team)))
        (should (equal (get-text-property 0 'face header)
                       'slack-message-output-header))))))

(ert-deftest slack-test-header-with-star-adds-length ()
  "A starred message header includes \" :star:\" suffix."
  (slack-test-setup
    (let ((msg (slack-test--make-message "1710000000.000100"))
          (slack-render-image-p nil))
      (oset msg is-starred t)
      (let ((header (slack-message-header msg team)))
        (should (string-match-p ":star:" header))))))

(ert-deftest slack-test-header-with-edit-longer-than-basic ()
  "An edited message header is longer than a basic one."
  (slack-test-setup
    (let* ((msg-plain (slack-test--make-message "1710000000.000100"))
           (msg-edited (slack-test--make-message "1710000000.000200"))
           (slack-render-image-p nil))
      (oset msg-edited edited (make-instance 'slack-message-edited
                                             :user "U11111"
                                             :ts "1710000001"))
      (let ((plain-header (slack-message-header msg-plain team))
            (edited-header (slack-message-header msg-edited team)))
        (should (> (length edited-header) (length plain-header)))))))

(ert-deftest slack-test-header-length-predictable ()
  "Header length for a known username can be measured exactly."
  (slack-test-setup
    (let ((msg (slack-test--make-message "1710000000.000100"))
          (slack-render-image-p nil))
      (let ((header (slack-message-header msg team)))
        (should (= (length header) (length "Display name")))))))

(ert-deftest slack-test-header-falls-back-to-uncached-sender-id ()
  "An uncached sender remains renderable under their stable Slack ID."
  (slack-test-setup
    (let ((msg (slack-test--make-message
                "1710000000.000100" "hello" "U-missing"))
          (slack-render-image-p nil))
      (should (string-match-p "U-missing"
                              (slack-message-header msg team))))))

;;; ---- 4. Stars buffer insert/replace ----

(ert-deftest slack-test-stars-buffer-insert-message-text ()
  "Stars buffer insert puts the message body text into the buffer."
  (slack-test-setup
    (slack-test--register-team team)
    (unwind-protect
        (slack-test--with-slack-buffer-mode
          (let* ((msg (slack-test--make-message "1710000000.000100"
                                                "the body text")))
            (slack-buffer-insert
             (make-instance 'slack-stars-buffer :team-id (oref team id))
             msg)
            (goto-char (point-min))
            (should (search-forward "the body text" nil t))))
      (slack-test--unregister-team team))))

(ert-deftest slack-test-stars-buffer-insert-separator-follows ()
  "Stars buffer insert appends a separator after each message.
The separator is inserted by `(lui-insert \"\" t)' which
produces a newline with `not-tracked-p'."
  (slack-test-setup
    (slack-test--register-team team)
    (unwind-protect
        (slack-test--with-slack-buffer-mode
          (let* ((msg (slack-test--make-message "1710000000.000100")))
            (slack-buffer-insert
             (make-instance 'slack-stars-buffer :team-id (oref team id))
             msg)
            (goto-char (point-min))
            (let ((ts-end (next-single-property-change (point) 'ts)))
              (when ts-end
                (let ((after-props (text-properties-at ts-end)))
                  (should (plist-get after-props 'not-tracked-p)))))))
      (slack-test--unregister-team team))))

(ert-deftest slack-test-stars-buffer-insert-sets-time-stamp-format ()
  "Stars buffer insert uses the slack date-time timestamp format."
  (slack-test-setup
    (slack-test--register-team team)
    (unwind-protect
        (slack-test--with-slack-buffer-mode
          (let* ((msg (slack-test--make-message "1710000000.000100")))
            (slack-buffer-insert
             (make-instance 'slack-stars-buffer :team-id (oref team id))
             msg)
            (let ((pos (point-min))
                  (found-ts nil))
              (while (and (not found-ts) (< pos (point-max)))
                (when (get-text-property pos 'lui-time-stamp)
                  (let ((formatted (get-text-property
                                    pos 'lui-formatted-time-stamp)))
                    (when formatted
                      (setq found-ts formatted))))
                (setq pos (1+ pos)))
              (should found-ts)
              (should (string-match-p "^\\[" found-ts)))))
      (slack-test--unregister-team team))))

(ert-deftest slack-test-stars-buffer-insert-two-messages-ordered ()
  "Inserting two messages preserves insertion order."
  (slack-test-setup
    (slack-test--register-team team)
    (unwind-protect
        (slack-test--with-slack-buffer-mode
          (let* ((msg1 (slack-test--make-message "1710000000.000100" "first"))
                 (msg2 (slack-test--make-message "1710000000.000200" "second"))
                 (stars-buf (make-instance 'slack-stars-buffer
                                           :team-id (oref team id))))
            (slack-buffer-insert stars-buf msg1)
            (slack-buffer-insert stars-buf msg2)
            (goto-char (point-min))
            (let ((pos1 (search-forward "first" nil t))
                  (pos2 (search-forward "second" nil t)))
              (should pos1)
              (should pos2)
              (should (< pos1 pos2)))))
      (slack-test--unregister-team team))))

(ert-deftest slack-test-create-stars-buffer-caches-team ()
  "Stars buffer keeps its team when global team lookup cannot resolve it."
  (slack-test-setup
    (oset team name "TestTeam")
    (oset team id nil)
    (let ((stars-buf (slack-create-stars-buffer team)))
      (should (eq (slack-buffer-team stars-buf) team))
      (should (string= (slack-buffer-name stars-buf)
                       "*slack: TestTeam : Saved items*")))))

(ert-deftest slack-test-stars-page-render-keeps-missing-item-visible ()
  "A ready saved index retains a row whose message hydration failed."
  (slack-test-setup
    (let* ((item (make-instance 'slack-star-item
                                :item-id channel-id
                                :item-type "message"
                                :ts "1710000000.000100"))
           (star (make-instance 'slack-star :items (list item) :cursor ""))
           (state (slack-team-page-state team 'saved-items))
           (stars-buf (slack-create-stars-buffer team))
           emacs-buffer)
      (oset team star star)
      (slack-page-state-store state star "" nil)
      (setq emacs-buffer (slack-buffer-buffer stars-buf))
      (unwind-protect
          (with-current-buffer emacs-buffer
            (slack-stars-buffer-render-page-state stars-buf state)
            (goto-char (point-min))
            (should (search-forward "Saved message unavailable." nil t))
            (should (slack-test--find-ts-position "1710000000.000100")))
        (when (buffer-live-p emacs-buffer)
          (kill-buffer emacs-buffer))))))

(ert-deftest slack-test-stars-page-render-preserves-current-entry-point ()
  "A Saved Items redraw keeps point within the current saved entry."
  (slack-test-setup
    (let* ((first-ts "1710000000.000100")
           (second-ts "1710000001.000100")
           (first (slack-test--make-message first-ts "first saved"))
           (second (slack-test--make-message second-ts "second saved"))
           (items (list (make-instance 'slack-star-item
                                       :item-id channel-id
                                       :item-type "message"
                                       :ts first-ts)
                        (make-instance 'slack-star-item
                                       :item-id channel-id
                                       :item-type "message"
                                       :ts second-ts)))
           (star (make-instance 'slack-star :items items :cursor ""))
           (state (slack-team-page-state team 'saved-items))
           (object (slack-create-stars-buffer team))
           emacs-buffer)
      (slack-room-set-messages channel (list first second) team)
      (slack-page-state-store state star "" nil)
      (unwind-protect
          (progn
            (setq emacs-buffer (slack-buffer-buffer object))
            (with-current-buffer emacs-buffer
              (slack-stars-buffer-render-page-state object state)
              (should (slack-buffer-goto second-ts))
              (forward-char 3)
              (let ((entry-offset
                     (- (point) (slack-test--find-ts-position second-ts))))
                (oset first text "a much longer first saved message")
                (slack-stars-buffer-render-page-state object state)
                (should (equal second-ts (get-text-property (point) 'ts)))
                (should (= entry-offset
                           (- (point)
                              (slack-test--find-ts-position second-ts)))))))
        (when (buffer-live-p emacs-buffer)
          (kill-buffer emacs-buffer))))))

(ert-deftest slack-test-activity-page-render-preserves-current-entry-point ()
  "An Activity Feed redraw keeps point within the current feed entry."
  (slack-test-setup
    (slack-test--register-team team)
    (let* ((first-message
            (slack-test--make-message "1710000000.000100" "first activity"))
           (second-message
            (slack-test--make-message "1710000001.000100" "second activity"))
           (first (slack-activity-feed--message-activity first-message channel))
           (second (slack-activity-feed--message-activity second-message channel))
           (activities (list first second))
           (state (slack-team-page-state team (list 'activity-feed nil)))
           (feed (make-instance 'slack-activity-feed
                                :activities activities
                                :pagination nil
                                :last nil))
           (object (make-instance 'slack-activity-feed-buffer
                                  :team-id (oref team id)
                                  :room-id "__activity-feed__"
                                  :cached-team team
                                  :activity-feed feed))
           (emacs-buffer (slack-buffer-buffer object)))
      (slack-page-state-store
       state (list :activities activities :pagination nil) nil nil)
      (unwind-protect
          (with-current-buffer emacs-buffer
            (slack-activity-feed-render-page-state object state)
            (should (slack-buffer-goto (slack-ts second-message)))
            (forward-char 3)
            (let ((entry-offset
                   (- (point)
                      (slack-test--find-ts-position
                       (slack-ts second-message)))))
              (oset first-message text "a much longer first activity message")
              (slack-activity-feed-render-page-state object state)
              (should (equal (slack-ts second-message)
                             (get-text-property (point) 'ts)))
              (should (= entry-offset
                         (- (point)
                            (slack-test--find-ts-position
                             (slack-ts second-message)))))))
        (slack-test--unregister-team team)
        (when (buffer-live-p emacs-buffer)
          (kill-buffer emacs-buffer))))))

;; Slack's message_reaction and at_user Activity payloads omit
;; `thread_ts' even for thread replies, so the feed must learn it from
;; conversations.replies rather than treating the reply as top-level.

(defun slack-test--reaction-activity-message (ts channel)
  "Return an Activity message for TS in CHANNEL without a thread_ts."
  (make-instance 'activity-message
                 :ts ts
                 :channel (oref channel id)
                 :is-broadcast nil
                 :thread-ts nil
                 :author-id nil))

(ert-deftest slack-test-activity-resolve-thread-ts-fetches-reply-thread ()
  "An uncached reply without a payload thread_ts resolves to its thread."
  (slack-test-setup
    (let ((activity-message
           (slack-test--reaction-activity-message "1710000005.000200" channel))
          (requested nil)
          (resolved :unset))
      (cl-letf (((symbol-function 'slack-conversations-replies)
                 (cl-function
                  (lambda (_room ts _team &key after-success &allow-other-keys)
                    (push ts requested)
                    (funcall after-success
                             (list (slack-test--make-message
                                    ts "reply" nil nil "1710000000.000100"))
                             nil nil)))))
        (slack-activity-feed--resolve-thread-ts
         activity-message channel team
         (lambda (thread-ts) (setq resolved thread-ts))))
      (should (equal requested '("1710000005.000200")))
      (should (equal resolved "1710000000.000100")))))

(ert-deftest slack-test-activity-resolve-thread-ts-uses-source-message ()
  "A fetched source message supplies the thread_ts without a request."
  (slack-test-setup
    (let ((activity-message
           (slack-test--reaction-activity-message "1710000005.000200" channel))
          (resolved :unset))
      (oset activity-message source-message
            (slack-test--make-message
             "1710000005.000200" "reply" nil nil "1710000000.000100"))
      (cl-letf (((symbol-function 'slack-conversations-replies)
                 (lambda (&rest _) (error "Unexpected request"))))
        (slack-activity-feed--resolve-thread-ts
         activity-message channel team
         (lambda (thread-ts) (setq resolved thread-ts))))
      (should (equal resolved "1710000000.000100")))))

(ert-deftest slack-test-activity-prefetch-fetches-reply-without-thread-ts ()
  "Prefetch finds a reply whose Activity payload lacks thread_ts."
  (slack-test-setup
    (let* ((ts "1710000005.000200")
           (activity
            (make-instance
             'slack-activity
             :is-unread nil
             :feed-ts ts
             :item (make-instance
                    'activity-item
                    :type "message_reaction"
                    :message (slack-test--reaction-activity-message ts channel)
                    :reaction nil)))
           (fetched nil)
           (done nil))
      (cl-letf (((symbol-function 'slack-room-find)
                 (lambda (&rest _) channel))
                ((symbol-function 'slack-conversations-history)
                 (lambda (&rest _) (error "History cannot return replies")))
                ((symbol-function 'slack-conversations-replies)
                 (cl-function
                  (lambda (_room thread-key _team &key after-success
                                 &allow-other-keys)
                    (should (equal thread-key ts))
                    (funcall after-success
                             (list (slack-test--make-message
                                    ts "reply" nil nil "1710000000.000100"))
                             nil nil)))))
        (slack-activity-feed--prefetch-messages
         (list activity) team
         (lambda () (setq done t))
         (lambda (_room messages) (setq fetched messages))))
      (should done)
      (should (equal (mapcar #'slack-ts fetched) (list ts))))))

;;; ---- 5. Lui-insert basic behavior ----

(ert-deftest slack-test-lui-insert-adds-text ()
  "Lui-insert places the given text into the buffer."
  (slack-test--with-lui-buffer
    (let ((lui-time-stamp-position nil))
      (lui-insert "hello")
      (goto-char (point-min))
      (should (search-forward "hello" nil t)))))

(ert-deftest slack-test-lui-insert-with-timestamp-contains-text ()
  "Lui-insert with right timestamp still contains the original text."
  (slack-test--with-lui-buffer
    (let ((lui-time-stamp-position 'right)
          (lui-fill-column 70)
          (lui-time-stamp-format "[00:00]")
          (lui-time-stamp-time (encode-time 0 0 0 1 1 2025)))
      (lui-insert "hello")
      (goto-char (point-min))
      (should (search-forward "hello" nil t)))))

(ert-deftest slack-test-lui-insert-text-properties-propagated ()
  "Custom text properties passed to `lui-insert-with-text-properties' survive."
  (slack-test--with-lui-buffer
    (let ((lui-time-stamp-position nil))
      (lui-insert-with-text-properties "test" 'custom-prop 42)
      (goto-char (point-min))
      (should (equal 42 (get-text-property (point) 'custom-prop))))))

(ert-deftest slack-test-lui-insert-not-tracked-property ()
  "Passing `not-tracked-p' to `lui-insert' sets the property."
  (slack-test--with-lui-buffer
    (let ((lui-time-stamp-position nil))
      (lui-insert "test" t)
      (goto-char (point-min))
      (should (get-text-property (point) 'not-tracked-p)))))

(ert-deftest slack-test-lui-insert-raw-text-property ()
  "Lui sets `lui-raw-text' to the original inserted string."
  (slack-test--with-lui-buffer
    (let ((lui-time-stamp-position nil))
      (lui-insert-with-text-properties "raw content")
      (goto-char (point-min))
      (should (equal "raw content"
                     (get-text-property (point) 'lui-raw-text))))))

(ert-deftest slack-test-lui-insert-message-id-increments ()
  "Each `lui-insert' call gets an incrementing `lui-message-id'."
  (slack-test--with-lui-buffer
    (let ((lui-time-stamp-position nil))
      (lui-insert "first")
      (lui-insert "second")
      (goto-char (point-min))
      (let ((id1 (get-text-property (point) 'lui-message-id)))
        (goto-char (next-single-property-change (point) 'lui-message-id))
        (let ((id2 (get-text-property (point) 'lui-message-id)))
          (should id1)
          (should id2)
          (should (< id1 id2)))))))

;;; ---- 6. Slack-mode timestamp configuration ----

(ert-deftest slack-test-slack-mode-disables-fill ()
  "Slack mode sets `lui-fill-type' to nil."
  (let ((buf (generate-new-buffer " *slack-test-mode*")))
    (unwind-protect
        (with-current-buffer buf
          (slack-mode)
          (should (null lui-fill-type)))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(ert-deftest slack-test-slack-buffer-mode-timestamp-position ()
  "Slack buffer mode inherits the default `lui-time-stamp-position'."
  (let ((buf (generate-new-buffer " *slack-test-mode2*")))
    (unwind-protect
        (with-current-buffer buf
          (slack-buffer-mode)
          (should (eq lui-time-stamp-position 'right)))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

;;; ---- 7. Message formatting integration ----

(ert-deftest slack-test-message-to-string-contains-header ()
  "The formatted message string contains the header."
  (slack-test-setup
    (let ((msg (slack-test--make-message "1710000000.000100" "body text"))
          (slack-render-image-p nil))
      (let ((str (slack-message-to-string msg team)))
        (should (string-match-p "Display name" str))
        (should (string-match-p "body text" str))))))

(ert-deftest slack-test-message-to-string-has-header-property ()
  "The formatted string marks the header with `slack-message-header'."
  (slack-test-setup
    (let ((msg (slack-test--make-message "1710000000.000100"))
          (slack-render-image-p nil))
      (let ((str (slack-message-to-string msg team)))
        (should (text-property-any
                 0 (length str) 'slack-message-header t str))))))

(ert-deftest slack-test-message-to-string-has-permalink ()
  "The formatted string has a `permalink' text property."
  (slack-test-setup
    (let ((msg (slack-test--make-message "1710000000.000100"))
          (slack-render-image-p nil))
      (oset msg permalink
            "https://example.slack.com/archives/C11111/p1710000000000100")
      (let ((str (slack-message-to-string msg team)))
        (should (get-text-property 0 'permalink str))))))

(ert-deftest slack-test-format-message-filters-blank ()
  "`slack-format-message' drops nil and empty strings."
  (should (equal "a\nb" (slack-format-message "a" nil "" "b")))
  (should (equal "only" (slack-format-message "only" nil "" nil))))

;;; ---- 8. Timestamp alignment stress tests ----

(ert-deftest slack-test-timestamp-multiline-only-first-line ()
  "Only the first line of a multi-line message gets the timestamp."
  (slack-test--with-lui-buffer
    (let ((lui-time-stamp-position 'right)
          (lui-fill-column 70)
          (lui-time-stamp-format "[00:00]")
          (lui-time-stamp-time (encode-time 0 0 0 1 1 2025)))
      (lui-insert-with-text-properties "line one\nline two\nline three")
      (should (slack-test--timestamp-column 1))
      (should-not (slack-test--timestamp-column 2))
      (should-not (slack-test--timestamp-column 3)))))

(ert-deftest slack-test-timestamp-empty-string-gets-timestamp ()
  "Even an empty string insertion gets a timestamp."
  (slack-test--with-lui-buffer
    (let ((lui-time-stamp-position 'right)
          (lui-fill-column 70)
          (lui-time-stamp-format "[00:00]")
          (lui-time-stamp-time (encode-time 0 0 0 1 1 2025)))
      (lui-insert-with-text-properties "")
      (should (slack-test--timestamp-column 1)))))

(ert-deftest slack-test-timestamp-nil-position-no-timestamp ()
  "With `lui-time-stamp-position' nil, no timestamp is inserted."
  (slack-test--with-lui-buffer
    (let ((lui-time-stamp-position nil))
      (lui-insert-with-text-properties "no stamp")
      (let ((pos (point-min))
            (found nil))
        (while (and (not found) (< pos (point-max)))
          (when (get-text-property pos 'lui-time-stamp)
            (setq found t))
          (setq pos (1+ pos)))
        (should-not found)))))

(ert-deftest slack-test-timestamp-left-position-prepends ()
  "With `left' position, timestamp is prepended to the first line."
  (slack-test--with-lui-buffer
    (let ((lui-time-stamp-position 'left)
          (lui-time-stamp-format "[00:00]")
          (lui-time-stamp-time (encode-time 0 0 0 1 1 2025)))
      (lui-insert-with-text-properties "test left")
      (goto-char (point-min))
      (should (get-text-property (point) 'lui-time-stamp)))))

;;; ---- 9. Stars buffer replace ----

(ert-deftest slack-test-stars-buffer-replace-updates-text ()
  "Replacing a message in stars buffer changes its body text."
  (slack-test-setup
    (slack-test--register-team team)
    (unwind-protect
        (slack-test--with-slack-buffer-mode
          (let* ((msg (slack-test--make-message "1710000000.000100"
                                                "original text"))
                 (stars-buf (make-instance 'slack-stars-buffer
                                           :team-id (oref team id)))
                 (star-item (make-instance 'slack-star-item
                                           :item-id "C11111"
                                           :item-type "message"
                                           :date-created 0
                                           :date-due 0
                                           :date-completed 0
                                           :date-updated 0
                                           :is-archived nil
                                           :date-snoozed-until 0
                                           :ts "1710000000.000100"
                                           :state "active"))
                 (star (make-instance 'slack-star
                                      :items (list star-item))))
            (oset team star star)
            (slack-room-set-messages channel (list msg) team)
            (slack-buffer-insert stars-buf msg)
            (goto-char (point-min))
            (should (search-forward "original text" nil t))
            (oset msg text "updated text")
            (let ((inhibit-read-only t))
              (slack-buffer--replace stars-buf "1710000000.000100"))
            (goto-char (point-min))
            (should (search-forward "updated text" nil t))
            (should-not (search-forward "original text" nil t))))
      (slack-test--unregister-team team))))

(ert-deftest slack-test-stars-buffer-replace-preserves-ts-property ()
  "After replacing a message, the `ts' text property is preserved."
  (slack-test-setup
    (slack-test--register-team team)
    (unwind-protect
        (slack-test--with-slack-buffer-mode
          (let* ((msg (slack-test--make-message "1710000000.000100"
                                                "original"))
                 (stars-buf (make-instance 'slack-stars-buffer
                                           :team-id (oref team id)))
                 (star-item (make-instance 'slack-star-item
                                           :item-id "C11111"
                                           :item-type "message"
                                           :date-created 0
                                           :date-due 0
                                           :date-completed 0
                                           :date-updated 0
                                           :is-archived nil
                                           :date-snoozed-until 0
                                           :ts "1710000000.000100"
                                           :state "active"))
                 (star (make-instance 'slack-star
                                      :items (list star-item))))
            (oset team star star)
            (slack-room-set-messages channel (list msg) team)
            (slack-buffer-insert stars-buf msg)
            (oset msg text "replaced")
            (let ((inhibit-read-only t))
              (slack-buffer--replace stars-buf "1710000000.000100"))
            (should (slack-test--find-ts-position "1710000000.000100"))))
      (slack-test--unregister-team team))))

;;; ---- 10. Emoji rendering ----

(require 'slack-emoji)
(require 'slack-message-buffer)
(require 'slack-all-threads-buffer)

(ert-deftest slack-test-render-native-emoji-sets-display ()
  "Render shortcodes as Unicode glyphs via display property."
  (let ((slack-emoji-master (make-hash-table :test 'equal)))
    (puthash ":smile:" "\U0001F604" slack-emoji-master)
    (puthash ":heart:" "\u2764" slack-emoji-master)
    (with-temp-buffer
      (insert "hello :smile: and :heart: world")
      (slack-buffer--render-native-emoji (point-min) (point-max))
      (goto-char (point-min))
      (search-forward ":smile:")
      (should (equal "\U0001F604"
                     (get-text-property (match-beginning 0) 'display)))
      (search-forward ":heart:")
      (should (equal "\u2764"
                     (get-text-property (match-beginning 0) 'display))))))

(ert-deftest slack-test-render-native-emoji-skips-unknown ()
  "Unknown shortcodes are left untouched."
  (let ((slack-emoji-master (make-hash-table :test 'equal)))
    (puthash ":smile:" "\U0001F604" slack-emoji-master)
    (with-temp-buffer
      (insert ":unknown_emoji: text")
      (slack-buffer--render-native-emoji (point-min) (point-max))
      (goto-char (point-min))
      (should-not (get-text-property (point) 'display)))))

(ert-deftest slack-test-render-native-emoji-empty-master ()
  "No-op when `slack-emoji-master' is empty."
  (let ((slack-emoji-master (make-hash-table :test 'equal)))
    (with-temp-buffer
      (insert ":smile: text")
      (slack-buffer--render-native-emoji (point-min) (point-max))
      (goto-char (point-min))
      (should-not (get-text-property (point) 'display)))))

(defmacro slack-test-with-mode (mode &rest body)
  "Activate MODE in a temp buffer and evaluate BODY."
  (declare (indent 1) (debug t))
  `(let ((buf (generate-new-buffer " *slack-test-emoji*"))
         (slack-buffer-emojify t))
     (unwind-protect
         (with-current-buffer buf ,mode ,@body)
       (when (buffer-live-p buf)
         (let ((kill-buffer-query-functions nil))
           (kill-buffer buf))))))

(ert-deftest slack-test-buffer-mode-has-emoji-hook ()
  "`slack-buffer-mode' installs the emoji pre-output hook."
  (slack-test-with-mode (slack-buffer-mode)
    (should (memq #'slack-buffer--pre-output-render-emoji
                  lui-pre-output-hook))))

(ert-deftest slack-test-message-buffer-mode-has-emoji-hook ()
  "`slack-message-buffer-mode' inherits the emoji hook."
  (slack-test-with-mode (slack-message-buffer-mode)
    (should (memq #'slack-buffer--pre-output-render-emoji
                  lui-pre-output-hook))))

(ert-deftest slack-test-all-threads-mode-has-emoji-hook ()
  "`slack-all-threads-buffer-mode' inherits the emoji hook."
  (slack-test-with-mode (slack-all-threads-buffer-mode)
    (should (memq #'slack-buffer--pre-output-render-emoji
                  lui-pre-output-hook))))

(ert-deftest slack-test-all-threads-page-renderer-distinguishes-empty-and-error ()
  "The durable All Threads renderer shows empty and failed states distinctly."
  (slack-test-setup
    (let* ((state (slack-team-page-state team 'all-threads))
           (value (list :total-unread-replies 0
                        :new-threads-count 0
                        :threads nil
                        :has-more nil
                        :current-ts "1.000"))
           (object (make-instance 'slack-all-threads-buffer
                                  :team-id (oref team id)
                                  :current-ts "1.000"
                                  :has-more nil
                                  :total-unread-replies 0
                                  :new-threads-count 0
                                  :threads nil))
           emacs-buffer)
      (slack-buffer-cache-team object team)
      (unwind-protect
          (cl-letf (((symbol-function 'slack-subscriptions-thread-clear-all)
                     #'ignore))
            (setq emacs-buffer (slack-buffer-buffer object))
            (slack-page-state-store state value nil nil)
            (with-current-buffer emacs-buffer
              (slack-all-threads-buffer-render-page-state object state)
              (goto-char (point-min))
              (should (search-forward "No threads." nil t))
              (should-not (search-forward "Slack request failed" nil t)))
            (let ((generation (slack-page-state-begin state t)))
              (slack-page-state-fail state generation "offline"))
            (with-current-buffer emacs-buffer
              (slack-all-threads-buffer-render-page-state object state)
              (goto-char (point-min))
              (should (search-forward "No threads." nil t))
              (goto-char (point-min))
              (should (search-forward "Slack request failed: offline" nil t))))
        (when (buffer-live-p emacs-buffer)
          (kill-buffer emacs-buffer))))))

(ert-deftest slack-test-message-buffer-mode-derives-from-slack-buffer-mode ()
  "`slack-message-buffer-mode' derives from `slack-buffer-mode'."
  (slack-test-with-mode (slack-message-buffer-mode)
    (should (derived-mode-p 'slack-buffer-mode))))

(ert-deftest slack-test-message-buffer-mode-has-input-function ()
  "`slack-message-buffer-mode' sets the lui input function."
  (slack-test-with-mode (slack-message-buffer-mode)
    (should (eq lui-input-function 'slack-message--send))))

(ert-deftest slack-test-activity-feed-mode-disables-truncation ()
  "`slack-activity-feed-buffer-mode' keeps newest feed rows at the top."
  (slack-test-with-mode (slack-activity-feed-buffer-mode)
    (should-not lui-max-buffer-size)))

(ert-deftest slack-test-activity-feed-reuse-disables-truncation ()
  "Reusing an existing activity feed buffer resets stale Lui truncation."
  (slack-test-setup
    (let* ((buf (generate-new-buffer " *slack-test-activity-feed*"))
           (old-feed (make-instance 'slack-activity-feed
                                    :activities nil
                                    :pagination nil))
           (new-feed (make-instance 'slack-activity-feed
                                    :activities nil
                                    :pagination nil))
           (existing (make-instance 'slack-activity-feed-buffer
                                    :team-id (oref team id)
                                    :room-id "__activity-feed__"
                                    :cached-team team
                                    :activity-feed old-feed
                                    :buf buf)))
      (unwind-protect
          (progn
            (slack-test--register-team team)
            (with-current-buffer buf
              (slack-activity-feed-buffer-mode)
              (setq-local lui-max-buffer-size 102400)
              (slack-buffer-set-current-buffer existing))
            (slack-team-set-buffer existing)
            (should (eq existing
                        (slack-create-activity-feed-buffer new-feed team)))
            (with-current-buffer buf
              (should-not lui-max-buffer-size)))
        (slack-test--unregister-team team)
        (when (buffer-live-p buf)
          (let ((kill-buffer-query-functions nil))
            (kill-buffer buf)))))))

(ert-deftest slack-test-activity-feed-display-does-not-duplicate-visible-buffer ()
  "Redisplaying a visible Activity Feed buffer does not show it twice."
  (slack-test-setup
    (oset team id "T11111")
    (oset team token "test-token")
    (oset team name "Test Team")
    (let ((slack-buffer-function #'switch-to-buffer-other-window)
          (buffer (make-instance
                   'slack-activity-feed-buffer
                   :team-id (oref team id)
                   :room-id "__activity-feed__"
                   :cached-team team
                   :activity-feed (make-instance 'slack-activity-feed
                                                 :activities nil
                                                 :pagination nil))))
      (unwind-protect
          (save-window-excursion
            (slack-test--register-team team)
            (delete-other-windows)
            (split-window-right)
            (slack-buffer-display buffer)
            (should (= 1 (length (get-buffer-window-list
                                  (slack-buffer-buffer buffer) nil t))))
            (select-window (get-buffer-window (slack-buffer-buffer buffer)))
            (slack-buffer-display buffer)
            (should (= 1 (length (get-buffer-window-list
                                  (slack-buffer-buffer buffer) nil t)))))
        (slack-test--unregister-team team)
        (when (buffer-live-p (oref buffer buf))
          (let ((kill-buffer-query-functions nil))
            (kill-buffer (oref buffer buf))))))))

(ert-deftest slack-test-activity-feed-page-render-keeps-exact-buffer ()
  "Rendering page state updates the existing Activity Feed buffer."
  (slack-test-setup
    (let* ((state (slack-team-page-state
                   team (list 'activity-feed nil)))
           (snapshot (list :activities nil :pagination "next"))
           (feed (make-instance 'slack-activity-feed
                                :activities nil
                                :pagination nil
                                :last nil))
           (object (make-instance 'slack-activity-feed-buffer
                                  :team-id (oref team id)
                                  :room-id "__activity-feed__"
                                  :cached-team team
                                  :activity-feed feed))
           (emacs-buffer (slack-buffer-buffer object)))
      (unwind-protect
          (progn
            (slack-page-state-store state snapshot "next" t)
            (with-current-buffer emacs-buffer
              (cl-letf (((symbol-function 'slack-buffer-buffer)
                         (lambda (&rest _)
                           (error "renderer must not recreate the buffer"))))
                (slack-activity-feed-render-page-state object state)))
            (should (eq emacs-buffer (oref object buf)))
            (should (equal "next"
                           (oref (oref object activity-feed) pagination))))
        (when (buffer-live-p emacs-buffer)
          (kill-buffer emacs-buffer))))))

(ert-deftest slack-test-rerender-covers-slack-mode-buffers ()
  "Async rerender reaches buffers in `slack-mode'."
  (let ((slack-emoji-master (make-hash-table :test 'equal))
        (buf (generate-new-buffer " *slack-test-rerender*")))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (slack-mode)
            (let ((inhibit-read-only t))
              (insert ":smile: text")))
          (puthash ":smile:" "\U0001F604" slack-emoji-master)
          (slack-emoji--rerender-all-buffers)
          (with-current-buffer buf
            (goto-char (point-min))
            (should (equal "\U0001F604"
                           (get-text-property (point) 'display)))))
      (when (buffer-live-p buf)
        (let ((kill-buffer-query-functions nil))
          (kill-buffer buf))))))

(ert-deftest slack-test-rerender-covers-slack-buffer-mode-buffers ()
  "Async rerender reaches buffers in `slack-buffer-mode'."
  (let ((slack-emoji-master (make-hash-table :test 'equal))
        (buf (generate-new-buffer " *slack-test-rerender2*")))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (slack-buffer-mode)
            (let ((inhibit-read-only t))
              (insert ":heart: text")))
          (puthash ":heart:" "\u2764" slack-emoji-master)
          (slack-emoji--rerender-all-buffers)
          (with-current-buffer buf
            (goto-char (point-min))
            (should (equal "\u2764"
                           (get-text-property (point) 'display)))))
      (when (buffer-live-p buf)
        (let ((kill-buffer-query-functions nil))
          (kill-buffer buf))))))

;;; ---- 11. Reaction emoji rendering ----

(require 'slack-reaction)
(require 'slack-activity-feed-buffer)

(ert-deftest slack-test-emoji-resolve-returns-unicode ()
  "`slack-emoji-resolve' returns Unicode when master table is populated."
  (let ((slack-emoji-master (make-hash-table :test 'equal)))
    (puthash ":+1:" "\U0001F44D" slack-emoji-master)
    (should (equal "\U0001F44D" (slack-emoji-resolve "+1")))))

(ert-deftest slack-test-emoji-resolve-falls-back-to-shortcode ()
  "`slack-emoji-resolve' returns :name: when master table is empty."
  (let ((slack-emoji-master (make-hash-table :test 'equal))
        (slack-emoji--fetch-attempted t))
    (should (equal ":wave:" (slack-emoji-resolve "wave")))))

(ert-deftest slack-test-emoji-resolve-falls-back-for-unknown ()
  "`slack-emoji-resolve' returns :name: for unknown shortcodes."
  (let ((slack-emoji-master (make-hash-table :test 'equal)))
    (puthash ":+1:" "\U0001F44D" slack-emoji-master)
    (should (equal ":custom_emoji:" (slack-emoji-resolve "custom_emoji")))))

(ert-deftest slack-test-emoji-resolve-skips-non-string-values ()
  "`slack-emoji-resolve' returns shortcode when value is t (custom image emoji)."
  (let ((slack-emoji-master (make-hash-table :test 'equal))
        (slack-emoji--fetch-attempted t))
    (puthash ":company_logo:" t slack-emoji-master)
    (should (equal ":company_logo:" (slack-emoji-resolve "company_logo")))))

(ert-deftest slack-test-reaction-to-string-has-unicode ()
  "`slack-reaction-to-string' renders the glyph, not the shortcode."
  (let ((slack-emoji-master (make-hash-table :test 'equal)))
    (puthash ":+1:" "\U0001F44D" slack-emoji-master)
    (slack-test-setup
      (let* ((r (make-instance 'slack-reaction
                               :name "+1" :count 3 :users nil))
             (str (slack-reaction-to-string r team)))
        (should (string-match-p "\U0001F44D" str))
        (should-not (string-match-p (regexp-quote ":+1:") str))
        (should (string-match-p "3" str))))))

(ert-deftest slack-test-reaction-to-string-fallback-when-empty ()
  "`slack-reaction-to-string' uses shortcode when master is empty."
  (let ((slack-emoji-master (make-hash-table :test 'equal))
        (slack-emoji--fetch-attempted t))
    (slack-test-setup
      (let* ((r (make-instance 'slack-reaction
                               :name "+1" :count 1 :users nil))
             (str (slack-reaction-to-string r team)))
        (should (string-match-p (regexp-quote ":+1:") str))))))

(ert-deftest slack-test-reaction-to-string-has-reaction-property ()
  "`slack-reaction-to-string' sets the `reaction' text property."
  (let ((slack-emoji-master (make-hash-table :test 'equal)))
    (puthash ":+1:" "\U0001F44D" slack-emoji-master)
    (slack-test-setup
      (let* ((r (make-instance 'slack-reaction
                               :name "+1" :count 1 :users nil))
             (str (slack-reaction-to-string r team)))
        (should (eq r (get-text-property 0 'reaction str)))))))

(ert-deftest slack-test-activity-reaction-has-unicode ()
  "`slack-activity-reaction-to-string' renders the glyph."
  (let ((slack-emoji-master (make-hash-table :test 'equal)))
    (puthash ":raised_hands:" "\U0001F64C" slack-emoji-master)
    (slack-test-setup
      (let* ((r (make-instance 'activity-reaction
                               :user user-id :name "raised_hands"))
             (str (slack-activity-reaction-to-string r team)))
        (should (string-match-p "\U0001F64C" str))
        (should-not (string-match-p ":raised_hands:" str))))))

;;; ---- 12. Integration: reactions through full lui-insert pipeline ----

(ert-deftest slack-test-reaction-unicode-survives-lui-insert ()
  "Reaction Unicode glyph survives the full lui-insert pipeline."
  (let ((slack-emoji-master (make-hash-table :test 'equal)))
    (puthash ":+1:" "\U0001F44D" slack-emoji-master)
    (slack-test-setup
      (slack-test--register-team team)
      (unwind-protect
          (slack-test--with-slack-buffer-mode
            (let* ((msg (slack-test--make-message "1710000000.000100"
                                                  "test body"))
                   (r (make-instance 'slack-reaction
                                     :name "+1" :count 1 :users nil)))
              (oset msg reactions (list r))
              (slack-buffer-insert
               (make-instance 'slack-stars-buffer :team-id (oref team id))
               msg)
              (goto-char (point-min))
              (should (search-forward "\U0001F44D" nil t))))
        (slack-test--unregister-team team)))))

(ert-deftest slack-test-activity-feed-renders-watched-message-without-refetch ()
  "Watched-channel activity renders from its cached message object."
  (slack-test-setup
    (slack-test--register-team team)
    (unwind-protect
        (slack-test--with-slack-buffer-mode
          (let* ((msg (slack-test--make-message "1710000000.000100"
                                                "watched body"))
                 (activity (slack-activity-feed--message-activity msg channel))
                 (feed-buffer (make-instance
                               'slack-activity-feed-buffer
                               :team-id (oref team id)
                               :room-id "__activity-feed__"
                               :activity-feed (make-instance
                                               'slack-activity-feed
                                               :activities (list activity)
                                               :pagination nil))))
            (cl-letf (((symbol-function 'slack-message-get-or-fetch)
                       (lambda (&rest _)
                         (error "message was refetched"))))
              (slack-buffer-insert feed-buffer activity))
            (goto-char (point-min))
            (should (search-forward "watched body" nil t))
            (goto-char (point-min))
            (should-not (search-forward "TODO" nil t))))
      (slack-test--unregister-team team))))

(ert-deftest slack-test-activity-feed-renders-missing-message-as-loading ()
  "Activity rendering uses cache only and shows a loading placeholder."
  (slack-test-setup
    (slack-test--register-team team)
    (unwind-protect
        (slack-test--with-slack-buffer-mode
          (let* ((activity-message
                  (make-instance 'activity-message
                                 :ts "1710000000.000100"
                                 :channel channel-id
                                 :is-broadcast nil
                                 :thread-ts nil
                                 :author-id nil))
                 (activity
                  (make-instance
                   'slack-activity
                   :is-unread nil
                   :feed-ts "1710000000.000100"
                   :item (make-instance
                          'activity-item
                          :type "channel_message"
                          :message activity-message
                          :reaction nil)))
                 (feed-buffer (make-instance
                               'slack-activity-feed-buffer
                               :team-id (oref team id)
                               :room-id "__activity-feed__"
                               :activity-feed (make-instance
                                               'slack-activity-feed
                                               :activities (list activity)
                                               :pagination nil))))
            (let ((fetched nil))
              (cl-letf (((symbol-function 'slack-message-get-or-fetch)
                         (lambda (&rest _)
                           (setq fetched t)
                           (error "message was fetched synchronously"))))
                (slack-buffer-insert feed-buffer activity))
              (should-not fetched))
            (goto-char (point-min))
            (should (search-forward "Loading message..." nil t))
            (goto-char (point-min))
            (should-not (search-forward "TODO" nil t))))
      (slack-test--unregister-team team))))

(ert-deftest slack-test-activity-feed-replaces-loading-message-read-only ()
  "Activity replacement hydrates the message in a read-only feed buffer."
  (slack-test-setup
    (slack-test--register-team team)
    (unwind-protect
        (slack-test--with-slack-buffer-mode
          (let* ((message-ts "1710000000.000100")
                 (feed-ts "1710000001.000200")
                 (feed-key "activity-key")
                 (activity-message
                  (make-instance 'activity-message
                                 :ts message-ts
                                 :channel channel-id
                                 :is-broadcast nil
                                 :thread-ts nil
                                 :author-id nil))
                 (activity
                  (make-instance
                   'slack-activity
                   :is-unread t
                   :feed-ts feed-ts
                   :feed-key feed-key
                   :item (make-instance
                          'activity-item
                          :type "at_user"
                          :message activity-message
                          :reaction nil)))
                 (feed-buffer (make-instance
                               'slack-activity-feed-buffer
                               :team-id (oref team id)
                               :room-id "__activity-feed__"
                               :cached-team team
                               :buf (current-buffer)
                               :activity-feed (make-instance
                                               'slack-activity-feed
                                               :activities (list activity)
                                               :pagination nil)))
                 (fetched-message
                  (slack-test--make-message message-ts
                                            "hydrated body"
                                            user-id
                                            channel-id)))
            (slack-buffer-insert feed-buffer activity)
            (setq buffer-read-only t)
            (slack-buffer-replace feed-buffer fetched-message)
            (goto-char (point-min))
            (should (search-forward "hydrated body" nil t))
            (let ((body-pos (match-beginning 0)))
              (should (equal message-ts (get-text-property body-pos 'ts)))
              (should (equal feed-ts (get-text-property body-pos 'activity-feed-ts)))
              (should (equal feed-key (get-text-property body-pos 'activity-feed-key)))
              (should (equal "at_user" (get-text-property body-pos 'activity-type))))
            (goto-char (point-min))
            (should-not (search-forward "Loading message..." nil t))
            (goto-char (point-min))
            (should-not (search-forward "TODO" nil t))))
      (slack-test--unregister-team team))))

(ert-deftest slack-test-activity-feed-replaces-loading-with-unavailable ()
  "Unavailable activity messages replace the loading placeholder."
  (slack-test-setup
    (slack-test--register-team team)
    (unwind-protect
        (slack-test--with-slack-buffer-mode
          (let* ((message-ts "1710000000.000100")
                 (activity-message
                  (make-instance 'activity-message
                                 :ts message-ts
                                 :channel channel-id
                                 :is-broadcast nil
                                 :thread-ts nil
                                 :author-id nil))
                 (activity
                  (make-instance
                   'slack-activity
                   :is-unread nil
                   :feed-ts "1710000001.000200"
                   :item (make-instance
                          'activity-item
                          :type "message_reaction"
                          :message activity-message
                          :reaction nil)))
                 (feed-buffer (make-instance
                               'slack-activity-feed-buffer
                               :team-id (oref team id)
                               :room-id "__activity-feed__"
                               :cached-team team
                               :buf (current-buffer)
                               :activity-feed (make-instance
                                               'slack-activity-feed
                                               :activities (list activity)
                                               :pagination nil))))
            (slack-buffer-insert feed-buffer activity)
            (setq buffer-read-only t)
            (oset activity-message source-message-unavailable t)
            (slack-activity-feed--replace-activity feed-buffer activity)
            (goto-char (point-min))
            (should (search-forward "Message unavailable." nil t))
            (goto-char (point-min))
            (should-not (search-forward "Loading message..." nil t))
            (goto-char (point-min))
            (should-not (search-forward "TODO" nil t))))
      (slack-test--unregister-team team))))

(ert-deftest slack-test-reaction-unicode-survives-deferred-hooks ()
  "Reaction Unicode glyph survives `slack-buffer-with-deferred-hooks'."
  (let ((slack-emoji-master (make-hash-table :test 'equal)))
    (puthash ":heart:" "\u2764" slack-emoji-master)
    (slack-test-setup
      (slack-test--register-team team)
      (unwind-protect
          (slack-test--with-slack-buffer-mode
            (let* ((msg (slack-test--make-message "1710000000.000100"
                                                  "test body"))
                   (r (make-instance 'slack-reaction
                                     :name "heart" :count 2 :users nil)))
              (oset msg reactions (list r))
              (slack-buffer-with-deferred-hooks
                (slack-buffer-insert
                 (make-instance 'slack-stars-buffer :team-id (oref team id))
                 msg))
              (goto-char (point-min))
              (should (search-forward "\u2764" nil t))))
        (slack-test--unregister-team team)))))

(ert-deftest slack-test-reaction-shortcode-absent-when-resolved ()
  "No raw shortcode remains in buffer when emoji master is populated."
  (let ((slack-emoji-master (make-hash-table :test 'equal)))
    (puthash ":smile:" "\U0001F604" slack-emoji-master)
    (slack-test-setup
      (slack-test--register-team team)
      (unwind-protect
          (slack-test--with-slack-buffer-mode
            (let* ((msg (slack-test--make-message "1710000000.000100"
                                                  "test body"))
                   (r (make-instance 'slack-reaction
                                     :name "smile" :count 1 :users nil)))
              (oset msg reactions (list r))
              (slack-buffer-insert
               (make-instance 'slack-stars-buffer :team-id (oref team id))
               msg)
              (goto-char (point-min))
              (should-not (search-forward ":smile:" nil t))))
        (slack-test--unregister-team team)))))

(ert-deftest slack-test-multiple-reactions-all-render ()
  "Multiple reactions all render as Unicode glyphs."
  (let ((slack-emoji-master (make-hash-table :test 'equal)))
    (puthash ":+1:" "\U0001F44D" slack-emoji-master)
    (puthash ":heart:" "\u2764" slack-emoji-master)
    (slack-test-setup
      (slack-test--register-team team)
      (unwind-protect
          (slack-test--with-slack-buffer-mode
            (let* ((msg (slack-test--make-message "1710000000.000100"
                                                  "test body"))
                   (r1 (make-instance 'slack-reaction
                                      :name "+1" :count 1 :users nil))
                   (r2 (make-instance 'slack-reaction
                                      :name "heart" :count 3 :users nil)))
              (oset msg reactions (list r1 r2))
              (slack-buffer-insert
               (make-instance 'slack-stars-buffer :team-id (oref team id))
               msg)
              (goto-char (point-min))
              (should (search-forward "\U0001F44D" nil t))
              (goto-char (point-min))
              (should (search-forward "\u2764" nil t))))
        (slack-test--unregister-team team)))))

;;; ---- Saved file items ----

(ert-deftest slack-test-stars-buffer-inserts-file-items ()
  "File-type saved items render instead of being silently dropped."
  (slack-test-setup
    (slack-test--register-team team)
    (unwind-protect
        (slack-test--with-slack-buffer-mode
          (let* ((file (slack-file-create
                        (list :id "F11111"
                              :name "report.pdf"
                              :title "report.pdf"
                              :mimetype "application/pdf"
                              :created 1710000000
                              :timestamp 1710000000)))
                 (item (make-instance 'slack-star-item
                                      :item-id "F11111"
                                      :item-type "file"
                                      :ts "1710000000.000300"
                                      :file file)))
            (slack-stars--insert-items
             (make-instance 'slack-stars-buffer :team-id (oref team id))
             (list item))
            (let ((props (slack-test--text-properties-at-ts
                          "1710000000.000300")))
              (should props)
              (should (string= "F11111" (plist-get props 'file-id))))))
      (slack-test--unregister-team team))))

;;; ---- File-list page state rendering ----

(ert-deftest slack-test-stars-history-does-not-mark-unread ()
  "Saved messages, files, and placeholders do not announce new activity."
  (slack-test-setup
    (slack-test--register-team team)
    (unwind-protect
        (let ((tracking-buffers nil)
              (tracking-mode-line-buffers nil))
          (slack-test--with-slack-buffer-mode
            (let* ((message (slack-test--make-message
                             "1710000000.000100" "Saved history"))
                   (file (slack-test--make-file "F11111" 1710000000))
                   (items (list
                           (make-instance 'slack-star-item :item-id channel-id
                                          :ts "1710000000.000100")
                           (make-instance 'slack-star-item :item-id "F11111"
                                          :item-type "file" :file file
                                          :ts "1710000000.000200")
                           (make-instance 'slack-star-item :item-id channel-id
                                          :ts "1710000000.000300"))))
              (slack-room-set-messages channel (list message) team)
              (slack-stars--insert-items
               (make-instance 'slack-stars-buffer :team-id (oref team id))
               items "Saved message unavailable.")
              (should-not (member (buffer-name) tracking-buffers))
              (dolist (item items)
                (should (slack-test--find-ts-position (oref item ts)))))))
      (slack-test--unregister-team team))))

(defun slack-test--make-file (id created)
  "Create a file-list fixture identified by ID and CREATED."
  (slack-file-create
   (list :id id
         :created created
         :name (concat id ".txt")
         :title (concat "File " id)
         :filetype "text"
         :mimetype "text/plain"
         :user "U11111"
         :preview ""
         :permalink ""
         :public t
         :username ""
         :channels nil
         :groups nil
         :ims nil
         :timestamp created)))

(ert-deftest slack-test-file-list-render-distinguishes-loading-empty-and-error ()
  "File-list rendering shows empty only for a successfully ready empty page."
  (slack-test-setup
    (slack-test--register-team team)
    (let* ((state (slack-team-page-state team 'file-list))
           (object (slack-create-file-list-buffer 0 0 team))
           (buffer (slack-buffer-buffer object))
           generation)
      (unwind-protect
          (with-current-buffer buffer
            (setq generation (slack-page-state-begin state))
            (slack-file-list-buffer-render-page-state object state)
            (should (save-excursion
                      (goto-char (point-min))
                      (search-forward "Loading Slack data" nil t)))
            (should-not (save-excursion
                          (goto-char (point-min))
                          (search-forward "(no files)" nil t)))
            (slack-page-state-commit
             state generation '(:files nil :page 1 :pages 1) nil nil)
            (slack-file-list-buffer-render-page-state object state)
            (should (save-excursion
                      (goto-char (point-min))
                      (search-forward "(no files)" nil t)))
            (should-not (save-excursion
                          (goto-char (point-min))
                          (search-forward "Loading Slack data" nil t)))
            (setq generation (slack-page-state-begin state t))
            (slack-page-state-fail state generation "offline")
            (slack-file-list-buffer-render-page-state object state)
            (should (save-excursion
                      (goto-char (point-min))
                      (search-forward "Slack request failed" nil t)))
            (should-not (save-excursion
                          (goto-char (point-min))
                          (search-forward "(no files)" nil t))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (slack-test--unregister-team team)))))

(ert-deftest slack-test-file-list-render-copies-page-metadata-and-files ()
  "File-list rendering copies durable page metadata and displays its files."
  (slack-test-setup
    (slack-test--register-team team)
    (let* ((first (slack-test--make-file "F1" 200))
           (second (slack-test--make-file "F2" 100))
           (state (slack-team-page-state team 'file-list))
           (object (slack-create-file-list-buffer 0 0 team))
           (buffer (slack-buffer-buffer object)))
      (slack-page-state-store
       state (list :files (list second first) :page 2 :pages 3) 3 t)
      (unwind-protect
          (with-current-buffer buffer
            (slack-file-list-buffer-render-page-state object state)
            (should (= 2 (oref object page)))
            (should (= 3 (oref object pages)))
            (goto-char (point-min))
            (should (search-forward "File F2" nil t))
            (goto-char (point-min))
            (should (search-forward "File F1" nil t))
            (goto-char (point-min))
            (should (search-forward "(load more)" nil t)))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (slack-test--unregister-team team)))))

(ert-deftest slack-test-file-list-render-defers-lui-hooks-once ()
  "A file-list redraw runs each Lui output hook once."
  (slack-test-setup
    (slack-test--register-team team)
    (let* ((file (slack-test--make-file "F1" 100))
           (state (slack-team-page-state team 'file-list))
           (object (slack-create-file-list-buffer 0 0 team))
           (buffer (slack-buffer-buffer object))
           (pre-count 0)
           (post-count 0))
      (slack-page-state-store
       state (list :files (list file) :page 1 :pages 1) nil nil)
      (unwind-protect
          (with-current-buffer buffer
            (add-hook 'lui-pre-output-hook
                      (lambda () (cl-incf pre-count)) nil t)
            (add-hook 'lui-post-output-hook
                      (lambda () (cl-incf post-count)) nil t)
            (slack-file-list-buffer-render-page-state object state)
            (should (= 1 pre-count))
            (should (= 1 post-count)))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (slack-test--unregister-team team)))))

;;; ---- Room history state rendering ----

(ert-deftest slack-test-message-buffer-render-history-preserves-input-and-point ()
  "A room history redraw leaves the Lui prompt, draft, and draft point intact."
  (slack-test-setup
    (slack-test--register-team team)
    (oset team mark-as-read-immediately nil)
    (let* ((message (slack-test--make-message "1.000" "history text"))
           (state (oref channel history-state))
           (object (slack-create-message-buffer channel "" team))
           buffer
           (mark-count 0))
      (slack-room-set-messages channel (list message) team)
      (slack-page-state-store state (list message) "cursor-1" t)
      (unwind-protect
          (cl-letf (((symbol-function 'slack-buffer-update-mark-request)
                     (lambda (&rest _args) (cl-incf mark-count))))
            (setq buffer (slack-buffer-buffer object))
            (setq mark-count 0)
            (with-current-buffer buffer
              (goto-char (point-max))
              (insert "draft reply")
              (backward-char 5)
              (let ((draft-offset (- (point) (marker-position lui-input-marker)))
                    (prompt (buffer-substring-no-properties
                             (marker-position lui-output-marker)
                             (marker-position lui-input-marker))))
                (slack-message-buffer-render-history-state object state)
                (should (equal "draft reply"
                               (buffer-substring-no-properties
                                (marker-position lui-input-marker)
                                (point-max))))
                (should (= draft-offset
                           (- (point) (marker-position lui-input-marker))))
                (should (equal prompt
                               (buffer-substring-no-properties
                                (marker-position lui-output-marker)
                                (marker-position lui-input-marker))))
                (should (save-excursion
                          (goto-char (point-min))
                          (search-forward "(load more)" nil t)))
                (should (equal "cursor-1" (oref object cursor)))
                (should (= 0 mark-count)))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (slack-test--unregister-team team)))))

(ert-deftest slack-test-message-buffer-render-history-preserves-message-point ()
  "A room history redraw keeps point on the same message timestamp."
  (slack-test-setup
    (slack-test--register-team team)
    (oset team mark-as-read-immediately nil)
    (let* ((first (slack-test--make-message "1.000" "first"))
           (second (slack-test--make-message "2.000" "second"))
           (state (oref channel history-state))
           (object (slack-create-message-buffer channel "" team))
           buffer)
      (slack-room-set-messages channel (list first second) team)
      (slack-page-state-store state (list first second) "" nil)
      (unwind-protect
          (progn
            (setq buffer (slack-buffer-buffer object))
            (with-current-buffer buffer
              (should (slack-buffer-goto "2.000"))
              (oset second text "second hydrated")
              (slack-message-buffer-render-history-state object state)
              (should (equal "2.000" (get-text-property (point) 'ts)))
              (should (save-excursion
                        (goto-char (point-min))
                        (search-forward "second hydrated" nil t)))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (slack-test--unregister-team team)))))

(ert-deftest slack-test-message-buffer-render-history-defers-lui-hooks-once ()
  "A room history batch runs each Lui output hook once."
  (slack-test-setup
    (slack-test--register-team team)
    (oset team mark-as-read-immediately nil)
    (let* ((first (slack-test--make-message "1.000" "first"))
           (second (slack-test--make-message "2.000" "second"))
           (state (oref channel history-state))
           (object (slack-create-message-buffer channel "" team))
           buffer
           (pre-count 0)
           (post-count 0))
      (slack-room-set-messages channel (list first second) team)
      (slack-page-state-store state (list first second) "" nil)
      (unwind-protect
          (progn
            (setq buffer (slack-buffer-buffer object))
            (with-current-buffer buffer
              (add-hook 'lui-pre-output-hook
                        (lambda () (cl-incf pre-count)) nil t)
              (add-hook 'lui-post-output-hook
                        (lambda () (cl-incf post-count)) nil t)
              (slack-message-buffer-render-history-state object state)
              (should (= 1 pre-count))
              (should (= 1 post-count))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (slack-test--unregister-team team)))))

(ert-deftest slack-test-message-buffer-render-history-appends-page-status ()
  "A room history redraw appends the shared loading or failure status row."
  (slack-test-setup
    (slack-test--register-team team)
    (oset team mark-as-read-immediately nil)
    (let* ((message (slack-test--make-message "1.000" "cached"))
           (state (oref channel history-state))
           (object (slack-create-message-buffer channel "" team))
           buffer)
      (slack-room-set-messages channel (list message) team)
      (slack-page-state-store state (list message) "" nil)
      (slack-page-state-begin state t)
      (unwind-protect
          (progn
            (setq buffer (slack-buffer-buffer object))
            (with-current-buffer buffer
              (slack-message-buffer-render-history-state object state)
              (should (save-excursion
                        (goto-char (point-min))
                        (search-forward "Refreshing Slack data" nil t)))
              (should-not (save-excursion
                            (goto-char (point-min))
                            (search-forward "(load more)" nil t)))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (slack-test--unregister-team team)))))

(ert-deftest slack-test-message-buffer-render-history-shows-ready-empty-room ()
  "An empty room says so only after supplemental hydration is ready."
  (slack-test-setup
    (slack-test--register-team team)
    (oset team mark-as-read-immediately nil)
    (let* ((state (oref channel history-state))
           (generation (slack-page-state-begin state))
           (object (slack-create-message-buffer channel "cursor-1" team))
           buffer)
      (slack-page-state-commit state generation nil "cursor-1" t t)
      (unwind-protect
          (progn
            (setq buffer (slack-buffer-buffer object))
            (with-current-buffer buffer
              (slack-message-buffer-render-history-state object state)
              (should-not (save-excursion
                            (goto-char (point-min))
                            (search-forward "(no messages)" nil t)))
              (slack-page-state-ready state generation)
              (slack-message-buffer-render-history-state object state)
              (should (save-excursion
                        (goto-char (point-min))
                        (search-forward "(no messages)" nil t)))
              (should (save-excursion
                        (goto-char (point-min))
                        (search-forward "(load more)" nil t)))
              (should-not (save-excursion
                            (goto-char (point-min))
                            (search-forward "Loading Slack data" nil t)))
              (should-not (save-excursion
                            (goto-char (point-min))
                            (search-forward "Slack request failed" nil t)))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (slack-test--unregister-team team)))))

;;; ---- Thread page-state rendering ----

(ert-deftest slack-test-thread-page-state-is-stable-by-room-and-thread ()
  (slack-test-setup
    (let ((thread-ts "1.000"))
      (should (equal (list 'thread channel-id thread-ts)
                     (slack-thread-page-key channel thread-ts)))
      (should (eq (slack-thread-page-state channel team thread-ts)
                  (slack-thread-page-state channel team thread-ts))))))

(ert-deftest slack-test-thread-first-render-includes-cached-replies ()
  (slack-test-setup
    (slack-test--register-team team)
    (let* ((thread-ts "1.000")
           (parent (slack-test--make-message
                    thread-ts "cached parent" nil channel-id thread-ts))
           (reply (slack-test--make-message
                   "2.000" "cached reply" nil channel-id thread-ts))
           (slack-buffer-function #'ignore)
           object
           buffer)
      (slack-room-set-messages channel (list parent reply) team)
      (slack-message-set-replies channel thread-ts (list parent reply))
      (unwind-protect
          (cl-letf (((symbol-function 'slack-thread-replies) #'ignore))
            (slack-thread-show-messages parent channel team)
            (setq object (slack-buffer-find
                          'slack-thread-message-buffer team channel thread-ts)
                  buffer (and object (oref object buf)))
            (should (buffer-live-p buffer))
            (should (with-current-buffer buffer
                      (save-excursion
                        (goto-char (point-min))
                        (search-forward "cached reply" nil t))))
            (should (with-current-buffer buffer
                      (save-excursion
                        (goto-char (point-min))
                        (search-forward "Loading Slack data" nil t)))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (slack-test--unregister-team team)))))

(ert-deftest slack-test-search-page-render-replaces-results-and-tail ()
  (slack-test-setup
    (let* ((file (make-instance 'slack-file
                                :id "F1"
                                :created 1
                                :title "rendered search file"
                                :mimetype "text/plain"
                                :user user-id
                                :mode "hosted"))
           (pagination (make-instance 'slack-search-pagination
                                      :total_count 1
                                      :page 1
                                      :per_page 1
                                      :page_count 2
                                      :first 1
                                      :last 1))
           (result (make-instance 'slack-file-search-result
                                  :query "needle"
                                  :sort "timestamp"
                                  :sort-dir "desc"
                                  :total 1
                                  :matches (list file)
                                  :pagination pagination))
           (state (slack-team-page-state
                   team '(search file "needle" "timestamp" "desc")))
           (object (slack-create-search-result-buffer result team))
           emacs-buffer)
      (slack-page-state-store state result 2 t)
      (unwind-protect
          (progn
            (setq emacs-buffer (slack-buffer-buffer object))
            (with-current-buffer emacs-buffer
              (slack-search-result-buffer-render-page-state object state)
              (goto-char (point-min))
              (should (search-forward "rendered search file" nil t))
              (goto-char (point-min))
              (should (search-forward "(load more)" nil t)))
            (let ((empty (make-instance
                          'slack-file-search-result
                          :query "needle"
                          :sort "timestamp"
                          :sort-dir "desc"
                          :total 0
                          :matches nil
                          :pagination (slack-search-empty-pagination))))
              (slack-page-state-store state empty nil nil)
              (with-current-buffer emacs-buffer
                (slack-search-result-buffer-render-page-state object state)
                (goto-char (point-min))
                (should-not (search-forward "rendered search file" nil t))
                (goto-char (point-min))
                (should (search-forward "(no more messages)" nil t)))))
        (when (buffer-live-p emacs-buffer)
          (kill-buffer emacs-buffer))))))

(ert-deftest slack-test-file-search-page-renders-missing-author-as-empty ()
  (slack-test-setup
    (let* ((file (make-instance 'slack-file
                                :id "F-missing-user"
                                :created 1
                                :title "uncached author result"
                                :mimetype "text/plain"
                                :user "U-missing"
                                :mode "hosted"))
           (result (make-instance 'slack-file-search-result
                                  :query "needle"
                                  :sort "timestamp"
                                  :sort-dir "desc"
                                  :total 1
                                  :matches (list file)
                                  :pagination
                                  (slack-search-empty-pagination)))
           (state (slack-team-page-state
                   team '(search file "needle" "timestamp" "desc")))
           (object (slack-create-search-result-buffer result team))
           emacs-buffer)
      (slack-page-state-store state result nil nil)
      (unwind-protect
          (progn
            (setq emacs-buffer (slack-buffer-buffer object))
            (with-current-buffer emacs-buffer
              (should
               (string-match-p
                "\n text/plain\\'"
                (substring-no-properties
                 (slack-buffer-file-search-result-to-string object file))))
              (slack-search-result-buffer-render-page-state object state)
              (goto-char (point-min))
              (should (search-forward "uncached author result" nil t))
              (goto-char (point-min))
              (should-not (search-forward "nil text/plain" nil t))))
        (when (buffer-live-p emacs-buffer)
          (kill-buffer emacs-buffer))))))

(ert-deftest slack-test-scheduled-messages-page-render-replaces-output ()
  (slack-test-setup
    (slack-test--register-team team)
    (let* ((message (make-instance 'slack-scheduled-message
                                   :draft-id "D1"
                                   :channel-id channel-id
                                   :post-at 10
                                   :last-updated-ts "10.001"
                                   :text "scheduled body"))
           (state (slack-team-page-state team 'scheduled-messages))
           (object (slack-create-scheduled-messages-buffer team))
           emacs-buffer)
      (slack-page-state-store state (list message) nil nil)
      (unwind-protect
          (progn
            (setq emacs-buffer (slack-buffer-buffer object))
            (with-current-buffer emacs-buffer
              (slack-scheduled-messages-buffer-render-page-state object state)
              (goto-char (point-min))
              (should (search-forward "scheduled body" nil t)))
            (slack-page-state-store state nil nil nil)
            (with-current-buffer emacs-buffer
              (slack-scheduled-messages-buffer-render-page-state object state)
              (goto-char (point-min))
              (should-not (search-forward "scheduled body" nil t))
              (goto-char (point-min))
              (should (search-forward "(No scheduled messages.)" nil t))))
        (when (buffer-live-p emacs-buffer)
          (kill-buffer emacs-buffer))
        (slack-test--unregister-team team)))))

(ert-deftest slack-test-pinned-items-page-render-replaces-primary-with-empty ()
  (slack-test-setup
    (slack-test--register-team team)
    (let* ((state (slack-team-page-state team (list 'pins channel-id)))
           (generation (slack-page-state-begin state))
           (item (slack-pinned-item-create
                  (list :type "message"
                        :message (list :type "message"
                                       :user user-id
                                       :ts "1.000"
                                       :text "rendered pin"))
                  channel team))
           (object (slack-create-pinned-items-buffer channel team))
           buffer)
      (unwind-protect
          (progn
            (setq buffer (slack-buffer-buffer object))
            (with-current-buffer buffer
              (slack-pinned-items-buffer-render-page-state object state)
              (goto-char (point-min))
              (should (search-forward "Loading Slack data" nil t))
              (should-not (search-forward "No Pinned Items" nil t)))
            (slack-page-state-commit state generation (list item) nil nil t)
            (with-current-buffer buffer
              (slack-pinned-items-buffer-render-page-state object state)
              (goto-char (point-min))
              (should (search-forward "rendered pin" nil t)))
            (slack-page-state-store state nil nil nil)
            (with-current-buffer buffer
              (slack-pinned-items-buffer-render-page-state object state)
              (goto-char (point-min))
              (should (search-forward "No Pinned Items" nil t))
              (goto-char (point-min))
              (should-not (search-forward "rendered pin" nil t))))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))
        (slack-test--unregister-team team)))))

(ert-deftest slack-test-channel-bookmarks-page-render-replaces-shell-with-empty ()
  (slack-test-setup
    (slack-test--register-team team)
    (let* ((state (slack-team-page-state
                   team (list 'channel-bookmarks channel-id)))
           (generation (slack-page-state-begin state))
           (object (slack-create-channel-bookmarks-buffer
                    channel-id team))
           buffer)
      (unwind-protect
          (progn
            (setq buffer (slack-buffer-buffer object))
            (with-current-buffer buffer
              (slack-channel-bookmarks-buffer-render-page-state object state)
              (goto-char (point-min))
              (should (search-forward "Loading Slack data" nil t)))
            (slack-page-state-commit state generation nil nil nil)
            (with-current-buffer buffer
              (slack-channel-bookmarks-buffer-render-page-state object state)
              (goto-char (point-min))
              (should (search-forward "(No bookmarks.)" nil t))
              (goto-char (point-min))
              (should-not (search-forward "Loading Slack data" nil t))))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))
        (slack-test--unregister-team team)))))

;;; ---- Remote dialog page-state rendering ----

(ert-deftest slack-test-dialog-page-state-renders-shell-schema-and-failure ()
  "Dialog rendering distinguishes loading, loaded, and stale failure states."
  (slack-test-setup
    (oset team name "TestTeam")
    (slack-test--register-team team)
    (let* ((key (list 'dialog "D1"))
           (state (slack-team-page-state team key))
           (dialog (slack-dialog-create
                    (list :title "Rendered"
                          :callback_id "callback"
                          :elements nil)))
           (object (slack-create-dialog-buffer "D1" nil team))
           buffer)
      (unwind-protect
          (progn
            (setq buffer (slack-buffer-buffer object))
            (slack-page-state-begin state)
            (with-current-buffer buffer
              (slack-dialog-buffer-render-page-state object state)
              (should (string-match-p
                       "Loading Slack data"
                       (buffer-substring-no-properties
                        (point-min) (point-max)))))
            (slack-page-state-commit
             state (slack-page-state-generation state) dialog nil nil)
            (with-current-buffer buffer
              (slack-dialog-buffer-render-page-state object state)
              (let ((text (buffer-substring-no-properties
                           (point-min) (point-max))))
                (should (string-match-p "Rendered" text))
                (should (string-match-p "Cancel" text))
                (should (string-match-p "Submit" text))))
            (let ((generation (slack-page-state-begin state t)))
              (slack-page-state-fail state generation "offline"))
            (with-current-buffer buffer
              (slack-dialog-buffer-render-page-state object state)
              (let ((text (buffer-substring-no-properties
                           (point-min) (point-max))))
                (should (string-match-p "Rendered" text))
                (should (string-match-p "Retry" text)))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (slack-test--unregister-team team)))))

;;; ---- Runner ----

(ert-deftest slack-test-file-detail-page-render-transitions-from-shell-to-file ()
  (slack-test-setup
    (slack-test--register-team team)
    (let* ((state (slack-team-page-state team '(file-info "F11111")))
           (generation (slack-page-state-begin state))
           (file (slack-file-create
                  (list :id "F11111" :created 1710000000
                        :name "Rendered detail" :title "Rendered detail"
                        :size 1000 :public :json-false :filetype "text"
                        :mimetype "text/plain" :pretty_type "Plain Text"
                        :user user-id :preview "" :permalink ""
                        :username "TestUser" :url_private ""
                        :url_private_download "")))
           (object (slack-create-file-info-buffer team "F11111"))
           buffer)
      (unwind-protect
          (progn
            (setq buffer (slack-buffer-buffer object))
            (with-current-buffer buffer
              (slack-file-info-buffer-render-page-state object state)
              (goto-char (point-min))
              (should (search-forward "Loading Slack data" nil t)))
            (slack-page-state-commit state generation file nil nil)
            (with-current-buffer buffer
              (slack-file-info-buffer-render-page-state object state)
              (goto-char (point-min))
              (should (search-forward "Rendered detail" nil t))
              (goto-char (point-min))
              (should-not (search-forward "Loading Slack data" nil t))))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))
        (slack-test--unregister-team team)))))

(ert-deftest slack-test-apply-message-keymap-uses-buffer-local-map ()
  "Message keymap application honors `slack-buffer-message-keymap'."
  (with-temp-buffer
    (let ((str (slack-buffer--apply-message-keymap (copy-sequence "hello"))))
      (should (eq (get-text-property 0 'keymap str) slack-message-keymap))))
  (with-temp-buffer
    (let ((local-map (make-sparse-keymap)))
      (setq-local slack-buffer-message-keymap local-map)
      (let ((str (slack-buffer--apply-message-keymap (copy-sequence "hello"))))
        (should (eq (get-text-property 0 'keymap str) local-map))))))

(ert-deftest slack-test-apply-message-keymap-preserves-inner-keymaps ()
  "Inner bindings take precedence while message commands remain available."
  (with-temp-buffer
    (let ((inner (make-sparse-keymap))
          (str (copy-sequence "abcdef")))
      (define-key inner (kbd "RET") #'push-button)
      (put-text-property 2 4 'keymap inner str)
      (setq-local slack-buffer-message-keymap
                  (make-composed-keymap nil slack-message-keymap))
      (slack-buffer--apply-message-keymap str)
      (let ((map (get-text-property 2 'keymap str)))
        (should (eq (lookup-key map (kbd "RET")) #'push-button))
        (dolist (key '("r" "s" "e" "!"))
          (should (eq (lookup-key map key)
                      (lookup-key slack-message-keymap key))))
        (slack-buffer--apply-message-keymap str)
        (should (eq map (get-text-property 2 'keymap str)))
        (should-not (keymap-parent inner)))
      (should (eq (get-text-property 0 'keymap str)
                  slack-buffer-message-keymap))
      (should (eq (get-text-property 4 'keymap str)
                  slack-buffer-message-keymap)))))

(ert-deftest slack-test-mode-specific-message-keymaps-inherit ()
  "Per-mode message keymaps inherit from `slack-message-keymap'."
  (dolist (map (list slack-message-buffer-message-keymap
                     slack-thread-message-buffer-message-keymap
                     slack-activity-feed-buffer-message-keymap))
    (should (eq (keymap-parent map) slack-message-keymap))))

(ert-deftest slack-test-rendered-message-key-dispatch ()
  "Message keys survive buttons and formatting, but leave input editable."
  (dolist (mode '(slack-stars-buffer-mode slack-message-buffer-mode
                 slack-thread-message-buffer-mode slack-activity-feed-buffer-mode
                 slack-search-result-buffer-mode slack-pinned-items-buffer-mode))
    (dolist (deferred '(nil t))
      (slack-test--with-slack-buffer-mode
        (let ((change-major-mode-hook nil))
          (funcall mode))
        (setq-local slack-buffer-message-keymap
                    (make-composed-keymap nil slack-message-keymap))
        (define-key slack-buffer-message-keymap "r" #'slack-message-add-reaction)
        (let ((body (concat "body "
                            (propertize "reaction" 'keymap slack-reaction-keymap)
                            " <https://example.com|link>"))
              (lui-time-stamp-position 'left)
              (lui-time-stamp-format "[%H:%M] "))
          (if deferred
              (slack-buffer-with-deferred-hooks
                (lui-insert-with-text-properties body 'ts "1710000000.000100"))
            (lui-insert-with-text-properties body 'ts "1710000000.000100")))
        (goto-char (point-min))
        (while (< (point) lui-output-marker)
          (when (get-text-property (point) 'ts)
            (dolist (key '("r" "s" "e" "!"))
              (should (eq (key-binding key)
                          (lookup-key slack-buffer-message-keymap key)))))
          (forward-char))
        (goto-char (point-min))
        (search-forward "reaction")
        (backward-char)
        (should (eq (key-binding (kbd "RET")) #'slack-reaction-toggle))
        (search-forward "link")
        (backward-char)
        (should (eq (key-binding (kbd "RET")) #'push-button))
        (should (eq (key-binding "w") #'slack-kill-button-url))
        (goto-char (point-max))
        (should (eq (key-binding "r") #'self-insert-command))))))

(ert-deftest slack-test-unread-and-subscription-key-dispatch ()
  "Moving point must not turn unread filtering into subscription changes."
  (dolist (mode '(slack-activity-feed-buffer-mode slack-message-buffer-mode
                 slack-thread-message-buffer-mode slack-all-threads-buffer-mode))
    (slack-test--with-slack-buffer-mode
      (let ((change-major-mode-hook nil))
        (funcall mode))
      (let ((lui-time-stamp-position 'left)
            (lui-time-stamp-format "[%H:%M] "))
        (lui-insert-with-text-properties
         (concat "body " (propertize "reaction" 'keymap slack-reaction-keymap)
                 " <https://example.com|link>")
         'ts "1710000000.000100"))
      (goto-char (point-min))
      (while (< (point) lui-output-marker)
        (when (get-text-property (point) 'ts)
          (should (eq (key-binding "U")
                      (if (eq mode 'slack-all-threads-buffer-mode)
                          #'slack-all-threads-unfollow-at-point
                        #'slack-thread-toggle-subscription))))
        (if (eq mode 'slack-activity-feed-buffer-mode)
            (should (eq (key-binding "u") #'slack-activity-feed-toggle-unread))
          (should-not (eq (key-binding "u") #'slack-thread-toggle-subscription)))
        (forward-char))
      (goto-char (point-max))
      (should (eq (key-binding "U")
                  (if (eq mode 'slack-all-threads-buffer-mode)
                      #'slack-all-threads-unfollow-at-point
                    #'self-insert-command)))
      (should (eq (key-binding "u")
                  (if (eq mode 'slack-activity-feed-buffer-mode)
                      #'slack-activity-feed-toggle-unread
                    #'self-insert-command))))))

(ert-deftest slack-test-feed-buffer-commands-do-not-conflict-with-messages ()
  "Feed buffer commands retain their meanings on message text."
  (dolist (maps (list (cons slack-activity-feed-buffer-mode-map
                           slack-activity-feed-buffer-message-keymap)
                     (cons slack-all-threads-buffer-mode-map
                           slack-all-threads-buffer-message-keymap)))
    (map-keymap
     (lambda (event command)
       (when (commandp command)
         (let ((message-command (lookup-key (cdr maps) (vector event))))
           (should (or (null message-command) (eq message-command command))))))
     (car maps))))

(ert-deftest slack-test-activity-feed-erase-bullet-below-blank-body-line ()
  "Erasing the unread bullet works from below a blank line in the body."
  (with-temp-buffer
    (insert "● #media\n")
    (let ((body-start (point)))
      (insert "Summary\n\nSecond paragraph\n")
      (put-text-property body-start (point) 'ts "1790784136.977899"))
    (insert "\n")
    (goto-char (point-min))
    (search-forward "Second")
    (slack-activity-feed--erase-unread-bullet)
    (goto-char (point-min))
    (should (looking-at-p "  #media"))))

(provide 'test-buffer-rendering)
;;; test-buffer-rendering.el ends here
