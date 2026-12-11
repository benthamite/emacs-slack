;;; test-suite.el --- comprehensive emacs-slack tests  -*- lexical-binding: t; -*-

;; Tests for modules not covered by run-test.el: message creation dispatch,
;; room message storage, reaction operations, counts system, room finding,
;; team room management, utility functions, rate limiting, and permalink
;; round-trips.

(require 'ert)
;; Before anything else: no test may open a browser, reach the network
;; or read the Keychain (see `slack-test-guard.el').
(load (expand-file-name "slack-test-guard"
                        (file-name-directory
                         (or load-file-name buffer-file-name)))
      nil t)
(require 'slack-team)
(require 'slack-channel)
(require 'slack-group)
(require 'slack-im)
(require 'slack-room)
(require 'slack-room-buffer)
(require 'slack-message-edit-buffer)
(require 'slack-message-share-buffer)
(require 'slack-usergroup)
(require 'slack-message)
(require 'slack-user-message)
(require 'slack-bot-message)
(require 'slack-create-message)
(require 'slack-star)
(require 'slack-stars-buffer)
(require 'slack-attachment)
(require 'slack-reaction)
(require 'slack-counts)
(require 'slack-util)
(require 'slack-request)
(require 'slack-user)

(defvar slack-channel-button-keymap nil)
(defvar slack-before-quit-hook nil)

(declare-function slack-register-team "slack")
(declare-function slack-stop "slack")

(defmacro slack-test-setup (&rest body)
  (declare (indent 0) (debug t))
  `(let* ((channel-id "C11111")
          (channel-name "TestChannel")
          (channel (make-instance 'slack-channel
                                  :id channel-id
                                  :name channel-name))
          (group-id "G22222")
          (group-name "TestGroup")
          (group (make-instance 'slack-group
                                :id group-id
                                :name group-name))
          (im-id "D33333")
          (im-user-id "U22222")
          (im (make-instance 'slack-im
                             :id im-id
                             :user im-user-id))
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
                               :self-id "U38383838"
                               :channels (let ((h (make-hash-table :test 'equal)))
                                           (puthash channel-id channel h)
                                           h)
                               :groups (let ((h (make-hash-table :test 'equal)))
                                          (puthash group-id group h)
                                          h)
                               :ims (let ((h (make-hash-table :test 'equal)))
                                       (puthash im-id im h)
                                       h)
                               :users (let ((h (make-hash-table :test 'equal)))
                                        (puthash (plist-get user :id)
                                                 user h)
                                        h)
                               :usergroups (list usergroup))))
     ,@body))

(ert-deftest slack-test-buffer-ts-property-navigation-preserves-positions ()
  (with-temp-buffer
    (insert (propertize "aaaaa" 'ts "1"))
    (insert "---")
    (insert (propertize "bbbbb" 'ts "2"))
    (let ((max (point-max)))
      (should (= 9 (slack-buffer-ts-eq 1 max "2")))
      (should (= 13 (slack-buffer-ts-eq max 1 "2")))
      (should (= 3 (slack-buffer-ts-eq 3 max "1")))
      (should (= 11 (slack-buffer-ts-eq 11 1 "2")))
      (should (= 9 (slack-buffer-next-point 1 max "1")))
      (should (= 5 (slack-buffer-prev-point max 1 "2")))
      (should (= 5 (slack-buffer-ts-eq 9 1 "1")))
      (should (= 5 (slack-buffer-prev-point 9 1 "2")))
      (should-not (slack-buffer-ts-eq 1 max "missing"))
      (should-not (slack-buffer-next-point 9 13 "2"))
      (should-not (slack-buffer-prev-point 5 1 "1")))))

(ert-deftest slack-test-buffer-ts-search-cost-follows-property-runs ()
  (with-temp-buffer
    (dotimes (index 100)
      (insert (propertize (make-string 1000 ?x)
                          'ts (number-to-string index))))
    (let ((calls 0)
          (original (symbol-function 'get-text-property)))
      (cl-letf (((symbol-function 'get-text-property)
                 (lambda (&rest args)
                   (cl-incf calls)
                   (apply original args))))
        (should (slack-buffer-ts-eq
                 (point-min) (point-max) "99"))
        (should (< calls 250))))))

(ert-deftest slack-test-buffer-ts-navigation-in-one-character-buffer ()
  (with-temp-buffer
    (insert (propertize "x" 'ts "1"))
    (should (= 1 (slack-buffer-ts-eq (point-min) (point-max) "1")))
    (should (= 1 (slack-buffer-ts-eq (point-max) (point-min) "1")))
    (should (= 1 (slack-buffer-next-point (point-min) (point-max) "0")))
    (should (= 1 (slack-buffer-prev-point (point-max) (point-min) "2")))))

(ert-deftest slack-test-buffer-ts-navigation-with-equal-boundaries ()
  (with-temp-buffer
    (insert (propertize "aa" 'ts "1"))
    (insert (propertize "bb" 'ts "2"))
    (should (= 2 (slack-buffer-ts-eq 2 2 "1")))
    (should (= 3 (slack-buffer-next-point 3 3 "1")))
    (should (= 2 (slack-buffer-prev-point 2 2 "2")))
    (should-not (slack-buffer-ts-eq (point-max) (point-max) "2"))))

(ert-deftest slack-test-buffer-ts-navigation-from-point-max ()
  (with-temp-buffer
    (insert (propertize "aa" 'ts "1"))
    (should (= 2 (slack-buffer-ts-eq (point-max) (point-min) "1")))
    (should (= 2 (slack-buffer-prev-point (point-max) (point-min) "2")))
    (should-not
     (slack-buffer-next-point (point-max) (point-max) "0"))))

(ert-deftest slack-test-buffer-ts-navigation-in-unpropertized-buffer ()
  (with-temp-buffer
    (insert "plain")
    (should-not
     (slack-buffer-ts-eq (point-min) (point-max) "1"))
    (should-not
     (slack-buffer-ts-eq (point-max) (point-min) "1"))
    (should-not
     (slack-buffer-next-point (point-min) (point-max) "0"))
    (should-not
     (slack-buffer-prev-point (point-max) (point-min) "2"))))

(ert-deftest slack-test-buffer-ts-navigation-across-adjacent-equal-values ()
  (with-temp-buffer
    (insert (propertize "aa" 'ts "1" 'side 'left))
    (insert (propertize "bb" 'ts "1" 'side 'right))
    (should (= 1 (slack-buffer-ts-eq (point-min) (point-max) "1")))
    (should (= 4 (slack-buffer-ts-eq (point-max) (point-min) "1")))
    (should (= 3 (slack-buffer-ts-eq 3 (point-max) "1")))
    (should (= 2 (slack-buffer-ts-eq 2 (point-min) "1")))))

(ert-deftest slack-test-buffer-ts-navigation-rejects-oversized-forward-end ()
  (with-temp-buffer
    (insert (propertize "x" 'ts "1"))
    (dolist (function '(slack-buffer-next-point slack-buffer-ts-eq))
      (let ((after (1+ (point-max)))
            (calls 0)
            (original (symbol-function 'next-single-property-change)))
        (cl-letf (((symbol-function 'next-single-property-change)
                   (lambda (&rest args)
                     (cl-incf calls)
                     (when (> calls 1)
                       (error "Repeated terminal property boundary"))
                     (apply original args))))
          (should
           (equal (list 'args-out-of-range after after)
                  (should-error
                   (funcall function (point-min) after "missing")
                   :type 'args-out-of-range))))))))

(ert-deftest slack-test-buffer-ts-navigation-preserves-nil-bound-errors ()
  (with-temp-buffer
    (insert (propertize "x" 'ts "1"))
    (should-error
     (slack-buffer-next-point nil (point-max) "missing")
     :type 'wrong-type-argument)
    (should-error
     (slack-buffer-next-point (point-min) nil "missing")
     :type 'wrong-type-argument)
    (should-error
     (slack-buffer-prev-point nil (point-min) "missing")
     :type 'wrong-type-argument)
    (should-error
     (slack-buffer-prev-point (point-max) nil "missing")
     :type 'wrong-type-argument)
    (should-not (slack-buffer-ts-eq nil (point-max) "1"))
    (should-not (slack-buffer-ts-eq (point-min) nil "1"))))

(ert-deftest slack-test-buffer-ts-navigation-rejects-out-of-range-bounds ()
  (with-temp-buffer
    (insert (propertize "x" 'ts "1"))
    (let ((before (1- (point-min)))
          (after (1+ (point-max))))
      (should
       (equal (list 'args-out-of-range before before)
              (should-error
               (slack-buffer-next-point before (point-max) "missing")
               :type 'args-out-of-range)))
      (should
       (equal (list 'args-out-of-range after after)
              (should-error
               (slack-buffer-ts-eq after (point-min) "missing")
               :type 'args-out-of-range)))))
  (with-temp-buffer
    (insert "x")
    (let ((before (1- (point-min))))
      (should
       (equal (list 'args-out-of-range before before)
              (should-error
               (slack-buffer-prev-point
                (point-max) before "missing")
               :type 'args-out-of-range))))))

(ert-deftest slack-test-edit-message-buffer-caches-unregistered-team ()
  (slack-test-setup
    (oset team name "TestTeam")
    (let ((buf (slack-create-edit-message-buffer channel team "1.0")))
      (should (eq team (slack-buffer-team buf)))
      (should (string-match-p "TestTeam" (slack-buffer-name buf)))
      (should (string-match-p "TestChannel" (slack-buffer-name buf))))))

(ert-deftest slack-test-share-message-buffer-caches-unregistered-team ()
  (slack-test-setup
    (oset team name "TestTeam")
    (let ((buf (slack-create-message-share-buffer channel team "1.0")))
      (should (eq team (slack-buffer-team buf)))
      (should (string-match-p "TestTeam" (slack-buffer-name buf)))
      (should (string-match-p "TestChannel" (slack-buffer-name buf))))))

;;; ---- Message creation dispatch ----

(ert-deftest slack-test-message-create-user-message ()
  (slack-test-setup
    (let* ((payload '(:type "message" :ts "1.0" :text "hello"
                      :user "U11111" :channel "C11111"))
           (msg (slack-message-create payload team)))
      (should (eq 'slack-user-message (eieio-object-class-name msg)))
      (should (string= "U11111" (oref msg user)))
      (should (string= "1.0" (oref msg ts)))
      (should (string= "hello" (oref msg text))))))

(ert-deftest slack-test-message-create-bot-message ()
  (slack-test-setup
    (let* ((payload '(:type "message" :subtype "bot_message"
                      :ts "2.0" :text "bot says hi"
                      :bot_id "B123" :channel "C11111"))
           (msg (slack-message-create payload team)))
      (should (eq 'slack-bot-message (eieio-object-class-name msg)))
      (should (string= "B123" (oref msg bot-id))))))

(ert-deftest slack-test-message-create-bot-by-bot-id-without-subtype ()
  (slack-test-setup
    (let* ((payload '(:type "message" :ts "2.1" :text "bot no subtype"
                      :bot_id "B456" :channel "C11111"))
           (msg (slack-message-create payload team)))
      (should (eq 'slack-bot-message (eieio-object-class-name msg))))))

(ert-deftest slack-test-message-create-reply-broadcast ()
  (slack-test-setup
    (let* ((payload '(:type "message" :subtype "thread_broadcast"
                      :ts "3.0" :text "broadcast"
                      :user "U11111" :channel "C11111"))
           (msg (slack-message-create payload team)))
      (should (eq 'slack-reply-broadcast-message
                  (eieio-object-class-name msg))))))

;; slack-reply class lives in slack-websocket.el which has heavy deps;
;; skip in batch mode.

(ert-deftest slack-test-message-create-fallback-to-base ()
  (slack-test-setup
    (let* ((payload '(:type "message" :ts "5.0" :text "mystery"
                      :channel "C11111"))
           (msg (slack-message-create payload team)))
      (should (eq 'slack-message (eieio-object-class-name msg))))))

(ert-deftest slack-test-message-create-nil-payload-returns-nil ()
  (slack-test-setup
    (should (null (slack-message-create nil team)))))

(ert-deftest slack-test-message-create-sets-reactions ()
  (slack-test-setup
    (let* ((payload '(:type "message" :ts "6.0" :text "reacted"
                      :user "U11111" :channel "C11111"
                      :reactions ((:name "thumbsup" :count 1
                                   :users ("U11111")))))
           (msg (slack-message-create payload team)))
      (should (eq 1 (length (oref msg reactions))))
      (should (string= "thumbsup"
                       (oref (car (oref msg reactions)) name))))))

(ert-deftest slack-test-message-create-sets-channel-from-room-object ()
  (slack-test-setup
    (let* ((payload '(:type "message" :ts "7.0" :text "from room"
                      :user "U11111"))
           (msg (slack-message-create payload team channel)))
      (should (string= channel-id (oref msg channel))))))

(ert-deftest slack-test-message-create-sets-channel-from-string ()
  (slack-test-setup
    (let* ((payload '(:type "message" :ts "8.0" :text "from string"
                      :user "U11111"))
           (msg (slack-message-create payload team "C99999")))
      (should (string= "C99999" (oref msg channel))))))

;;; ---- Message properties ----

(ert-deftest slack-test-message-equal ()
  (let ((m1 (make-instance 'slack-message :type "message" :ts "1.0"))
        (m2 (make-instance 'slack-message :type "message" :ts "1.0"))
        (m3 (make-instance 'slack-message :type "message" :ts "2.0")))
    (should (slack-message-equal m1 m2))
    (should-not (slack-message-equal m1 m3))))

(ert-deftest slack-test-message-edited-at ()
  (let ((msg (make-instance 'slack-message :type "message" :ts "1.0"
                            :edited (make-instance 'slack-message-edited
                                                   :user "U1" :ts "2.0"))))
    (should (string= "2.0" (slack-message-edited-at msg))))
  (let ((msg (make-instance 'slack-message :type "message" :ts "1.0")))
    (should (null (slack-message-edited-at msg)))))

(ert-deftest slack-test-message-get-or-fetch-thread-replies-use-thread-ts ()
  (slack-test-setup
    (let (replies-ts history-called)
      (cl-letf (((symbol-function 'slack-conversations-replies)
                 (lambda (_room arg-ts _team &rest _args)
                   (setq replies-ts arg-ts)
                   nil))
                ((symbol-function 'slack-conversations-history)
                 (lambda (&rest _args)
                   (setq history-called t)
                   nil)))
        (should-not (slack-message-get-or-fetch "111.222"
                                                channel-id
                                                team
                                                "100.000")))
      (should (string= "100.000" replies-ts))
      (should-not history-called))))

;;; ---- Room message storage ----

(ert-deftest slack-test-room-push-and-find-message ()
  (slack-test-setup
    (let ((msg (make-instance 'slack-message :type "message" :ts "100.0")))
      (slack-room-push-message channel msg team)
      (should (eq msg (slack-room-find-message channel "100.0")))
      (should (member "100.0" (oref channel message-ids))))))

(ert-deftest slack-test-stars-list-request-caches-embedded-messages ()
  (slack-test-setup
    (let ((payload (list :ok t
                         :saved_items
                         (list (list :item_id channel-id
                                     :item_type "message"
                                     :message (list :type "message"
                                                    :user user-id
                                                    :text "saved body"
                                                    :ts "1710000000.000100"))))))
      (cl-letf (((symbol-function 'slack-request)
                 (lambda (req)
                   (funcall (oref req success) :data payload)
                   req)))
        (slack-stars-list-request team))
      (let ((message (slack-room-find-message channel "1710000000.000100")))
        (should message)
        (should (string= "saved body" (oref message text)))))))

(ert-deftest slack-test-acked-save-rejects-older-room-history-message ()
  "Keep acknowledged saved state when older room history completes later."
  (slack-test-setup
    (let* ((ts "1710000000.000100")
           (message
            (slack-message-create
             (list :type "message" :user user-id :channel channel-id
                   :text "current body" :ts ts :is_starred nil)
             team channel))
           snapshot
           history-request
           save-request)
      (slack-room-set-messages channel (list message) team)
      (setq snapshot (slack-room-history-start-snapshot channel))
      (cl-letf (((symbol-function 'slack-request)
                 (lambda (request)
                   (cond
                    ((string= (oref request url)
                              slack-conversations-history-url)
                     (setq history-request request))
                    ((string= (oref request url)
                              slack-message-stars-add-url)
                     (setq save-request request)))
                   request)))
        (slack-conversations-history
         channel team
         :on-primary-page
         (lambda (messages &rest _)
           (slack-room-merge-history-page
            channel messages team snapshot)))
        (slack-star-api-request
         slack-message-stars-add-url
         (list (cons "item_id" channel-id)
               (cons "item_type" "message")
               (cons "ts" ts))
         team
         (lambda ()
           (slack-message-star-added message)
           (slack-team-mark-saved team channel-id ts)))
        (funcall (oref save-request success) :data (list :ok t))
        (funcall
         (oref history-request success)
         :data
         (list :ok t
               :messages
               (list (list :type "message" :user user-id
                           :channel channel-id :text "stale body"
                           :ts ts :is_starred nil))
               :response_metadata (list :next_cursor "")))
        (should
         (slack-message-starred-p
          (slack-room-find-message channel ts)))
        (slack-room-history-release-snapshot channel snapshot)))))

(ert-deftest slack-test-acked-save-governs-history-started-after-mutation ()
  "Keep saved state when history starts after mutation but returns after ACK."
  (slack-test-setup
    (let* ((ts "1710000000.000101")
           (message
            (slack-message-create
             (list :type "message" :user user-id :channel channel-id
                   :text "current body" :ts ts :is_starred nil)
             team channel))
           snapshot
           history-request
           save-request)
      (slack-room-set-messages channel (list message) team)
      (cl-letf (((symbol-function 'slack-request)
                 (lambda (request)
                   (cond
                    ((string= (oref request url)
                              slack-conversations-history-url)
                     (setq history-request request))
                    ((string= (oref request url)
                              slack-message-stars-add-url)
                     (setq save-request request)))
                   request)))
        (slack-star-api-request
         slack-message-stars-add-url nil team
         (lambda ()
           (slack-message-star-added message)
           (slack-team-mark-saved team channel-id ts)))
        (setq snapshot (slack-room-history-start-snapshot channel))
        (slack-conversations-history
         channel team
         :on-primary-page
         (lambda (messages &rest _)
           (slack-room-merge-history-page
            channel messages team snapshot)))
        (funcall (oref save-request success) :data (list :ok t))
        (funcall
         (oref history-request success)
         :data
         (list :ok t
               :messages
               (list (list :type "message" :user user-id
                           :channel channel-id :text "stale body"
                           :ts ts :is_starred nil))
               :response_metadata (list :next_cursor "")))
        (should
         (slack-message-starred-p
          (slack-room-find-message channel ts)))
        (slack-room-history-release-snapshot channel snapshot)))))

(ert-deftest slack-test-acked-unsave-overrides-older-saved-list-message ()
  "Keep acknowledged unsaved state when older saved.list completes later."
  (slack-test-setup
    (let* ((ts "1710000000.000100")
           (item (make-instance 'slack-star-item
                                :item-id channel-id
                                :item-type "message"
                                :ts ts))
           (message
            (slack-message-create
             (list :type "message" :user user-id :channel channel-id
                   :text "current body" :ts ts :is_starred t)
             team channel))
           saved-list-request
           remove-request)
      (oset team star (make-instance 'slack-star :items (list item)))
      (slack-room-set-messages channel (list message) team)
      (cl-letf (((symbol-function 'slack-request)
                 (lambda (request)
                   (cond
                    ((string= (oref request url) slack-stars-list-url)
                     (setq saved-list-request request))
                    ((string= (oref request url)
                              slack-message-stars-remove-url)
                     (setq remove-request request)))
                   request)))
        (slack-stars-list-request team)
        (slack-star-api-request
         slack-message-stars-remove-url
         (list (cons "item_id" channel-id)
               (cons "item_type" "message")
               (cons "ts" ts))
         team
         (lambda ()
           (slack-message-star-removed message)
           (slack-team-mark-unsaved team ts "message" channel-id)))
        (funcall (oref remove-request success) :data (list :ok t))
        (funcall
         (oref saved-list-request success)
         :data
         (list :ok t
               :saved_items
               (list
                (list :item_id channel-id :item_type "message" :ts ts
                      :message
                      (list :type "message" :user user-id
                            :channel channel-id :text "stale body"
                            :ts ts :is_starred t)))
               :response_metadata (list :next_cursor "")))
        (should-not (slack-ts-saved-p team ts "message" channel-id))
        (should-not
         (slack-message-starred-p
          (slack-room-find-message channel ts)))))))

(ert-deftest slack-test-pending-save-intent-governs-created-messages ()
  "Apply each pending saved intent to newly created matching messages."
  (slack-test-setup
    (let ((ts "1710000000.000100")
          requests)
      (cl-letf (((symbol-function 'slack-request)
                 (lambda (request)
                   (setq requests (append requests (list request)))
                   request)))
        (slack-star-api-request
         slack-message-stars-add-url nil team
         (lambda ()
           (slack-team-mark-saved team channel-id ts)))
        (should
         (slack-message-starred-p
          (slack-message-create
           (list :type "message" :user user-id :channel channel-id
                 :ts ts :is_starred nil)
           team channel)))
        (should-not
         (slack-message-starred-p
          (slack-message-create
           (list :type "message" :user user-id :channel "C22222"
                 :ts ts :is_starred nil)
           team "C22222")))
        (funcall (oref (car requests) success) :data (list :ok t))
        (slack-star-api-request
         slack-message-stars-remove-url nil team
         (lambda ()
           (slack-team-mark-unsaved team ts "message" channel-id)))
        (should-not
         (slack-message-starred-p
          (slack-message-create
           (list :type "message" :user user-id :channel channel-id
                 :ts ts :is_starred t)
           team channel)))
        (should
         (slack-message-starred-p
          (slack-message-create
           (list :type "message" :user user-id :channel "C22222"
                 :ts ts :is_starred t)
           team "C22222")))
        (funcall (oref (cadr requests) success) :data (list :ok t))))))

(ert-deftest slack-test-acked-saved-authority-governs-direct-message-consumers ()
  "Apply ACKed saved state to shared Activity and All Threads normalization."
  (slack-test-setup
    (let ((ts "1710000000.000102")
          save-request)
      (cl-letf (((symbol-function 'slack-request)
                 (lambda (request)
                   (setq save-request request)
                   request)))
        (slack-star-api-request
         slack-message-stars-add-url nil team
         (lambda ()
           (slack-team-mark-saved team channel-id ts)))
        (funcall (oref save-request success) :data (list :ok t)))
      (should
       (slack-message-starred-p
        (slack-message-create
         (list :type "message" :user user-id :channel channel-id
               :ts ts :is_starred nil)
         team channel)))
      (slack-team-mark-unsaved team ts "message" channel-id)
      (should-not
       (slack-message-starred-p
        (slack-message-create
         (list :type "message" :user user-id :channel channel-id
               :ts ts :is_starred t)
         team channel))))))

(ert-deftest slack-test-saved-authority-replays-overlap-and-skips-failures ()
  "Derive retained saved authority from ordered nonfailed overlapping writes."
  (slack-test-setup
    (let ((ts "1710000000.000103")
          requests)
      (cl-letf (((symbol-function 'slack-request)
                 (lambda (request)
                   (setq requests (append requests (list request)))
                   request)))
        (slack-star-api-request
         slack-message-stars-add-url nil team
         (lambda ()
           (slack-team-mark-saved team channel-id ts)))
        (slack-star-api-request
         slack-message-stars-remove-url nil team
         (lambda ()
           (slack-team-mark-unsaved team ts "message" channel-id)))
        (funcall (oref (car requests) success) :data (list :ok t))
        (funcall
         (oref (cadr requests) success)
         :data (list :ok :json-false :error "not_allowed")))
      (should
       (slack-message-starred-p
        (slack-message-create
         (list :type "message" :user user-id :channel channel-id
               :ts ts :is_starred nil)
         team channel))))))

(ert-deftest slack-test-saved-message-authority-is-journal-bounded ()
  "Drop saved-message authority when its journal entry is pruned."
  (slack-test-setup
    (let ((slack-star-mutation-journal-limit 1))
      (slack-team-mark-saved team channel-id "1710000000.000104")
      (slack-team-mark-saved team "C22222" "1710000000.000105")
      (should-not
       (slack-message-starred-p
        (slack-message-create
         (list :type "message" :user user-id :channel channel-id
               :ts "1710000000.000104" :is_starred nil)
         team channel)))
      (should
       (slack-message-starred-p
        (slack-message-create
         (list :type "message" :user user-id :channel "C22222"
               :ts "1710000000.000105" :is_starred nil)
         team "C22222"))))))

(ert-deftest slack-test-saved-authority-pruning-preserves-mutation-order ()
  "Keep a newer event authoritative over an older protected write."
  (slack-test-setup
    (let ((slack-star-mutation-journal-limit 2)
          (ts "1710000000.000107"))
      (cl-letf (((symbol-function 'slack-request)
                 (lambda (request) request)))
        (slack-star-api-request
         slack-message-stars-add-url nil team
         (lambda ()
           (slack-team-mark-saved team channel-id ts))))
      ;; Model a newer WebSocket removal while the older API write remains
      ;; pending and therefore protected from pruning.
      (slack-team-mark-unsaved team ts "message" channel-id)
      (should-not
       (slack-message-starred-p
        (slack-message-create
         (list :type "message" :user user-id :channel channel-id
               :ts ts :is_starred t)
         team channel))))))

(ert-deftest slack-test-failed-saved-authority-uses-replayed-bounded-baseline ()
  "Use replayed cache state when a pending write evicts its prior authority."
  (slack-test-setup
    (let ((slack-star-mutation-journal-limit 1)
          (ts "1710000000.000106")
          remove-request)
      (slack-team-mark-saved team channel-id ts)
      (cl-letf (((symbol-function 'slack-request)
                 (lambda (request)
                   (setq remove-request request)
                   request)))
        (slack-star-api-request
         slack-message-stars-remove-url nil team
         (lambda ()
           (slack-team-mark-unsaved team ts "message" channel-id)))
        (funcall
         (oref remove-request success)
         :data (list :ok :json-false :error "not_allowed")))
      (should (slack-ts-saved-p team ts "message" channel-id))
      (should
       (slack-message-starred-p
        (slack-message-create
         (list :type "message" :user user-id :channel channel-id
               :ts ts :is_starred nil)
         team channel))))))

(ert-deftest slack-test-saved-items-failed-remove-rerenders-live-row ()
  "Rerender the same Saved Items buffer after a failed optimistic remove."
  (slack-test-setup
    (let* ((ts "1710000000.000100")
           (item (make-instance 'slack-star-item
                                :item-id channel-id
                                :item-type "message"
                                :ts ts))
           (star (make-instance 'slack-star :items (list item)))
           (message
            (slack-message-create
             (list :type "message" :user user-id :channel channel-id
                   :text "saved body" :ts ts :is_starred t)
             team channel))
           (state (slack-team-page-state team 'saved-items))
           (object (slack-create-stars-buffer team))
           (emacs-buffer (slack-buffer-buffer object))
           remove-request)
      (oset team star star)
      (slack-room-set-messages channel (list message) team)
      (slack-page-state-store state star nil nil)
      (unwind-protect
          (progn
            (slack-stars-buffer-render-page-state object state)
            (with-current-buffer emacs-buffer
              (goto-char
               (slack-buffer-ts-eq (point-min) (point-max) ts))
              (cl-letf (((symbol-function 'slack-request)
                         (lambda (request)
                           (setq remove-request request)
                           request)))
                (slack-buffer-remove-star object ts)))
            (with-current-buffer emacs-buffer
              (should-not
               (slack-buffer-ts-eq (point-min) (point-max) ts)))
            (funcall (oref remove-request error) 'network-error)
            (should (eq object
                        (slack-buffer-find 'slack-stars-buffer team)))
            (should (eq state (slack-team-page-state team 'saved-items)))
            (should (eq star (slack-page-state-value state)))
            (should (eq emacs-buffer (oref object buf)))
            (with-current-buffer emacs-buffer
              (should
               (slack-buffer-ts-eq (point-min) (point-max) ts))))
        (when (buffer-live-p emacs-buffer)
          (kill-buffer emacs-buffer))))))

(ert-deftest slack-test-room-push-maintains-sort-order ()
  (slack-test-setup
    (let ((m1 (make-instance 'slack-message :type "message" :ts "300.0"))
          (m2 (make-instance 'slack-message :type "message" :ts "100.0"))
          (m3 (make-instance 'slack-message :type "message" :ts "200.0")))
      (slack-room-push-message channel m1 team)
      (slack-room-push-message channel m2 team)
      (slack-room-push-message channel m3 team)
      (should (equal '("100.0" "200.0" "300.0")
                     (oref channel message-ids))))))

(ert-deftest slack-test-room-push-deduplicates ()
  (slack-test-setup
    (let ((m1 (make-instance 'slack-message :type "message" :ts "1.0"))
          (m2 (make-instance 'slack-message :type "message" :ts "1.0")))
      (slack-room-push-message channel m1 team)
      (slack-room-push-message channel m2 team)
      (should (eq 1 (length (oref channel message-ids)))))))

(ert-deftest slack-test-room-delete-message ()
  (slack-test-setup
    (let ((msg (make-instance 'slack-message :type "message" :ts "1.0")))
      (slack-room-push-message channel msg team)
      (slack-room-delete-message channel "1.0")
      (should (null (slack-room-find-message channel "1.0")))
      (should (null (member "1.0" (oref channel message-ids)))))))

(ert-deftest slack-test-room-delete-nonexistent-is-safe ()
  (slack-test-setup
    (slack-room-delete-message channel "999.0")
    (should (null (oref channel message-ids)))))

(ert-deftest slack-test-room-clear-messages ()
  (slack-test-setup
    (let ((m1 (make-instance 'slack-message :type "message" :ts "1.0"))
          (m2 (make-instance 'slack-message :type "message" :ts "2.0")))
      (slack-room-push-message channel m1 team)
      (slack-room-push-message channel m2 team)
      (slack-room-clear-messages channel)
      (should (eq 0 (hash-table-count (oref channel messages))))
      (should (null (oref channel message-ids))))))

(ert-deftest slack-test-room-set-messages ()
  (slack-test-setup
    (let ((m1 (make-instance 'slack-message :type "message" :ts "1.0"))
          (m2 (make-instance 'slack-message :type "message" :ts "2.0"))
          (m3 (make-instance 'slack-message :type "message" :ts "3.0")))
      (slack-room-set-messages channel (list m1 m2 m3) team)
      (should (eq 3 (hash-table-count (oref channel messages))))
      (should (equal '("1.0" "2.0" "3.0")
                     (oref channel message-ids))))))

(ert-deftest slack-test-room-sorted-messages ()
  (slack-test-setup
    (let ((m1 (make-instance 'slack-message :type "message" :ts "1.0"))
          (m2 (make-instance 'slack-message :type "message" :ts "2.0"))
          (m3 (make-instance 'slack-message :type "message" :ts "3.0")))
      (slack-room-set-messages channel (list m3 m1 m2) team)
      (let ((sorted (slack-room-sorted-messages channel)))
        (should (eq 3 (length sorted)))
        (should (string= "1.0" (oref (nth 0 sorted) ts)))
        (should (string= "2.0" (oref (nth 1 sorted) ts)))
        (should (string= "3.0" (oref (nth 2 sorted) ts)))))))

(ert-deftest slack-test-room-trim-messages ()
  (slack-test-setup
    (dotimes (i 10)
      (let ((msg (make-instance 'slack-message
                                :type "message"
                                :ts (format "%d.0" i))))
        (slack-room-push-message channel msg team)))
    (slack-room-trim-messages channel 3)
    (should (eq 3 (hash-table-count (oref channel messages))))
    (should (eq 3 (length (oref channel message-ids))))
    (should (eq 3 (hash-table-count (oref channel message-revisions))))
    (should (equal '("7.0" "8.0" "9.0")
                   (oref channel message-ids)))
    (should-not (gethash "6.0" (oref channel message-revisions)))))

(ert-deftest slack-test-room-trim-retains-active-delete-tombstone ()
  (slack-test-setup
    (let ((message (make-instance 'slack-message
                                  :type "message"
                                  :ts "1.0")))
      (slack-room-push-message channel message team)
      (let ((snapshot (slack-room-history-start-snapshot channel)))
        (slack-room-delete-message channel "1.0")
        (slack-room-trim-messages channel 0)
        (should (gethash "1.0" (oref channel message-revisions)))
        (should (= 1 (length (oref channel history-snapshots))))
        (slack-room-history-release-snapshot channel snapshot)
        (should-not (gethash "1.0" (oref channel message-revisions)))
        (should-not (oref channel history-snapshots))))))

(ert-deftest slack-test-room-active-snapshot-keeps-preexisting-tombstone ()
  (slack-test-setup
    (dolist (merge-function '(slack-room-merge-history-page
                              slack-room-merge-history-extension))
      (let* ((room (make-instance 'slack-channel
                                  :id "C22222"
                                  :name "History"))
             (message (make-instance 'slack-message
                                     :type "message"
                                     :ts "1.0")))
        (slack-room-push-message room message team)
        (slack-room-delete-message room "1.0")
        (let ((snapshot (slack-room-history-start-snapshot room)))
          (slack-room-trim-messages room 0)
          (should (gethash "1.0" (oref room message-revisions)))
          (funcall merge-function room (list message) team snapshot)
          (should-not (slack-room-find-message room "1.0"))
          (slack-room-history-release-snapshot room snapshot))))))

(ert-deftest slack-test-room-trim-noop-when-under-limit ()
  (slack-test-setup
    (let ((msg (make-instance 'slack-message :type "message" :ts "1.0")))
      (slack-room-push-message channel msg team)
      (slack-room-trim-messages channel 100)
      (should (eq 1 (length (oref channel message-ids)))))))

(ert-deftest slack-test-stop-force-resets-team-registries ()
  (require 'slack)
  (let ((slack-current-team nil)
        (slack-before-quit-hook nil)
        (slack-teams-by-token (make-hash-table :test 'equal))
        (slack-tokens-by-id (make-hash-table :test 'equal)))
    (puthash "old-token"
             (slack-create-team '(:id "TOLD" :name "Old" :token "old-token"))
             slack-teams-by-token)
    (setq slack-current-team (gethash "old-token" slack-teams-by-token))
    (cl-letf (((symbol-function 'slack-ws-close) #'ignore)
              ((symbol-function 'slack-user-prefs-update) #'ignore))
      (slack-stop t)
      (should (hash-table-p slack-teams-by-token))
      (should (hash-table-p slack-tokens-by-id))
      (should (null slack-current-team))
      (slack-register-team :name "New" :token "new-token")
      (should (slack-team-find-by-token "new-token")))))

(ert-deftest slack-test-user-prefs-update-ignores-api-error ()
  (slack-test-setup
    (let ((called nil))
      (cl-letf (((symbol-function 'slack-request)
                 (lambda (req &rest _args)
                   (setq called t)
                   (funcall (oref req success)
                            :data '(:ok :json-false :error "invalid_auth")))))
        (slack-user-prefs-update team)
        (should called)
        (should (null (oref team user-prefs)))))))

(ert-deftest slack-test-user-prefs-update-adds-muted-channels ()
  (slack-test-setup
    (let ((data '(:ok t
                  :prefs
                  (:all_notifications_prefs
                   "{\"channels\":{\"C1\":{\"muted\":true},\"C2\":{\"muted\":false}}}"))))
      (cl-letf (((symbol-function 'slack-request)
                 (lambda (req &rest _args)
                   (funcall (oref req success) :data data))))
        (slack-user-prefs-update team)
        (should (equal '("C1") (plist-get (oref team user-prefs)
                                          :muted_channels)))))))

;;; ---- Reaction operations ----

(ert-deftest slack-test-reaction-equalp ()
  (let ((r1 (make-instance 'slack-reaction :name "thumbsup" :count 1))
        (r2 (make-instance 'slack-reaction :name "thumbsup" :count 2))
        (r3 (make-instance 'slack-reaction :name "heart" :count 1)))
    (should (slack-reaction-equalp r1 r2))
    (should-not (slack-reaction-equalp r1 r3))))

(ert-deftest slack-test-reaction-join-same-name ()
  (let ((r1 (make-instance 'slack-reaction
                           :name "thumbsup" :count 1
                           :users '("U1")))
        (r2 (make-instance 'slack-reaction
                           :name "thumbsup" :count 1
                           :users '("U2"))))
    (let ((result (slack-reaction-join r1 r2)))
      (should result)
      (should (eq 2 (oref result count)))
      (should (equal '("U2" "U1") (oref result users))))))

(ert-deftest slack-test-reaction-join-different-name-returns-nil ()
  (let ((r1 (make-instance 'slack-reaction :name "thumbsup" :count 1))
        (r2 (make-instance 'slack-reaction :name "heart" :count 1)))
    (should (null (slack-reaction-join r1 r2)))))

(ert-deftest slack-test-reaction-remove-user ()
  (let ((r (make-instance 'slack-reaction
                          :name "thumbsup" :count 2
                          :users '("U1" "U2"))))
    (slack-reaction-remove-user r "U1")
    (should (eq 1 (oref r count)))
    (should (equal '("U2") (oref r users)))))

(ert-deftest slack-test-reaction-remove-user-not-present ()
  (let ((r (make-instance 'slack-reaction
                          :name "thumbsup" :count 1
                          :users '("U1"))))
    (slack-reaction-remove-user r "U999")
    (should (eq 1 (oref r count)))
    (should (equal '("U1") (oref r users)))))

(ert-deftest slack-test-reaction-delete ()
  (let ((target (make-instance 'slack-reaction :name "heart" :count 1))
        (reactions (list (make-instance 'slack-reaction
                                       :name "thumbsup" :count 1)
                         (make-instance 'slack-reaction
                                       :name "heart" :count 1)
                         (make-instance 'slack-reaction
                                       :name "smile" :count 1))))
    (let ((result (slack-reaction-delete target reactions)))
      (should (eq 2 (length result)))
      (should-not (cl-find-if (lambda (r)
                                (string= "heart" (oref r name)))
                              result)))))

(ert-deftest slack-test-reaction-find ()
  (let ((target (make-instance 'slack-reaction :name "heart" :count 1))
        (reactions (list (make-instance 'slack-reaction
                                       :name "thumbsup" :count 1)
                         (make-instance 'slack-reaction
                                       :name "heart" :count 3))))
    (let ((found (slack-reaction--find reactions target)))
      (should found)
      (should (eq 3 (oref found count))))))

(ert-deftest slack-test-reaction-merge ()
  (let ((old (make-instance 'slack-reaction
                            :name "thumbsup" :count 1
                            :users '("U1")))
        (new (make-instance 'slack-reaction
                            :name "thumbsup" :count 2
                            :users '("U1" "U2"))))
    (slack-merge old new)
    (should (eq 2 (oref old count)))
    (should (equal '("U1" "U2") (oref old users)))))

(ert-deftest slack-test-reaction-user-reacted-p ()
  (let ((r (make-instance 'slack-reaction
                          :name "thumbsup" :count 2
                          :users '("U1" "U2"))))
    (should (slack-reaction-user-reacted-p r "U1"))
    (should-not (slack-reaction-user-reacted-p r "U999"))))

;;; ---- Counts system ----

(ert-deftest slack-test-create-counts ()
  (let ((counts (slack-create-counts
                 '(:threads (:has_unreads t :mention_count 3)
                   :channels ((:id "C1" :has_unreads t
                               :mention_count 2 :latest "100.0")
                              (:id "C2" :has_unreads nil
                               :mention_count 0 :latest "50.0"))
                   :mpims ()
                   :ims ((:id "D1" :has_unreads t
                          :mention_count 1 :latest "200.0"))))))
    (should (eq t (oref (oref counts threads) has-unreads)))
    (should (eq 3 (oref (oref counts threads) mention-count)))
    (should (eq 2 (length (oref counts channels))))
    (should (eq 1 (length (oref counts ims))))
    (should (null (oref counts mpims)))))

(ert-deftest slack-test-counts-channel-unread-and-mention ()
  (let* ((ch (make-instance 'slack-channel :id "C1" :name "test"))
         (counts (slack-create-counts
                  '(:threads (:has_unreads nil :mention_count 0)
                    :channels ((:id "C1" :has_unreads t
                                :mention_count 5 :latest "100.0"))
                    :mpims () :ims ()))))
    (should (eq t (slack-counts-channel-unread-p counts ch)))
    (should (eq 5 (slack-counts-channel-mention-count counts ch)))))

(ert-deftest slack-test-counts-channel-unknown-returns-zero ()
  (let* ((ch (make-instance 'slack-channel :id "C999" :name "unknown"))
         (counts (slack-create-counts
                  '(:threads (:has_unreads nil :mention_count 0)
                    :channels () :mpims () :ims ()))))
    (should (eq 0 (slack-counts-channel-mention-count counts ch)))))

(ert-deftest slack-test-counts-set-mention-count ()
  (let* ((ch (make-instance 'slack-channel :id "C1" :name "test"))
         (counts (slack-create-counts
                  '(:threads (:has_unreads nil :mention_count 0)
                    :channels ((:id "C1" :has_unreads nil
                                :mention_count 0 :latest "1.0"))
                    :mpims () :ims ()))))
    (slack-counts-channel-set-mention-count counts ch 42)
    (should (eq 42 (slack-counts-channel-mention-count counts ch)))))

(ert-deftest slack-test-counts-set-has-unreads ()
  (let* ((ch (make-instance 'slack-channel :id "C1" :name "test"))
         (counts (slack-create-counts
                  '(:threads (:has_unreads nil :mention_count 0)
                    :channels ((:id "C1" :has_unreads nil
                                :mention_count 0 :latest "1.0"))
                    :mpims () :ims ()))))
    (should-not (slack-counts-channel-unread-p counts ch))
    (slack-counts-channel-set-has-unreads counts ch t)
    (should (eq t (slack-counts-channel-unread-p counts ch)))))

(ert-deftest slack-test-counts-update-latest ()
  (let* ((ch (make-instance 'slack-channel :id "C1" :name "test"))
         (counts (slack-create-counts
                  '(:threads (:has_unreads nil :mention_count 0)
                    :channels ((:id "C1" :has_unreads nil
                                :mention_count 0 :latest "100.0"))
                    :mpims () :ims ()))))
    (slack-counts-channel-update-latest counts ch "200.0")
    (should (string= "200.0" (slack-counts-channel-latest counts ch)))))

(ert-deftest slack-test-counts-update-latest-ignores-older ()
  (let* ((ch (make-instance 'slack-channel :id "C1" :name "test"))
         (counts (slack-create-counts
                  '(:threads (:has_unreads nil :mention_count 0)
                    :channels ((:id "C1" :has_unreads nil
                                :mention_count 0 :latest "200.0"))
                    :mpims () :ims ()))))
    (slack-counts-channel-update-latest counts ch "100.0")
    (should (string= "200.0" (slack-counts-channel-latest counts ch)))))

(ert-deftest slack-test-counts-im-operations ()
  (let* ((dm (make-instance 'slack-im :id "D1" :user "U1"))
         (counts (slack-create-counts
                  '(:threads (:has_unreads nil :mention_count 0)
                    :channels ()
                    :mpims ()
                    :ims ((:id "D1" :has_unreads t
                           :mention_count 3
                           :latest "1710000050.000000"))))))
    (should (eq t (slack-counts-im-unread-p counts dm)))
    (should (eq 3 (slack-counts-im-mention-count counts dm)))
    (slack-counts-im-set-mention-count counts dm 0)
    (should (eq 0 (slack-counts-im-mention-count counts dm)))
    (slack-counts-im-update-latest counts dm "1710000100.000000")
    (should (string= "1710000100.000000"
                     (slack-counts-im-latest counts dm)))))

(ert-deftest slack-test-counts-summary ()
  (let ((counts (slack-create-counts
                 '(:threads (:has_unreads t :mention_count 1)
                   :channels ((:id "C1" :has_unreads t
                               :mention_count 2 :latest "1.0")
                              (:id "C2" :has_unreads nil
                               :mention_count 0 :latest "1.0"))
                   :mpims ((:id "G1" :has_unreads t
                            :mention_count 1 :latest "1.0"))
                   :ims ((:id "D1" :has_unreads nil
                          :mention_count 0 :latest "1.0"))))))
    (let ((summary (slack-counts-summary counts)))
      (should (eq 4 (length summary)))
      (let ((thread-entry (assoc 'thread summary))
            (channel-entry (assoc 'channel summary))
            (mpim-entry (assoc 'mpim summary)))
        (should (eq t (cadr thread-entry)))
        (should (eq 1 (cddr thread-entry)))
        (should (eq t (cadr channel-entry)))
        (should (eq 2 (cddr channel-entry)))
        (should (eq t (cadr mpim-entry)))
        (should (eq 1 (cddr mpim-entry)))))))

;;; ---- Room finding ----

(ert-deftest slack-test-room-find-channel ()
  (slack-test-setup
    (should (eq channel (slack-room-find channel-id team)))))

(ert-deftest slack-test-room-find-group ()
  (slack-test-setup
    (should (eq group (slack-room-find group-id team)))))

(ert-deftest slack-test-room-find-im ()
  (slack-test-setup
    (should (eq im (slack-room-find im-id team)))))

(ert-deftest slack-test-room-find-nonexistent ()
  (slack-test-setup
    (should (null (slack-room-find "X99999" team)))))

(ert-deftest slack-test-room-find-nil-id ()
  (slack-test-setup
    (should (null (slack-room-find nil team)))))

(ert-deftest slack-test-room-equal-p ()
  (let ((r1 (make-instance 'slack-channel :id "C1" :name "a"))
        (r2 (make-instance 'slack-channel :id "C1" :name "b"))
        (r3 (make-instance 'slack-channel :id "C2" :name "a")))
    (should (slack-room-equal-p r1 r2))
    (should-not (slack-room-equal-p r1 r3))))

;;; ---- Room merge ----

(ert-deftest slack-test-room-merge-preserves-messages ()
  (slack-test-setup
    (let ((msg (make-instance 'slack-message :type "message" :ts "1.0")))
      (slack-room-push-message channel msg team)
      (let ((other (make-instance 'slack-channel
                                  :id channel-id
                                  :name "UpdatedName"
                                  :unread_count 5
                                  :last_read "99.0")))
        (slack-merge channel other)
        (should (eq msg (slack-room-find-message channel "1.0")))
        (should (eq 5 (oref channel unread-count)))
        (should (string= "99.0" (oref channel last-read)))))))

(ert-deftest slack-test-room-merge-skips-zero-last-read ()
  (slack-test-setup
    (oset channel last-read "50.0")
    (let ((other (make-instance 'slack-channel
                                :id channel-id
                                :name channel-name
                                :last_read "0")))
      (slack-merge channel other)
      (should (string= "50.0" (oref channel last-read))))))

(ert-deftest slack-test-room-merge-handles-nil-created ()
  (slack-test-setup
    (let ((other (make-instance 'slack-channel
                                :id channel-id
                                :name "Updated")))
      (slack-merge channel other)
      (should (null (oref channel created))))))

;;; ---- Team room management ----

(ert-deftest slack-test-team-set-channels-adds-new ()
  (slack-test-setup
    (let ((new-ch (make-instance 'slack-channel
                                 :id "C99999" :name "NewChan")))
      (slack-team-set-channels team (list new-ch))
      (should (eq new-ch (gethash "C99999" (oref team channels))))
      (should (eq channel (gethash channel-id (oref team channels)))))))

(ert-deftest slack-test-team-set-channels-merges-existing ()
  (slack-test-setup
    (let ((updated (make-instance 'slack-channel
                                  :id channel-id
                                  :name "Updated"
                                  :unread_count 10)))
      (slack-team-set-channels team (list updated))
      (let ((stored (gethash channel-id (oref team channels))))
        (should (eq stored channel))
        (should (eq 10 (oref stored unread-count)))))))

(ert-deftest slack-test-team-set-room-dispatches-by-class ()
  (slack-test-setup
    (let ((new-im (make-instance 'slack-im :id "D99999" :user "U999")))
      (slack-team-set-room team new-im)
      (should (eq new-im (gethash "D99999" (oref team ims)))))))

(ert-deftest slack-test-team-set-groups ()
  (slack-test-setup
    (let ((new-grp (make-instance 'slack-group
                                  :id "G99999" :name "NewGroup")))
      (slack-team-set-groups team (list new-grp))
      (should (eq new-grp (gethash "G99999" (oref team groups)))))))

;;; ---- Utility functions ----

(ert-deftest slack-test-slack-string-blankp ()
  (should (slack-string-blankp nil))
  (should (slack-string-blankp ""))
  (should (slack-string-blankp "   "))
  (should (slack-string-blankp "\t\n"))
  (should-not (slack-string-blankp "a"))
  (should-not (slack-string-blankp " a ")))

(ert-deftest slack-test-slack-linkfy ()
  (should (string= "<http://example.com|text>"
                   (slack-linkfy "text" "http://example.com")))
  (should (string= "text" (slack-linkfy "text" "")))
  (should (string= "text" (slack-linkfy "text" nil)))
  (should (string= "text" (slack-linkfy "text" "   "))))

(ert-deftest slack-test-slack-decode ()
  (should (equal '("hello" "world") (slack-decode '("hello" "world"))))
  (should (equal '(42) (slack-decode '(42))))
  (should (equal nil (slack-decode nil))))

(ert-deftest slack-test-slack-seq-to-list ()
  (should (equal '(1 2 3) (slack-seq-to-list '(1 2 3))))
  (should (equal '(1 2 3) (slack-seq-to-list [1 2 3])))
  (should (equal nil (slack-seq-to-list nil))))

(ert-deftest slack-test-slack-merge-plist ()
  (should (equal '(:a 1 :b 2)
                 (slack-merge-plist '(:a 1) '(:b 2))))
  (should (equal '(:a 2)
                 (slack-merge-plist '(:a 1) '(:a 2))))
  (should (equal '(:a 1 :b 2 :c 3)
                 (slack-merge-plist '(:a 1) '(:b 2) '(:c 3))))
  (should (equal '(:a 3)
                 (slack-merge-plist '(:a 1) '(:a 2) '(:a 3)))))

(ert-deftest slack-test-slack-format-ts ()
  (should (null (slack-format-ts nil)))
  (should (stringp (slack-format-ts "1726244896")))
  (should (stringp (slack-format-ts 1726244896))))

(ert-deftest slack-test-slack-format-message ()
  (should (string= "a\nb" (slack-format-message "a" "b")))
  (should (string= "a" (slack-format-message "a" nil "")))
  (should (string= "a" (slack-format-message nil "a" ""))))

(ert-deftest slack-test-collect-slots ()
  (let ((result (slack-collect-slots
                 'slack-channel
                 '(:id "C1" :name "test" :bogus "ignored"))))
    (should (string= "C1" (plist-get result :id)))
    (should (string= "test" (plist-get result :name)))
    (should-not (plist-member result :bogus))))

(ert-deftest slack-test-collect-slots-converts-json-false ()
  (let ((result (slack-collect-slots
                 'slack-group
                 '(:id "G1" :name "test" :is_archived :json-false))))
    (should (null (plist-get result :is_archived)))))

(ert-deftest slack-test-class-have-slot-p ()
  (should (slack-class-have-slot-p 'slack-channel :id))
  (should (slack-class-have-slot-p 'slack-channel :name))
  (should (slack-class-have-slot-p 'slack-group :is_archived))
  (should-not (slack-class-have-slot-p 'slack-channel :nonexistent_slot)))

;;; ---- Permalink round-trip ----

(ert-deftest slack-test-permalink-to-info-basic ()
  (let ((info (slack-permalink-to-info
               "https://clojurians.slack.com/archives/C099W16KZ/p1730182493679269")))
    (should (string= "clojurians" (plist-get info :team-domain)))
    (should (string= "C099W16KZ" (plist-get info :room-id)))
    (should (string= "1730182493.679269" (plist-get info :ts)))
    (should-not (plist-get info :thread-ts))))

(ert-deftest slack-test-permalink-to-info-with-thread-ts ()
  (let ((info (slack-permalink-to-info
               "https://myteam.slack.com/archives/C123/p1710000000000100?thread_ts=1710000000.000000&cid=C123")))
    (should (string= "myteam" (plist-get info :team-domain)))
    (should (string= "C123" (plist-get info :room-id)))
    (should (string= "1710000000.000100" (plist-get info :ts)))
    (should (string= "1710000000.000000" (plist-get info :thread-ts)))))

(ert-deftest slack-test-permalink-round-trip ()
  (let* ((info (list :team-domain "myteam"
                     :room-id "C099W16KZ"
                     :ts "1730182493.679269"
                     :thread-ts "1730182493.679269"))
         (permalink (slack-info-to-permalink info))
         (back (slack-permalink-to-info permalink)))
    (should (string= (plist-get info :team-domain)
                     (plist-get back :team-domain)))
    (should (string= (plist-get info :room-id)
                     (plist-get back :room-id)))
    (should (string= (plist-get info :ts)
                     (plist-get back :ts)))))

(ert-deftest slack-test-permalink-no-thread ()
  (let* ((info (list :team-domain "acme"
                     :room-id "C555"
                     :ts "1700000000.000000"
                     :thread-ts nil))
         (permalink (slack-info-to-permalink info)))
    (should (string-match-p "C555" permalink))
    (should-not (string-match-p "thread_ts" permalink))))

(ert-deftest slack-test-open-url-opens-group-room-thread-reply ()
  (slack-test-setup
    (let ((slack-teams-by-token (make-hash-table :test 'equal))
          opened)
      (oset team token "token")
      (oset team domain "acme")
      (puthash "token" team slack-teams-by-token)
      (cl-letf (((symbol-function 'slack-open-message)
                 (lambda (&rest args) (setq opened args))))
        (slack-open-url
         (format "https://acme.slack.com/archives/%s/p1710000000000100?thread_ts=1710000000.000000&cid=%s"
                 group-id group-id)))
      (should (equal (list team group
                           "1710000000.000100"
                           "1710000000.000000"
                           "1710000000.000100")
                     opened)))))

(ert-deftest slack-test-open-url-falls-back-to-browser-for-unloaded-room ()
  (slack-test-setup
    (let ((slack-teams-by-token (make-hash-table :test 'equal))
          (url "https://acme.slack.com/archives/C99999/p1710000000000100")
          browsed-url)
      (oset team token "token")
      (oset team domain "acme")
      (puthash "token" team slack-teams-by-token)
      (cl-letf (((symbol-function 'browse-url-default-browser)
                 (lambda (url &rest _args) (setq browsed-url url))))
        (slack-open-url url))
      (should (string= url browsed-url)))))

(ert-deftest slack-test-open-url-falls-back-to-browser-for-team-name-match ()
  (slack-test-setup
    (let ((slack-teams-by-token (make-hash-table :test 'equal))
          (url "https://acme.slack.com/archives/C99999/p1710000000000100")
          browsed-url)
      (oset team token "token")
      (oset team name "acme")
      (puthash "token" team slack-teams-by-token)
      (cl-letf (((symbol-function 'browse-url-default-browser)
                 (lambda (url &rest _args) (setq browsed-url url))))
        (slack-open-url url))
      (should (string= url browsed-url)))))

(ert-deftest slack-test-shared-message-text-opens-original-message ()
  (slack-test-setup
    (let* ((from-url "https://acme.slack.com/archives/C11111/p1700000000000000")
           (attachment (slack-attachment-create
                        (list :is_share t
                              :from_url from-url
                              :author_name "Quoted User"
                              :text "quoted body")))
           (str (slack-message-to-string attachment team))
           (pos (string-match "quoted body" str))
           opened-url)
      (should pos)
      (should (eq (get-text-property pos 'keymap str)
                  slack-shared-message-keymap))
      (should (string= from-url
                       (get-text-property pos 'slack-shared-message-url str)))
      (with-temp-buffer
        (insert str)
        (goto-char (1+ pos))
        (cl-letf (((symbol-function 'slack-open-url)
                   (lambda (url) (setq opened-url url))))
          (slack-shared-message-open)))
      (should (string= from-url opened-url)))))

;;; ---- Rate limiting ----

(ert-deftest slack-test-rate-limit-first-request-returns-zero ()
  (let ((slack-rate-limit-counters (make-hash-table :test 'equal)))
    (should (eq 0 (slack-rate-limit-delay 'tier-1)))))

(ert-deftest slack-test-rate-limit-under-limit-returns-zero ()
  (let ((slack-rate-limit-counters (make-hash-table :test 'equal)))
    (should (eq 0 (slack-rate-limit-delay 'tier-4)))
    (should (eq 0 (slack-rate-limit-delay 'tier-4)))
    (should (eq 0 (slack-rate-limit-delay 'tier-4)))))

(ert-deftest slack-test-rate-limit-at-limit-returns-positive ()
  (let ((slack-rate-limit-counters (make-hash-table :test 'equal)))
    (puthash 'tier-1 (cons 1 (float-time))
             slack-rate-limit-counters)
    (let ((delay (slack-rate-limit-delay 'tier-1)))
      (should (> delay 0)))))

(ert-deftest slack-test-rate-limit-expired-window-resets ()
  (let ((slack-rate-limit-counters (make-hash-table :test 'equal)))
    (puthash 'tier-1 (cons 100 (- (float-time) 120))
             slack-rate-limit-counters)
    (should (eq 0 (slack-rate-limit-delay 'tier-1)))))

(ert-deftest slack-test-rate-limit-reset ()
  (let ((slack-rate-limit-counters (make-hash-table :test 'equal)))
    (puthash 'tier-1 (cons 5 (float-time))
             slack-rate-limit-counters)
    (slack-rate-limit-reset 'tier-1)
    (should (null (gethash 'tier-1 slack-rate-limit-counters)))))

;;; ---- Room label and display ----

(ert-deftest slack-test-room-inc-unread-count ()
  (let ((room (make-instance 'slack-channel :id "C1" :name "test")))
    (should (eq 0 (oref room unread-count-display)))
    (slack-room-inc-unread-count room)
    (should (eq 1 (oref room unread-count-display)))
    (slack-room-inc-unread-count room)
    (should (eq 2 (oref room unread-count-display)))))

(ert-deftest slack-test-group-hidden-when-not-member ()
  (let ((non-member (make-instance 'slack-group
                                   :id "G1" :name "private"
                                   :is_member nil)))
    (should (slack-room-hidden-p non-member)))
  (let ((member (make-instance 'slack-group
                               :id "G2" :name "joined"
                               :is_member t)))
    (should-not (slack-room-hidden-p member))))

(ert-deftest slack-test-group-hidden-when-archived ()
  (let ((archived-member (make-instance 'slack-group
                                        :id "G1" :name "old"
                                        :is_member t
                                        :is_archived t)))
    (should (slack-room-hidden-p archived-member)))
  (let ((active-member (make-instance 'slack-group
                                      :id "G2" :name "active"
                                      :is_member t
                                      :is_archived nil)))
    (should-not (slack-room-hidden-p active-member))))

(ert-deftest slack-test-channel-hidden-when-archived ()
  (let ((archived (make-instance 'slack-channel
                                 :id "C1" :name "old"
                                 :is_archived t)))
    (should (slack-room-hidden-p archived)))
  (let ((active (make-instance 'slack-channel
                               :id "C2" :name "active"
                               :is_archived nil)))
    (should-not (slack-room-hidden-p active))))

(ert-deftest slack-test-im-open-p ()
  (let ((open (make-instance 'slack-im :id "D1" :user "U1")))
    (should (slack-room-open-p open)))
  (let ((frozen (make-instance 'slack-im :id "D2" :user "U2"
                               :is_frozen t)))
    (should-not (slack-room-open-p frozen)))
  (let ((deleted (make-instance 'slack-im :id "D3" :user "U3"
                                :is_user_deleted t)))
    (should-not (slack-room-open-p deleted))))

;;; ---- Request retry ----

(ert-deftest slack-test-request-retry-under-max ()
  (let ((req (slack-request-create "https://example.com"
                                   nil
                                   :type "GET"
                                   :success #'ignore)))
    (oset req retry-count 0)
    (should (slack-request-retry-failed-request-p
             req '(end-of-file) 'error))))

(ert-deftest slack-test-request-retry-rejects-post ()
  (let ((req (slack-request-create "https://example.com"
                                   nil
                                   :type "POST"
                                   :success #'ignore)))
    (oset req retry-count 0)
    (should-not (slack-request-retry-failed-request-p
                 req '(end-of-file) 'error))))

(ert-deftest slack-test-request-retries-invalid-auth-with-team-token ()
  (let* ((slack-token-preference (make-hash-table :test 'equal))
         (team (make-instance 'slack-team
                              :token "xoxc-team"
                              :enterprise-token "xoxe-enterprise"
                              :cookie "xoxd-cookie"))
         (authorizations nil)
         (success-data nil))
    (cl-letf (((symbol-function 'request)
               (lambda (_url &rest args)
                 (push (alist-get "Authorization"
                                  (plist-get args :headers)
                                  nil nil #'string=)
                       authorizations)
                 (funcall (plist-get args :success)
                          :data (if (= 1 (length authorizations))
                                    '(:ok :json-false :error "invalid_auth")
                                  '(:ok t)))
                 'response)))
      (slack-request
       (slack-request-create
        "https://example.com/api"
        team
        :success (cl-function
                  (lambda (&key data &allow-other-keys)
                    (setq success-data data))))))
    (should (equal '("Bearer xoxe-enterprise" "Bearer xoxc-team")
                   (nreverse authorizations)))
    (should (equal '(:ok t) success-data))))

(ert-deftest slack-test-request-recomputes-data-after-token-retry ()
  (let* ((slack-token-preference (make-hash-table :test 'equal))
         (team (make-instance 'slack-team
                              :token "xoxc-team"
                              :enterprise-token "xoxe-enterprise"
                              :cookie "xoxd-cookie"))
         (bodies nil))
    (cl-letf (((symbol-function 'request)
               (lambda (_url &rest args)
                 (push (plist-get args :data) bodies)
                 (funcall (plist-get args :success)
                          :data (if (= 1 (length bodies))
                                    '(:ok :json-false :error "invalid_auth")
                                  '(:ok t)))
                 'response)))
      (slack-request
       (slack-request-create
        "https://example.com/api"
        team
        :data (lambda (token) (format "token=%s" token))
        :success #'ignore)))
    (should (equal '("token=xoxe-enterprise" "token=xoxc-team")
                   (nreverse bodies)))))

;;; ---- Room mention count display ----

(ert-deftest slack-test-room-mention-count-display ()
  (slack-test-setup
    (oset team counts
          (slack-create-counts
           '(:threads (:has_unreads nil :mention_count 0)
             :channels ((:id "C11111" :has_unreads nil
                         :mention_count 0 :latest "1.0"))
             :mpims () :ims ())))
    (should (string= "" (slack-room-mention-count-display channel team)))
    (slack-counts-channel-set-mention-count (oref team counts) channel 5)
    (should (string= "(5)" (slack-room-mention-count-display channel team)))))

;;; ---- Thread subscription toggle ----

(require 'slack-thread-message-buffer)
(require 'slack-message-buffer)

(ert-deftest slack-test-select-window-advice-ignores-selected-window ()
  "Selecting the current window does not emit false cursor transitions."
  (let ((slack-current-buffer 'fake-buffer)
        (window (selected-window))
        events)
    (cl-letf (((symbol-function 'slack-buffer--subscribe-cursor-event)
               (lambda (_buffer _window _point type)
                 (push type events))))
      (should (eq window
                  (slack-advice-select-window
                   (lambda (target &optional _norecord) target)
                   window)))
      (should-not events))))

(ert-deftest slack-test-thread-toggle-subscription-from-non-thread-buffer ()
  "Toggling from a channel buffer resolves the thread of the message at point."
  (slack-test-setup
    (let ((reply (make-instance 'slack-message :type "message"
                                :ts "200.0" :thread_ts "100.0"))
          (parent (make-instance 'slack-message :type "message"
                                 :ts "100.0" :replies (list "200.0")))
          (plain (make-instance 'slack-message :type "message" :ts "300.0"))
          called)
      (dolist (m (list reply parent plain))
        (slack-room-push-message channel m team))
      (cl-letf (((symbol-function 'slack-thread-toggle-subscription-1)
                 (lambda (room ts tm) (setq called (list (oref room id) ts tm)))))
        (with-temp-buffer
          (setq-local slack-current-buffer
                      (make-instance 'slack-message-buffer :room-id channel-id :team-id (oref team id)))
          (cl-letf (((symbol-function 'slack-buffer-team) (lambda (_b) team))
                    ((symbol-function 'slack-buffer-room) (lambda (_b) channel)))
            ;; Text property wins.
            (insert (propertize "feed item" 'ts "200.0" 'thread-ts "100.0"))
            (goto-char (point-min))
            (slack-thread-toggle-subscription)
            (should (equal called (list channel-id "100.0" team)))
            ;; Reply without property: use the message's thread-ts.
            (erase-buffer) (setq called nil)
            (insert (propertize "reply" 'ts "200.0"))
            (goto-char (point-min))
            (slack-thread-toggle-subscription)
            (should (equal called (list channel-id "100.0" team)))
            ;; Thread parent: use its own ts.
            (erase-buffer) (setq called nil)
            (insert (propertize "parent" 'ts "100.0"))
            (goto-char (point-min))
            (slack-thread-toggle-subscription)
            (should (equal called (list channel-id "100.0" team)))
            ;; Message without thread: user-error.
            (erase-buffer) (setq called nil)
            (insert (propertize "plain" 'ts "300.0"))
            (goto-char (point-min))
            (should-error (slack-thread-toggle-subscription) :type 'user-error)
            (should-not called)))))))

(if noninteractive
    (ert-run-tests-batch-and-exit)
  (ert t))

;;; test-suite.el ends here
