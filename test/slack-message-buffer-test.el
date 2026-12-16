;;; slack-message-buffer-test.el --- message buffer tests -*- lexical-binding: t; -*-

;; Covers redraws of the channel buffer: an async redraw must not move
;; point, since user fetches and other background work trigger them
;; while the user is scrolling.

(require 'ert)
(require 'eieio)
(require 'slack-message-buffer)
(require 'slack-block)

(ert-deftest slack-message-buffer-test-redraw-keeps-point ()
  "Redrawing the buffer keeps point on the message it was on.
Deleting the drawn history used to leave point at `point-min', so a
background redraw (for instance when a lazy user fetch completed)
yanked the cursor to the beginning of the buffer mid-scroll."
  (slack-test-with-registered-team (team channel)
    (slack-room-set-messages
     channel
     (mapcar #'(lambda (n)
                 (slack-test-message team channel (slack-test-ts n)
                                     (format "message %s" n)))
             (number-sequence 1 5))
     team)
    (slack-room-add-range channel (slack-test-ts 1) (slack-test-ts 5))
    (let ((buffer (slack-create-message-buffer channel "" team)))
      (slack-buffer-init-buffer buffer)
      (with-current-buffer (slack-buffer-buffer buffer)
        (slack-buffer-goto (slack-test-ts 3))
        (should (equal (slack-test-ts 3) (slack-get-ts)))
        (slack-buffer-redraw buffer)
        (should (equal (slack-test-ts 3) (slack-get-ts)))))))

(ert-deftest slack-message-buffer-test-redraw-keeps-prompt-position ()
  "A redraw keeps point relative to the prompt when it was in the input area."
  (slack-test-with-registered-team (team channel)
    (slack-room-set-messages
     channel
     (mapcar #'(lambda (n)
                 (slack-test-message team channel (slack-test-ts n)
                                     (format "message %s" n)))
             (number-sequence 1 3))
     team)
    (slack-room-add-range channel (slack-test-ts 1) (slack-test-ts 3))
    (let ((buffer (slack-create-message-buffer channel "" team)))
      (slack-buffer-init-buffer buffer)
      (with-current-buffer (slack-buffer-buffer buffer)
        (goto-char (point-max))
        (let ((offset-from-end (- (point-max) (point))))
          (slack-buffer-redraw buffer)
          (should (= offset-from-end (- (point-max) (point)))))))))

;;;; Marking as read

(defmacro slack-message-buffer-test-with-requests (bindings &rest body)
  "Run BODY with a room of five messages, recording the requests sent.
BINDINGS is (TEAM ROOM OBJECT SENT).  TEAM marks messages as read immediately,
ROOM was read up to its second message, OBJECT is its undrawn message buffer,
and SENT holds the names of the API methods called, newest first."
  (declare (indent 1) (debug t))
  (pcase-let ((`(,team ,room ,object ,sent) bindings))
    `(slack-test-with-registered-team (,team ,room)
       (let ((,sent nil))
         (cl-letf (((symbol-function 'slack-request)
                    (lambda (req &rest _)
                      (push (file-name-nondirectory (oref req url)) ,sent)
                      req)))
           (oset ,team mark-as-read-immediately t)
           (oset ,team animate-image t)
           (oset ,room is-member t)
           (oset ,room last-read (slack-test-ts 2))
           (slack-room-set-messages
            ,room
            (mapcar (lambda (n)
                      (slack-test-message ,team ,room (slack-test-ts n)
                                          (format "message %s" n)))
                    (number-sequence 1 5))
            ,team)
           (slack-room-add-range ,room (slack-test-ts 1) (slack-test-ts 5))
           (let ((,object (slack-create-message-buffer ,room "" ,team)))
             ,@body))))))

(defun slack-message-buffer-test-show (object)
  "Show OBJECT's buffer in the selected window, as a redisplay would see it."
  (let ((buffer (slack-buffer-buffer object)))
    (set-window-buffer (selected-window) buffer)
    (with-current-buffer buffer
      (run-hook-with-args 'window-buffer-change-functions
                          (selected-window)))))

(ert-deftest slack-message-buffer-test-hidden-buffer-sends-nothing ()
  "Looking up, drawing and redrawing a hidden buffer leaves it unread."
  (slack-message-buffer-test-with-requests (team room object sent)
    (slack-buffer-buffer object)
    (slack-buffer-buffer object)
    (slack-buffer-redraw object)
    (slack-user--refresh-visible-buffers "U11111" team)
    (should-not sent)
    (should (equal (slack-test-ts 2) (oref room last-read)))))

(ert-deftest slack-message-buffer-test-hidden-buffer-message-stays-unread ()
  "A message that arrives in a hidden buffer is drawn but not marked read."
  (slack-message-buffer-test-with-requests (team room object sent)
    (slack-buffer-buffer object)
    (slack-buffer-update
     object (slack-test-message team room (slack-test-ts 6) "new"))
    (should-not sent)
    (should (equal (slack-test-ts 2) (oref room last-read)))))

(ert-deftest slack-message-buffer-test-showing-marks-once ()
  "Showing the buffer marks its newest message read, once."
  (slack-message-buffer-test-with-requests (_team room object sent)
    (save-window-excursion
      (slack-message-buffer-test-show object)
      (should (equal (slack-test-ts 5) (oref room last-read)))
      (slack-message-buffer-test-show object)
      (slack-buffer-redraw object)
      (should (equal '("client.counts" "conversations.mark") sent)))))

(ert-deftest slack-message-buffer-test-visible-buffer-marks-new-message ()
  "A message that arrives in a visible buffer is marked read."
  (slack-message-buffer-test-with-requests (team room object sent)
    (save-window-excursion
      (slack-message-buffer-test-show object)
      (setq sent nil)
      (slack-buffer-update
       object (slack-test-message team room (slack-test-ts 6) "new"))
      (should (equal (slack-test-ts 6) (oref room last-read)))
      (should (equal '("client.counts" "conversations.mark") sent)))))

(ert-deftest slack-message-buffer-test-edit-keeps-read-mark ()
  "An edit of an older message does not move the read mark back."
  (slack-message-buffer-test-with-requests (team room object sent)
    (save-window-excursion
      (slack-message-buffer-test-show object)
      (setq sent nil)
      (slack-buffer-update
       object (slack-test-message team room (slack-test-ts 3) "edited")
       :replace t)
      (should-not sent)
      (should (equal (slack-test-ts 5) (oref room last-read))))))

(ert-deftest slack-message-buffer-test-history-landing-marks-read ()
  "History that lands while the buffer is visible is marked read."
  (slack-message-buffer-test-with-requests (team room object sent)
    (save-window-excursion
      (slack-message-buffer-test-show object)
      (setq sent nil)
      (slack-room-push-message
       room (slack-test-message team room (slack-test-ts 6) "late") team)
      (slack-room-add-range room (slack-test-ts 1) (slack-test-ts 6))
      (with-current-buffer (slack-buffer-buffer object)
        (slack-message-buffer-render-history-state
         object (oref room history-state)))
      (should (equal (slack-test-ts 6) (oref room last-read)))
      (should (equal '("client.counts" "conversations.mark") sent)))))

(ert-deftest slack-message-buffer-test-preview-marks-only-when-selected ()
  "A buffer previewed from the minibuffer is marked only once it is chosen."
  (slack-message-buffer-test-with-requests (_team room object sent)
    (save-window-excursion
      (cl-letf (((symbol-function 'active-minibuffer-window)
                 #'minibuffer-window))
        (slack-message-buffer-test-show object))
      (should-not sent)
      (with-current-buffer (slack-buffer-buffer object)
        (run-hook-with-args 'window-selection-change-functions
                            (selected-window)))
      (should (equal (slack-test-ts 5) (oref room last-read))))))

(ert-deftest slack-message-buffer-test-mark-unread-survives-selection ()
  "Marking a message unread holds when the window is selected again."
  (slack-message-buffer-test-with-requests (_team room object _sent)
    (save-window-excursion
      (slack-message-buffer-test-show object)
      (slack-buffer-update-mark-request object (slack-test-ts 3))
      (with-current-buffer (slack-buffer-buffer object)
        (run-hook-with-args 'window-selection-change-functions
                            (selected-window)))
      (should (equal (slack-test-ts 3) (oref room last-read))))))

(ert-deftest slack-message-buffer-test-showing-respects-hover-marking ()
  "Without immediate marking, showing the buffer marks nothing."
  (slack-message-buffer-test-with-requests (team room object sent)
    (oset team mark-as-read-immediately nil)
    (save-window-excursion
      (slack-message-buffer-test-show object)
      (should-not sent)
      (should (equal (slack-test-ts 2) (oref room last-read))))))

;;; slack-message-buffer-test.el ends here
