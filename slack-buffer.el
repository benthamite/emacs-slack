;;; slack-buffer.el --- slack buffer                  -*- lexical-binding: t; -*-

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

(require 'button)
(require 'color)
(require 'eieio)
(require 'lui)
(require 'slack-util)
(require 'slack-room)
(require 'slack-image)
(require 'slack-message-formatter)
(require 'slack-page-state)
(require 'slack-message-fold)
(require 'dash)
(declare-function emojify-mode "emojify")
(declare-function emojify-redisplay-emojis-in-region "emojify")
(declare-function slack-open-message "slack-message-buffer")
(declare-function slack-open-url-or-browse-url "slack-room-buffer" (url))
(declare-function yank-media-handler "yank-media" (types handler))
(declare-function url-unhex-string "url-util" (str &optional allow-newlines))

(defvar slack-buffer-function)
(defvar slack-completing-read-function)
(defvar-local slack-current-buffer nil)
(defvar-local slack-buffer-page-retry-function nil
  "Function used to retry the current remote page request.")
(defvar-local slack-buffer-page-presentation-token nil
  "Identity token for the current logical remote-page presentation.")
(defvar lui-prompt-string "> ")
(defvar slack-typing-visibility)

(defcustom slack-default-directory
  (expand-file-name (concat (or (getenv "HOME") "~") "/"))
  "Default directory at Slack Buffer."
  :type 'string
  :group 'slack)

(defvar slack-mode-map
  (let ((map (make-sparse-keymap)))
    ;; (define-key map (kbd "C-s C-r") #'slack-room-update-messages)
    ;; (define-key map (kbd "C-s C-b") #'slack-message-write-another-buffer)
    (define-key map (kbd "C-c C-f") #'slack-file-attach)
    map))
;; Ensure the binding survives even if user config (e.g. general.el)
;; pre-creates slack-mode-map before this file is loaded.
(define-key slack-mode-map (kbd "C-c C-f") #'slack-file-attach)

(defvar slack-load-more-keymap
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'slack-load-more-message)
    map))

(defvar slack-message-keymap
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "r") #'slack-thread-reply)
    (define-key map (kbd "t") #'slack-thread-show-or-create)
    (define-key map (kbd "q") #'slack-quote-and-reply)
    (define-key map (kbd "e") #'slack-message-edit)
    (define-key map (kbd "d") #'slack-message-delete)
    (define-key map (kbd "h") #'slack-message-share)
    (define-key map (kbd "k") #'slack-message-copy-link)
    (define-key map (kbd "i") #'slack-message-copy-id)
    (define-key map (kbd "s") #'slack-message-toggle-save)
    (define-key map (kbd "T") #'slack-message-toggle-todo)
    (define-key map (kbd "b") #'slack-jump-to-browser)
    (define-key map (kbd "U") #'slack-thread-toggle-subscription)
    (define-key map (kbd "!") #'slack-message-add-reaction)
    (define-key map (kbd "=") #'slack-message-remove-reaction)
    (define-key map (kbd "L") #'slack-message-redisplay)
    map)
  "Keymap active on rendered Slack message regions.
Applies on messages, including inner buttons, but not on the input prompt.
Inner button bindings take precedence over message commands.
Letter keys invoke message-level actions; see `slack-menu' for the
full command index.")

(defvar-local slack-buffer-message-keymap nil
  "Buffer-local keymap attached to rendered message regions.
When non-nil, `slack-buffer--apply-message-keymap' uses this map
instead of `slack-message-keymap'.  Modes that want mode-specific
message-region bindings set this to a keymap whose parent is
`slack-message-keymap', so keys left unbound fall back to the
shared message commands.")

(defun slack-buffer--apply-message-keymap (str)
  "Attach message commands to STR, preserving inner button bindings.
Use `slack-buffer-message-keymap' when set, or `slack-message-keymap'.
Return STR."
  (let ((map (or slack-buffer-message-keymap slack-message-keymap))
        (pos 0)
        (len (length str)))
    (while (< pos len)
      (let ((next (or (next-single-property-change pos 'keymap str) len)))
        (put-text-property pos next 'keymap
                           (slack-buffer--compose-message-keymap
                            (get-text-property pos 'keymap str) map)
                           str)
        (setq pos next))))
  str)

(defun slack-buffer--compose-message-keymap (inner map)
  "Compose INNER bindings with message MAP without changing either map."
  (cond ((null inner) map)
        ((or (eq inner map) (eq (keymap-parent inner) map)) inner)
        (t (make-composed-keymap inner map))))

(defun slack-buffer--keymap-rendered-messages ()
  "Keep message commands available throughout fully formatted output."
  (let ((map (or slack-buffer-message-keymap slack-message-keymap))
        (pos (point-min)))
    (while (< pos (point-max))
      (let ((end (next-single-property-change pos 'ts nil (point-max))))
        (when (get-text-property pos 'ts)
          (let ((start pos))
            (while (< start end)
              (let ((next (next-single-property-change start 'keymap nil end)))
                (put-text-property
                 start next 'keymap
                 (slack-buffer--compose-message-keymap
                  (get-text-property start 'keymap) map))
                (setq start next))))
          (dolist (overlay (overlays-in pos end))
            (when-let ((inner (overlay-get overlay 'keymap)))
              (unless (eq (keymap-parent inner) map)
                (overlay-put
                 overlay 'keymap
                 (make-composed-keymap
                  (delq nil (list inner
                                  (get-text-property (overlay-start overlay)
                                                     'local-map)
                                  (get-text-property (overlay-start overlay)
                                                     'keymap)))
                  map))))))
        (setq pos end)))))

(defvar-local slack-buffer--loading-more-p nil
  "Non-nil while an async load-more request is in flight.")

(defun slack-buffer--maybe-load-more-at-end ()
  "Auto-load more content when point is near the end of the buffer."
  (when (and slack-current-buffer
             (not slack-buffer--loading-more-p)
             (>= (point) (- (point-max) 2))
             (ignore-errors
               (slack-buffer-has-next-page-p slack-current-buffer)))
    (slack-buffer-load-more slack-current-buffer)))

(defun slack--register-yank-media-handlers ()
  "Register clipboard media handlers for Slack buffers."
  (when (fboundp 'yank-media-handler)
    (yank-media-handler "image/.*" #'slack--yank-media-handler)
    (yank-media-handler 'text/uri-list #'slack--yank-media-uri-handler)))

;; to have working link buttons
;; https://github.com/emacs-slack/emacs-slack/issues/547#issuecomment-1542119271
(advice-add 'lui-buttonize-urls :before-until
            (lambda () (derived-mode-p 'slack-mode 'slack-buffer-mode)))

(define-derived-mode slack-mode lui-mode "Slack"
  ""
  (setq-local default-directory slack-default-directory)
  (lui-set-prompt lui-prompt-string)
  (setq lui-input-function 'slack-message--send)
  (setq-local lui-fill-type nil)
  (slack--register-yank-media-handlers))

(define-derived-mode slack-info-mode lui-mode "Slack Info"
  ""
  (setq-local default-directory slack-default-directory)
  (lui-set-prompt lui-prompt-string))

(defcustom slack-buffer-emojify nil
  "Show emoji with `emojify' if true."
  :type 'boolean
  :group 'slack)

(defcustom slack-buffer-create-on-notify nil
  "Create a room buffer when notification received if it does not yet exist."
  :type 'boolean
  :group 'slack)

(defcustom slack-loading-message-string "(loading message...)"
  "Shown in place of a message while it is being fetched.

Buffers that populate messages asynchronously (the activity feed
and the saved-for-later buffer) render this until the real content
arrives."
  :type 'string
  :group 'slack)

(defcustom slack-unavailable-message-string "(message unavailable)"
  "Shown when a message cannot be retrieved.

A saved message can disappear from Slack (deleted, or from a
channel the team lost access to); this replaces its loading
placeholder so the buffer does not wait forever."
  :type 'string
  :group 'slack)

(defmacro slack-buffer-widen (&rest body)
  "Execute BODY with all narrowing removed, restoring state on exit."
  `(save-excursion
     (save-restriction
       (widen)
       ,@body)))

(defmacro slack-buffer-with-deferred-hooks (&rest body)
  "Execute BODY with lui output hooks deferred, then apply once.
Temporarily disables `lui-pre-output-hook' and
`lui-post-output-hook' during BODY so that bulk `lui-insert'
calls avoid per-insert hook overhead.  After BODY completes, the
saved hooks run once over the full inserted region.

WARNING: Hook lists are captured at entry and restored verbatim.
If code inside BODY adds buffer-local hooks (e.g. via a mode
function), those additions are lost on restore.  Do not call
mode-initialization functions inside this macro."
  (declare (indent 0) (debug t))
  `(let ((slack--saved-pre lui-pre-output-hook)
         (slack--saved-post lui-post-output-hook)
         (slack--start (marker-position lui-output-marker)))
     (setq-local lui-pre-output-hook nil)
     (setq-local lui-post-output-hook nil)
     (unwind-protect
         (progn ,@body)
       (setq-local lui-pre-output-hook slack--saved-pre)
       (setq-local lui-post-output-hook slack--saved-post)
       (slack-buffer--run-deferred-hooks slack--start))))

(defun slack-buffer--run-deferred-hooks (start)
  "Run saved lui output hooks once over the region from START to point-max.
`inhibit-read-only' is bound because `lui-insert' marks output
text as read-only before returning, yet the deferred hooks need
to modify text properties (faces, buttons, display)."
  (let ((inhibit-read-only t))
    (save-excursion
      (save-restriction
        (widen)
        (narrow-to-region start (point-max))
        (goto-char (point-min))
        (run-hooks 'lui-pre-output-hook)
        (run-hooks 'lui-post-output-hook)))))

(defvar slack-buffer-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-f") #'slack-file-attach)
    map)
  "Keymap for `slack-buffer-mode'.")
;; Ensure the binding survives even if user config pre-creates the keymap.
(define-key slack-buffer-mode-map (kbd "C-c C-f") #'slack-file-attach)

(define-derived-mode slack-buffer-mode lui-mode "Slack Buffer"
  (setq-local default-directory slack-default-directory)
  (add-hook 'lui-pre-output-hook 'slack-buffer-buttonize-link nil t)
  (add-hook 'lui-pre-output-hook 'slack-add-face-lazy nil t)
  (add-hook 'lui-post-output-hook 'slack-display-image t t)
  (add-hook 'lui-post-output-hook 'slack-buffer--keymap-rendered-messages t t)
  (add-hook 'lui-pre-output-hook 'slack-handle-lazy-user-name nil t)
  (add-hook 'lui-pre-output-hook 'slack-handle-lazy-conversation-name nil t)
  (slack-buffer-enable-emojify)
  (lui-set-prompt " ")
  (setq-local lui-fill-type nil)
  (slack--register-yank-media-handlers))

(defclass slack-buffer ()
  ((team-id :initarg :team-id :type (or null string))
   (buf :initarg :buf :initform nil))
  :abstract t)

(cl-defmethod slack-buffer-name ((_this slack-buffer))
  "Return the display buffer name for the buffer."
  (error "Implement this"))

(cl-defmethod slack-buffer-key ((_class (subclass slack-buffer)) &rest _args)
  "Return the class-level buffer key for the buffer."
  (error "Implement this"))

(cl-defmethod slack-buffer-key ((_this slack-buffer))
  "Return the lookup key identifying the buffer for the buffer."
  (error "Implement this"))

(cl-defmethod slack-team-buffer-key ((_class (subclass slack-buffer)))
  "Return the team-scoped class-level buffer key for the buffer."
  (error "Implement this"))

(cl-defmethod slack-team-buffer-key ((this slack-buffer))
  "Return the team-scoped buffer key for THIS buffer."
  (slack-team-buffer-key (eieio-object-class-name this)))

(cl-defmethod slack-buffer-find ((class (subclass slack-buffer)) team &rest args)
  "Find and return the buffer of CLASS for TEAM matching ARGS, or nil."
  (let* ((key (apply #'slack-buffer-key class args))
         (ht (or (slot-value team (slack-team-buffer-key class))
                 (make-hash-table :test #'equal))))
    (gethash key ht)))

(defvar slack-buffer--team-cache
  (make-hash-table :test 'eq :weakness 'key)
  "Maps a `slack-buffer' instance to its `slack-team'.
Used as a fallback when the team cannot be resolved via
`slack-team-find' (for example, when the team's id slot has not
been populated because rtm.connect never completed).")

(defun slack-buffer-cache-team (buffer team)
  "Associate BUFFER with TEAM in `slack-buffer--team-cache'."
  (when (and buffer team)
    (puthash buffer team slack-buffer--team-cache)))

(cl-defmethod slack-buffer-team ((this slack-buffer))
  "Return the `slack-team' associated with the buffer THIS."
  (or (when-let ((id (oref this team-id)))
        (slack-team-find id))
      (gethash this slack-buffer--team-cache)))

(declare-function slack-file-find "slack-file")
(declare-function slack-file-download "slack-file")

(cl-defmethod slack-buffer-download-file ((this slack-buffer) file-id)
  (slack-if-let* ((team (slack-buffer-team this))
                  (file (slack-file-find file-id team)))
      (slack-file-download file team)))

(cl-defmethod slack-team-set-buffer ((this slack-buffer))
  "Store THIS in its team's buffer hash table keyed by its buffer key."
  (when-let ((team (slack-buffer-team this)))
    (let* ((key (slack-buffer-key this))
           (ht (or (let ((ht (slot-value team (slack-team-buffer-key this))))
                     (and (hash-table-p ht) ht))
                   (make-hash-table :test #'equal))))
      (puthash key this ht)
      (setf (slot-value team (slack-team-buffer-key this))
            ht))))

(cl-defmethod slack-buffer-buffer ((this slack-buffer))
  "Return the live Emacs buffer for THIS, initializing it if needed."
  (or (let ((buf (and (slot-boundp this 'buf)
                      (oref this buf))))
        (and (buffer-live-p buf) buf))
      (slack-buffer-init-buffer this)))

(cl-defmethod slack-buffer-set-current-buffer ((this slack-buffer))
  "Set the buffer-local `slack-current-buffer' to THIS."
  (setq-local slack-current-buffer this))

(cl-defmethod slack-buffer-init-buffer :before ((this slack-buffer))
  "Initialize and return the display buffer for the buffer."
  (slack-team-set-buffer this)
  (slack-if-let* ((name (slack-buffer-name this)))
      (let ((buf (generate-new-buffer name)))
        (oset this buf buf)
        buf)))

(cl-defmethod slack-buffer-init-buffer ((this slack-buffer))
  "Initialize and return the display buffer for THIS buffer."
  (oref this buf))

(cl-defmethod slack-buffer-init-buffer :after ((this slack-buffer))
  "Initialize and return the display buffer for the buffer."
  (when-let* ((buf (and (slot-boundp this 'buf) (oref this buf)))
              ((buffer-live-p buf)))
    (with-current-buffer buf
      (add-hook 'kill-buffer-hook (slack-buffer-create-kill-hook this) nil t))))

(cl-defmethod slack-buffer-kill-buffer-window ((this slack-buffer))
  "Kill the buffer for THIS and clean up its window.
Use `quit-restore-window' so that windows created by
`display-buffer' are deleted, while pre-existing windows restore
their previous buffer."
  (let ((b (slack-buffer-buffer this)))
    (when (and b (buffer-live-p b))
      (let ((w (get-buffer-window b)))
        (if (window-live-p w)
            (quit-restore-window w 'kill)
          (kill-buffer b))))))

(cl-defmethod slack-buffer-close-after-send ((this slack-buffer))
  "Close THIS buffer once the server has confirmed the send."
  (slack-buffer-kill-buffer-window this))

(cl-defmethod slack-buffer-send-message-failed ((this slack-buffer) &optional err)
  "Report a failed send from THIS buffer, keeping the typed text.
ERR is the API error payload or transport error, when available."
  (let ((reason (or (and (listp err) (plist-get err :error)) err)))
    (message "Slack: message not sent%s; your text is still in %s"
             (if reason (format " (%s)" reason) "")
             (buffer-name (slack-buffer-buffer this)))))

(cl-defmethod slack-buffer-create-kill-hook ((this slack-buffer))
  "Return a `kill-buffer-hook' that removes THIS from its team's buffer table."
  #'(lambda ()
      (with-demoted-errors "slack-buffer-create-kill-hook: there was an error %S"
        (let* ((key (slack-buffer-key this))
               (team (slack-buffer-team this))
               (ht (slot-value team (slack-team-buffer-key this))))
          (when (hash-table-p ht)
            (remhash key ht))))))

(defvar slack-debug nil)

(cl-defmethod slack-buffer-display ((this slack-buffer))
  "Display the Emacs buffer for THIS via `slack-buffer-function'."
  (if slack-debug
      (funcall slack-buffer-function (slack-buffer-buffer this))
    (condition-case err
        (funcall slack-buffer-function (slack-buffer-buffer this))
      (error (progn
               (when (buffer-live-p (oref this buf))
                 (kill-buffer (oref this buf)))
               (with-demoted-errors "slack-buffer-display swallowed error: %s"
                 (slack-log (format "Backtrace: %S" (with-output-to-string (backtrace)))
                            (slack-buffer-team this)
                            :level 'error))
               (signal (car err) (cdr err)))))))

(defun slack-buffer-page-retry (&optional _button)
  "Retry the failed remote page displayed in the current buffer."
  (interactive)
  (if (functionp slack-buffer-page-retry-function)
      (funcall slack-buffer-page-retry-function)
    (user-error "This Slack page cannot be retried")))

(defun slack-buffer-remove-page-status (_object)
  "Remove all shared remote-page status rows for OBJECT in the current buffer."
  (let ((inhibit-read-only t)
        (position (point-min)))
    (while (< position (point-max))
      (let ((next (next-single-property-change
                   position 'slack-page-status nil (point-max))))
        (if (get-text-property position 'slack-page-status)
            (delete-region position next)
          (setq position next))))))

(defun slack-buffer-insert-page-status (object state)
  "Insert OBJECT's shared loading or failure row from STATE."
  (slack-buffer-remove-page-status object)
  (let ((status (slack-page-state-status state))
        (start (point)))
    (pcase status
      ('loading (insert "Loading Slack data…\n"))
      ('refreshing (insert "Refreshing Slack data…\n"))
      ('failed
       (insert (format "Slack request failed%s  "
                       (if (slack-page-state-error state)
                           (format ": %s" (slack-page-state-error state))
                         "")))
       (insert-text-button "Retry" 'action #'slack-buffer-page-retry
                           'follow-link t)
       (insert "\n")))
    (when (< start (point))
      (put-text-property start (point) 'slack-page-status status))))

(defun slack-buffer-present-page
    (object state loader renderer &optional refresh on-ready on-error)
  "Display OBJECT from STATE, then invoke LOADER and RENDERER.
REFRESH reloads ready data while coalescing in-flight work.  ON-READY and
ON-ERROR are terminal callbacks for the current request generation.  LOADER's
error continuation accepts API errors or variadic transport error arguments.
Synchronous setup errors fail a begun generation and are then re-signaled."
  (let ((generation (slack-page-state-begin state refresh))
        (token (cons state nil))
        buffer
        visual-milestone
        presentation-installed-p
        error-registered-p)
    (cl-labels
        ((active-p ()
           (and presentation-installed-p
                (buffer-live-p buffer)
                (slot-boundp object 'buf)
                (eq buffer (oref object buf))
                (eq token
                    (buffer-local-value
                     'slack-buffer-page-presentation-token buffer))))
         (milestone ()
           (list (slack-page-state-generation state)
                 (slack-page-state-committed-generation state)
                 (slack-page-state-status state)))
         (render (_rendered-state)
           (when (active-p)
             (let ((current-milestone (milestone)))
               (unless (equal current-milestone visual-milestone)
                 (setq visual-milestone current-milestone)
                 (with-current-buffer buffer
                   (funcall renderer object state))))))
         (ready (ready-state)
           (when (active-p)
             (unwind-protect
                 (render ready-state)
               (when (and (active-p) (functionp on-ready))
                 (funcall on-ready ready-state)))))
         (failed (failed-state error)
           (when (active-p)
             (unwind-protect
                 (render failed-state)
               (when (and (active-p) (functionp on-error))
                 (funcall on-error failed-state error)))))
         (retry ()
           (slack-buffer-present-page
            object state loader renderer t on-ready on-error))
         (report-terminal-error (setup-error)
           (condition-case callback-error
               (cond
                ((not presentation-installed-p)
                 (when (functionp on-error)
                   (funcall on-error state setup-error)))
                ((active-p) (failed state setup-error)))
             (error
              (display-warning
               'slack-buffer
               (format "Page terminal callback failed: %S" callback-error)
               :error))))
         (fail-current (setup-error)
           (when (and generation
                      (= generation (slack-page-state-generation state))
                      (slack-page-state-in-flight-p state)
                      (slack-page-state-fail state generation setup-error)
                      (not error-registered-p))
             (report-terminal-error setup-error))))
      (condition-case setup-error
          (progn
            (setq buffer (slack-buffer-buffer object))
            (with-current-buffer buffer
              (setq-local slack-buffer-page-presentation-token token)
              (setq-local slack-buffer-page-retry-function #'retry)
              (setq presentation-installed-p t)
              (render state))
            (slack-buffer-display object)
            (slack-page-state-on-commit state #'render)
            (slack-page-state-on-ready state #'ready)
            (slack-page-state-on-error state #'failed)
            (setq error-registered-p t)
            (when generation
              (funcall
               loader generation
               (lambda (value continuation has-more &optional defer-ready)
                 (slack-page-state-commit
                  state generation value continuation has-more defer-ready))
               (lambda (&rest errors)
                 (slack-page-state-fail
                  state generation
                  (slack-buffer--normalize-page-error errors))))))
        (error
         (fail-current setup-error)
         (signal (car setup-error) (cdr setup-error)))))))

(defun slack-buffer--normalize-page-error (arguments)
  "Return one concise page error value from transport ARGUMENTS."
  (if (= 1 (length arguments))
      (car arguments)
    (ignore (plist-get arguments :response)
            (plist-get arguments :data))
    (or (slack-buffer--safe-page-error-value
         (plist-get arguments :error-thrown))
        (slack-buffer--safe-page-error-value
         (plist-get arguments :symbol-status))
        "Slack transport error")))

(defun slack-buffer--safe-page-error-value (value)
  "Return a safe scalar error summary extracted from VALUE."
  (cond
   ((or (stringp value) (numberp value) (and value (symbolp value))) value)
   ((consp value)
    (let ((detail (if (atom (cdr value)) (cdr value) (cadr value))))
      (when (or (stringp detail)
                (numberp detail)
                (and detail (symbolp detail)))
        detail)))))

(defun slack-buffer-separator ()
  "Return a propertized string that renders as a thin horizontal rule."
  (propertize " \n"
              'display '(space :width text :height (1))
              'face '(:underline (:style line :color "gray50"))
              'slack-separator t))

(defvar slack-emoji-master)

(defun slack-buffer--render-native-emoji (beg end)
  "Set display properties to render :shortcode: as Unicode emoji.
Scans between BEG and END for patterns matching entries in
`slack-emoji-master' and overlays a `display' property so the
shortcode renders as its Unicode glyph.  The underlying buffer
text remains unchanged."
  (when (and (boundp 'slack-emoji-master)
             (< 0 (hash-table-count slack-emoji-master)))
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char beg)
        (while (re-search-forward ":\\([a-zA-Z0-9_+-]+\\):" end t)
          (let ((char (gethash (match-string 0) slack-emoji-master)))
            (when (stringp char)
              (put-text-property (match-beginning 0) (match-end 0)
                                 'display char))))))))

(defun slack-buffer--render-native-emoji-string (str)
  "Return STR with `display' properties for :shortcode: emoji.
Works on a propertized string so that emoji display widths are
correct before the string is inserted into the buffer."
  (when (and (boundp 'slack-emoji-master)
             (< 0 (hash-table-count slack-emoji-master)))
    (let ((start 0))
      (while (string-match ":\\([a-zA-Z0-9_+-]+\\):" str start)
        (let ((char (gethash (match-string 0 str) slack-emoji-master)))
          (if (stringp char)
              (progn
                (put-text-property (match-beginning 0) (match-end 0)
                                   'display char str)
                (setq start (match-end 0)))
            (setq start (match-end 0)))))))
  str)

(defun slack-buffer--emojify-chunked (beg end)
  "Redisplay emojis between BEG and END in chunks.
`emojify-redisplay-emojis-in-region' silently skips regions
larger than 5000 characters, so we walk the buffer in
line-aligned strides to stay under that limit."
  (save-excursion
    (goto-char beg)
    (while (< (point) end)
      (let* ((chunk-start (point))
             (chunk-end (min end (+ chunk-start 4000))))
        (goto-char chunk-end)
        (unless (eobp) (forward-line 1))
        (with-demoted-errors "emojify redisplay: %S"
          (emojify-redisplay-emojis-in-region chunk-start (point)))))))

(cl-defmethod slack-buffer-insert ((this slack-buffer) message &optional not-tracked-p)
  "Insert a rendered representation of THIS buffer into the current buffer.
MESSAGE is the message argument.
NOT-TRACKED-P is the not-tracked-p argument."
  (let ((lui-time-stamp-format "[%Y-%m-%d %H:%M] ")
        (lui-time-stamp-time (slack-message-time-stamp message))
        (team (slack-buffer-team this))
        (beg (marker-position lui-output-marker)))
    (lui-insert-with-text-properties
     (slack-buffer--apply-message-keymap
      (slack-buffer--render-native-emoji-string
       (slack-message-to-string message team)))
     'not-tracked-p not-tracked-p
     'ts (slack-ts message)
     'slack-last-ts lui-time-stamp-last
     'cursor-sensor-functions '(slack-buffer-subscribe-cursor-event))
    (lui-insert "" t)
    (slack-message-fold--maybe-auto-fold beg (marker-position lui-output-marker))
    (when (and team (slack-team-animate-image-p team))
      (slack-buffer-animate-images (slack-buffer-buffer this)))))

(defun slack-load-more-message ()
  "Load more history for the current Slack buffer."
  (interactive)
  (slack-if-let* ((buffer slack-current-buffer))
      (slack-buffer-load-more buffer)))

(cl-defmethod slack-buffer-insert-load-more ((_this slack-buffer))
  "Insert a clickable \"(load more)\" marker at point."
  (let ((str (propertize "(load more)\n"
                         'face '(:underline t :weight bold)
                         'keymap slack-load-more-keymap
                         'loading-message t)))
    (let ((lui-time-stamp-position nil))
      (lui-insert str t))))

(cl-defmethod slack-buffer-loading-message-end-point ((_this slack-buffer))
  "Return the buffer position where the loading indicator ends in the buffer."
  (next-single-property-change (point-min) 'loading-message))

(cl-defmethod slack-buffer-delete-load-more-string ((this slack-buffer))
  "Remove the \"load more\" marker from the buffer for THIS buffer."
  (let ((loading-message-end
         (slack-buffer-loading-message-end-point this)))
    (delete-region (point-min) loading-message-end)))

(cl-defmethod slack-buffer-prepare-marker-for-history ((_this slack-buffer))
  "Position point so history can be inserted in the buffer."
  (set-marker lui-output-marker (point-min)))

(cl-defmethod slack-buffer-insert--history ((this slack-buffer))
  "Insert loaded history items into the buffer for THIS buffer."
  (if (slack-buffer-has-next-page-p this)
      (slack-buffer-insert-load-more this)
    (let ((lui-time-stamp-position nil))
      (lui-insert "(no more messages)\n")))

  (slack-buffer-insert-history this))

(cl-defmethod slack-buffer-load-more ((this slack-buffer))
  "Fetch additional history to display in THIS buffer.
The in-flight flag is reset on success, on request failure, and on
insertion errors, so one failed request does not permanently disable
load-more for the buffer.  The buffer captured at call time is
re-checked for liveness, so a buffer killed while the request is in
flight is left dead instead of being re-created."
  (when (and (slack-buffer-has-next-page-p this)
             (not slack-buffer--loading-more-p))
    (setq slack-buffer--loading-more-p t)
    (let ((buf (current-buffer)))
      (cl-labels
          ((reset-loading-flag ()
             (when (buffer-live-p buf)
               (with-current-buffer buf
                 (setq slack-buffer--loading-more-p nil))))
           (after-success ()
             (unwind-protect
                 (when (buffer-live-p buf)
                   (with-current-buffer buf
                     (let ((inhibit-read-only t))
                       (slack-buffer-delete-load-more-string this)
                       (slack-buffer-prepare-marker-for-history this)
                       (slack-buffer-insert--history this)
                       (lui-recover-output-marker))))
               (reset-loading-flag)))
           (on-error (&rest _args)
             (reset-loading-flag)))
        (slack-buffer-request-history this #'after-success #'on-error)))))

(cl-defmethod slack-buffer-cant-execute ((this slack-buffer))
  "Signal an error because the command is not supported in THIS buffer."
  (error "Can't execute this command from %s" (eieio-object-class-name this)))

(cl-defmethod slack-buffer-update ((this slack-buffer) _message &key _replace)
  "Update the buffer after new data arrives.
THIS is the slack-buffer instance."
  (slack-buffer-cant-execute this))
(cl-defmethod slack-buffer-display-pins-list ((this slack-buffer))
  "Open the pinned-items buffer for THIS buffer."
  (slack-buffer-cant-execute this))
(cl-defmethod slack-buffer-pins-add ((this slack-buffer) _ts)
  "Pin the message at point in THIS buffer."
  (slack-buffer-cant-execute this))
(cl-defmethod slack-buffer-pins-remove ((this slack-buffer) _ts)
  "Unpin the message at point from THIS buffer."
  (slack-buffer-cant-execute this))
(cl-defmethod slack-buffer-display-user-profile ((this slack-buffer))
  "Display the selected user's profile from THIS buffer."
  (slack-buffer-cant-execute this))
(cl-defmethod slack-buffer-copy-link ((this slack-buffer) _ts &optional _success-callback)
  "Copy a permalink to the message at TS in THIS buffer."
  (slack-buffer-cant-execute this))
(cl-defmethod slack-file-upload-params ((this slack-buffer))
  "Return THIS buffer."
  (slack-buffer-cant-execute this))
(cl-defmethod slack-buffer-execute-message-action ((this slack-buffer) _ts)
  "Execute a message action on the message at point in THIS buffer."
  (slack-buffer-cant-execute this))
(cl-defmethod slack-buffer-add-reaction-to-message ((this slack-buffer) _reaction _ts)
  "Add a reaction to the message selected in THIS buffer."
  (slack-buffer-cant-execute this))
(cl-defmethod slack-buffer-send-message ((this slack-buffer) _message)
  "Send a message from THIS buffer."
  (slack-buffer-cant-execute this))

(cl-defgeneric slack-buffer-thread-ts (_this)
  "Thread timestamp the messages in THIS buffer belong to, or nil.
Commands run from a buffer pass this on so their responses land in
the same thread instead of the room.")

(cl-defmethod slack-buffer-thread-ts ((_this slack-buffer))
  "Only thread buffers carry a thread timestamp."
  nil)
(cl-defmethod slack-buffer-room ((this slack-buffer))
  "Return THIS buffer."
  (slack-buffer-cant-execute this))
(cl-defmethod slack-buffer-execute-button-block-action ((this slack-buffer))
  "Execute a button block element action from THIS buffer."
  (slack-buffer-cant-execute this))
(cl-defmethod slack-buffer-execute-conversation-select-block-action ((this slack-buffer))
  "Execute a conversation-select block element action from THIS buffer."
  (slack-buffer-cant-execute this))
(cl-defmethod slack-buffer-execute-channel-select-block-action ((this slack-buffer))
  "Execute a channel-select block element action from THIS buffer."
  (slack-buffer-cant-execute this))
(cl-defmethod slack-buffer-execute-user-select-block-action ((this slack-buffer))
  "Execute a user-select block element action from THIS buffer."
  (slack-buffer-cant-execute this))
(cl-defmethod slack-buffer-execute-static-select-block-action ((this slack-buffer))
  "Execute a static-select block element action from THIS buffer."
  (slack-buffer-cant-execute this))
(cl-defmethod slack-buffer-execute-external-select-block-action ((this slack-buffer))
  "Execute an external-select block element action from THIS buffer."
  (slack-buffer-cant-execute this))
(cl-defmethod slack-buffer-execute-overflow-menu-block-action ((this slack-buffer))
  "Execute an overflow menu block element action from THIS buffer."
  (slack-buffer-cant-execute this))
(cl-defmethod slack-buffer-execute-datepicker-block-action ((this slack-buffer))
  "Execute a datepicker block element action from THIS buffer."
  (slack-buffer-cant-execute this))
(cl-defmethod slack-buffer--replace ((this slack-buffer) _ts)
  "Replace the rendered message identified by the argument in THIS buffer."
  (slack-buffer-cant-execute this))
(cl-defmethod slack-buffer-has-next-page-p ((this slack-buffer))
  "Return non-nil when the buffer has more history to load.
THIS is the slack-buffer instance."
  (slack-buffer-cant-execute this))
(cl-defmethod slack-buffer-insert-history ((this slack-buffer))
  "Insert historical messages into the buffer for THIS buffer."
  (slack-buffer-cant-execute this))
(cl-defmethod slack-buffer-request-history ((this slack-buffer) _after-success &optional _on-error)
  "Request older history for THIS buffer from the Slack API."
  (slack-buffer-cant-execute this))
(cl-defmethod slack-buffer-select-file ((this slack-buffer))
  "Prompt the user to select a file from THIS buffer."
  (slack-buffer-cant-execute this))

(defun slack-current-room-and-team ()
  "Return a list (ROOM TEAM) for the current Slack buffer, or (nil nil)."
  (if (and (bound-and-true-p slack-current-buffer)
           (slot-exists-p slack-current-buffer 'room-id)
           (slot-boundp slack-current-buffer 'room-id)
           (slot-exists-p slack-current-buffer 'team-id)
           (slot-boundp slack-current-buffer 'team-id))
      (list (slack-buffer-room slack-current-buffer)
            (slack-buffer-team slack-current-buffer))
    (list nil nil)))

(defmacro slack-if-let-room-and-team (var-list then &rest else)
  "Bind VAR-LIST to the current room and team, running THEN if both are set.
Otherwise run ELSE forms.  VAR-LIST is a list of two symbols to
bind to ROOM and TEAM respectively."
  (declare (indent 2) (debug t))
  `(cl-destructuring-bind ,var-list (slack-current-room-and-team)
     (if (and ,@var-list)
         ,then
       ,@else)))

(defun slack-buffer-replace-image (buffer ts)
  "Re-render the message with TS in BUFFER so newly downloaded images appear."
  (and (buffer-live-p buffer)
       (with-current-buffer buffer
         (slack-buffer--replace slack-current-buffer ts))))

(defun slack-display-image ()
  "Download and render images lazily referenced in the current buffer."
  (goto-char (point-min))
  (while (re-search-forward "\\[Image\\]" (point-max) t)
    (slack-if-let* ((spec (get-text-property (1- (point)) 'slack-image-spec))
                    (end (point))
                    (beg (previous-single-property-change end 'slack-image-spec))
                    (cur-buffer (current-buffer))
                    (url (car spec))
                    (ts (get-text-property beg 'ts))
                    (path (slack-image-path url)))
        (let* ((no-token-p (get-text-property (1- (point)) 'no-token))
               (team (slack-buffer-team slack-current-buffer))
               (token (and (not no-token-p) (oref team token)))
               (cookie (and (not no-token-p) (oref team cookie))))
          (cl-labels
              ((on-success ()
                 (slack-buffer-replace-image cur-buffer ts)))
            (unless (file-exists-p path)
              (slack-url-copy-file url
                                   path
                                   team
                                   :success #'on-success
                                   :token token
                                   :cookie cookie)))))))

(cl-defmethod slack-buffer-message-exists-p ((this slack-buffer) ts)
  "Return non-nil if a message with TS is already in the buffer of THIS."
  (with-current-buffer (slack-buffer-buffer this)
    (slack-buffer-ts-eq (point-min) (point-max) ts)))

(defun slack-buffer-animate-images (buffer)
  "Start animation for multi-frame images already rendered in BUFFER."
  (when (and (display-graphic-p) (buffer-live-p buffer))
    (with-current-buffer buffer
      (let ((pos (point-min)))
        (while (< pos (point-max))
          (let* ((display (get-text-property pos 'slack-image-display))
                 (image (and display (slack-image--extract-image display))))
            (when (and image
                       (image-multi-frame-p image)
                       (not (timerp (image-animate-timer image))))
              (image-animate image nil t)))
          (setq pos (next-single-property-change
                     pos 'slack-image-display nil (point-max))))))))

(cl-defmethod slack-buffer-replace ((this slack-buffer) message)
  "Replace the rendered MESSAGE identified by the argument in THIS buffer."
  (let ((team (slack-buffer-team this)))
    (with-current-buffer (slack-buffer-buffer this)
      (lui-replace (slack-buffer--render-native-emoji-string
                    (slack-message-to-string message team))
                   (lambda ()
                     (equal (get-text-property (point) 'ts)
                            (slack-ts message))))
    (when (and team (slack-team-animate-image-p team))
      (slack-buffer-animate-images (slack-buffer-buffer this))))))

(cl-defmethod slack-buffer--subscribe-cursor-event ((_this slack-buffer)
                                                    _window
                                                    _prev-point
                                                    _type)
  "Install a cursor-motion hook that subscribes to updates in the buffer.")

(defun slack-reaction-echo-description ()
  "Show the reaction help text in the echo area for the reaction at point."
  (slack-if-let* ((buffer slack-current-buffer)
                  (reaction (get-text-property (point) 'reaction))
                  (team (slack-buffer-team buffer)))
      (slack-reaction-help-text reaction
                                team
                                #'(lambda (text) (message text)))))

(defun slack-buffer-subscribe-cursor-event (window prev-point type)
  "Dispatch cursor-sensor events to the current Slack buffer.
WINDOW, PREV-POINT and TYPE are the arguments supplied by
`cursor-sensor-functions'."
  (slack-if-let* ((buffer slack-current-buffer))
      (progn
        (slack-log (format "CURSOR-EVENT: BUFFER: %s, PREV-POINT: %s, POINT: %s, TYPE: %s"
                           (buffer-name (window-buffer window))
                           prev-point
                           (point)
                           type)
                   (slack-buffer-team buffer)
                   :level 'trace)

        (slack-buffer--subscribe-cursor-event buffer
                                              window
                                              prev-point
                                              type)

        (when (eq type 'entered)
          (add-hook 'post-command-hook 'slack-reaction-echo-description t t))
        (when (eq type 'left)
          (remove-hook 'post-command-hook 'slack-reaction-echo-description t)))))

(defun slack-buffer--pre-output-render-emoji ()
  "Render :shortcode: as native emoji before lui timestamps.
Intended as a `lui-pre-output-hook' entry so that emoji display
widths are settled before `lui-time-stamp' positions timestamps."
  (slack-buffer--render-native-emoji (point-min) (point-max)))

(defun slack-buffer-enable-emojify ()
  "Enable emoji rendering in the current buffer.
On Emacs 29+, add a `lui-pre-output-hook' entry so that every
`lui-insert' or `lui-replace-message' automatically gets native
Unicode emoji display properties.  On older Emacs, activate
`emojify-mode' when `slack-buffer-emojify' is set."
  (when slack-buffer-emojify
    (if (slack-native-emoji-p)
        (add-hook 'lui-pre-output-hook
                  #'slack-buffer--pre-output-render-emoji nil t)
      (let ((emojify (require 'emojify nil t)))
        (unless emojify
          (error "Emojify is not installed"))
        (emojify-mode t)))))

(defun slack-buffer-goto (ts)
  "Move point to the message with timestamp TS in the current buffer."
  (let ((point (slack-buffer-ts-eq (point-min) (point-max) ts)))
    (when point
      (goto-char point))))

(defun slack-buffer-get-props-range (cur-point prop-name)
  "Return a (START END) list spanning the PROP-NAME region around CUR-POINT."
  (let* ((start (or (and (get-text-property cur-point prop-name) cur-point)
                    (next-single-property-change cur-point prop-name)))
         (end (and start (next-single-property-change start prop-name))))
    (list start end)))

(defun slack-handle-lazy-conversation-name ()
  "Resolve `slack-lazy-conversation-name' regions to display room names."
  (slack-if-let* ((buffer slack-current-buffer)
                  (team (slack-buffer-team buffer)))
      (progn
        (let ((cur-point (point-min)))
          (while (and cur-point (< cur-point (point-max)))
            (cl-destructuring-bind (start end)
                (slack-buffer-get-props-range cur-point
                                              'slack-lazy-conversation-name)
              (when (and start end)
                (slack-if-let* ((room-id (get-text-property start 'slack-conversation-id))
                                (room (slack-room-find room-id team))
                                (name (format "%s%s"
                                              (if (slack-im-p room) "@" "#")
                                              (slack-room-name room team))))
                    (put-text-property start end 'display name)
                  (put-text-property start end 'display "Unknown Conversation")))
              (setq cur-point end)))))))

(defun slack-handle-lazy-user-name ()
  "Resolve `slack-lazy-user-name' regions to display current user names."
  (slack-if-let* ((buffer slack-current-buffer)
                  (team (slack-buffer-team buffer)))
      (progn
        (let ((cur-point (point-min)))
          (while (and cur-point (< cur-point (point-max)))
            (cl-destructuring-bind (start end)
                (slack-buffer-get-props-range cur-point
                                              'slack-lazy-user-name)
              (when (and start end)
                (slack-if-let* ((user-id (get-text-property start 'slack-user-id))
                                (user-name (propertize
                                            (or (slack-user-name user-id team)
                                                "Unknown User"))))
                    (put-text-property start end 'display user-name)))
              (setq cur-point end)))))))

(defun slack-add-face-lazy ()
  "Apply deferred face properties marked with `slack-defer-face'."
  (let ((cur-point (point-min)))
    (while (and cur-point (< cur-point (point-max)))
      (let* ((start (or (and (get-text-property cur-point 'slack-defer-face) cur-point)
                        (next-single-property-change cur-point 'slack-defer-face)))
             (end (and start (next-single-property-change start 'slack-defer-face))))
        (when (and start end)
          (let ((face-or-func (get-text-property start 'slack-defer-face)))
            (if (functionp face-or-func)
                (funcall face-or-func start end)
              (add-text-properties start end
                                   (list 'face face-or-func)))))
        (setq cur-point end)))))

(defun slack-kill-button-url ()
  "Kill button url at point."
  (interactive)
  (let ((url (car (button-get (button-at (point)) 'lui-button-arguments))))
    (message "Saved button url in kill ring: %s" url)
    (kill-new url)))

(defun slack-buffer-buttonize-link ()
  "Convert Slack-formatted URL tokens in the buffer into clickable buttons."
  (let ((regex "\\(<\\)\\(http://\\|https://\\)\\(.*?\\)\\(?:|\\([[:ascii:][:nonascii:]]*?\\)\\)?\\(\\)>"))
    (ignore-errors
      (goto-char (point-min))
      (while (re-search-forward regex nil t)
        (let* ((url-begin (match-beginning 2))
               (cur-point (point))
               (disabled (get-text-property cur-point 'slack-disable-buttonize))
               (url (concat (match-string 2) (match-string 3)))
               (replace (or (match-string 4) url)))
          (replace-match replace nil)
          (unless disabled
            (prog1 (make-button (1- url-begin)
                                (+ (1- url-begin) (length replace))
                                'type 'lui-button
                                'action 'lui-button-activate
                                'lui-button-function 'slack-open-url-or-browse-url
                                'lui-button-arguments (list url))
              (put-text-property (1- url-begin)
                                 (+ (1- url-begin) (length replace))
                                 'local-map
                                 (let ((map (make-sparse-keymap)))
                                   (define-key map (kbd "RET") 'push-button)
                                   (define-key map [mouse-1] 'push-button)
                                   (define-key map (kbd "w") 'slack-kill-button-url)
                                   map)))))))))

(defun slack-buffer-show-typing-p (buffer)
  "Return non-nil when typing indicators should be shown in BUFFER."
  (cl-case slack-typing-visibility
    (frame (slack-buffer-in-current-frame buffer))
    (buffer (slack-buffer-current-p buffer))
    (never nil)))

(defun slack-buffer-current-p (buffer)
  "Return non-nil when BUFFER is the currently selected buffer."
  (if buffer
      (string= (buffer-name buffer)
               (buffer-name (current-buffer)))))

(defun slack-buffer-in-current-frame (buffer)
  "Return non-nil when BUFFER is visible in some window of the current frame."
  (if buffer
      (cl-member (buffer-name buffer)
                 (mapcar #'buffer-name
                         (mapcar #'window-buffer (window-list)))
                 :test #'string=)))

(defun slack-buffer-in-input-area-p ()
  "Return non-nil when point is in the input area, below the prompt.
Buffers not built on lui, the compose and edit buffers, have no input
marker and answer nil."
  (and (markerp lui-input-marker)
       (marker-position lui-input-marker)
       (<= (marker-position lui-input-marker) (point))))

(defmacro slack-buffer-goto-char (find-point &rest else)
  "Move point to FIND-POINT, otherwise run ELSE forms.
The first element of ELSE is a fallback timestamp string used to
seed the search; the remaining forms run when no target is found."
  (let ((ts (car else))
        (else (cdr else)))
    `(let* ((cur-point (point))
            (ts (or (get-text-property cur-point 'ts) ,ts)))
       (let ((next-point ,find-point))
         (if next-point
             (goto-char next-point)
           (progn ,@else))))))

(defun slack-buffer-goto-next-message ()
  "Move point to the next message in the current Slack buffer."
  (interactive)
  (slack-buffer-goto-char
   (slack-buffer-next-point cur-point (point-max) ts)
   "0"
   (message "You are on Last Message.")))

(defun slack-buffer-goto-prev-message ()
  "Go to previous message in buffer."
  (interactive)
  (slack-buffer-goto-char
   (slack-buffer-prev-point cur-point (point-min) ts)
   "z"
   (if (equal major-mode 'slack-thread-message-buffer-mode)
       ;; when in a slack thread view, going to the prev message means coming out of the thread on the main room
       (slack-if-let* ((ts (slack-get-ts))
                       (buffer slack-current-buffer)
                       (team (slack-buffer-team buffer))
                       (room (slack-buffer-room buffer)))
           (slack-open-message team room ts nil))
     (message "You are on First Message."))))

(defun slack-buffer-goto-first-message ()
  "Move point to the first message in the current Slack buffer."
  (interactive)
  (slack-if-let* ((pos (slack-buffer-next-point (point-min) (point-max) "0")))
      (goto-char pos)
    (message "No messages in this buffer.")))

(defun slack-buffer-goto-last-message ()
  "Move point to the last message in the current Slack buffer."
  (interactive)
  (slack-if-let* ((pos (slack-buffer-prev-point (point-max) (point-min)
                                                (format-time-string "%s"))))
      (goto-char pos)
    (message "No messages in this buffer.")))

(defun slack-buffer-next-point (start end ts)
  "Return the next position between START and END with a `ts' newer than TS."
  (slack-buffer--validate-ts-search-bounds start end)
  (slack-buffer--find-ts-forward
   start end (lambda (candidate) (string< ts candidate))))

(defun slack-buffer-prev-point (start end ts)
  "Return the prior position between START and END with a `ts' older than TS."
  (slack-buffer--validate-ts-search-bounds start end)
  (slack-buffer--find-ts-backward
   start end (lambda (candidate) (string< candidate ts))))

(defun slack-buffer-ts-eq (start end ts)
  "Return the position between START and END whose `ts' property equals TS."
  (when (and start end)
    (slack-buffer--validate-ts-search-bounds start end)
    (if (<= start end)
        (slack-buffer--find-ts-forward
         start end (lambda (candidate) (string= candidate ts)))
      (slack-buffer--find-ts-backward
       start end (lambda (candidate) (string= candidate ts))))))

(defun slack-buffer--validate-ts-search-bounds (start end)
  "Require START and END to be accessible buffer positions."
  (dolist (position (list start end))
    (unless (<= (point-min) position (point-max))
      (signal 'args-out-of-range
              (list position position)))))

(defun slack-buffer--find-ts-forward (start end predicate)
  "Find a `ts' matching PREDICATE from START through END."
  (let ((position start)
        found)
    (while (and position (not found) (<= position end))
      (let ((ts (get-text-property position 'ts)))
        (if (and ts (funcall predicate ts))
            (setq found position)
          (setq position
                (and (< position end)
                     (next-single-property-change
                      position 'ts nil
                      (min (point-max) (1+ end))))))))
    found))

(defun slack-buffer--find-ts-backward (start end predicate)
  "Find a reverse `ts' matching PREDICATE from START through END."
  (let ((position (if (and (= start (point-max)) (> start end))
                      (1- start)
                    start))
        found)
    (while (and position (not found) (>= position end))
      (let ((ts (get-text-property position 'ts)))
        (if (and ts (funcall predicate ts))
            (setq found position)
          (let ((boundary (previous-single-property-change
                           (min (point-max) (1+ position))
                           'ts nil end)))
            (setq position
                  (and boundary (> boundary end) (1- boundary)))))))
    found))

(defun slack-group-rename ()
  "Rename the current private channel, prompting for one if needed."
  (interactive)
  (slack-if-let-room-and-team (room team)
      (slack-conversations-rename room team)
    (let* ((team (slack-team-select))
           (room (slack-select-from-list
                     ((slack-group-names team #'(lambda (groups)
                                                  (cl-remove-if #'slack-room-archived-p
                                                                groups)))
                      "Select Channel: "))))
      (slack-conversations-rename room team))))

(defun slack-group-invite ()
  "Invite a user to the current private channel, prompting for one if needed."
  (interactive)
  (slack-if-let-room-and-team (room team)
      (slack-conversations-invite room team)
    (let* ((team (slack-team-select))
           (room (slack-select-from-list
                     ((slack-group-names team
                                         #'(lambda (rooms)
                                             (cl-remove-if #'slack-room-archived-p
                                                           rooms)))
                      "Select Channel: "))))
      (slack-conversations-invite room team))))

(defun slack-group-leave ()
  "Leave the current private channel, prompting for one if needed."
  (interactive)
  (slack-if-let-room-and-team (room team)
      (slack-conversations-leave room team)
    (let* ((team (slack-team-select))
           (group (slack-select-from-list
                      ((slack-group-names team)
                       "Select Channel: "))))
      (slack-conversations-leave group team))))

(defun slack-group-archive ()
  "Archive the current private channel, prompting for one if needed."
  (interactive)
  (slack-if-let-room-and-team (room team)
      (slack-conversations-archive room team)
    (let* ((team (slack-team-select))
           (group (slack-select-from-list
                      ((slack-group-names
                        team
                        #'(lambda (groups)
                            (cl-remove-if #'slack-room-archived-p
                                          groups)))
                       "Select Channel: "))))
      (slack-conversations-archive group team))))

(defun slack-group-unarchive ()
  "Unarchive a private channel, prompting to select among archived ones."
  (interactive)
  (slack-if-let-room-and-team (room team)
      (slack-conversations-unarchive room team)
    (let* ((team (slack-team-select))
           (group (slack-select-from-list
                      ((slack-group-names
                        team
                        #'(lambda (groups)
                            (cl-remove-if-not #'slack-room-archived-p
                                              groups)))
                       "Select Channel: "))))
      (slack-conversations-unarchive group team))))

(defun slack-group-mpim-close ()
  "Close mpim."
  (interactive)
  (cl-labels
      ((on-success (room team)
                   #'(lambda (data)
                       (when (and (eq t (plist-get data :no_op)))
                         (oset room is-member nil)
                         (slack-team-set-room team room)
                         (slack-log (format "%s closed"
                                            (slack-room-name room team))
                                    team :level 'info)))))
    (slack-if-let-room-and-team (room team)
        (slack-conversations-close room
                                   team
                                   (on-success room team))
      (let* ((team (slack-team-select))
             (mpim (slack-select-from-list
                       ((slack-group-names
                         team
                         #'(lambda (groups)
                             (cl-remove-if-not #'(lambda (e) (and (slack-mpim-p e)
                                                                  (oref e is-member)))
                                               groups)))
                        "Select Channel: "))))
        (slack-conversations-close mpim team (on-success mpim team))))))

(defun slack-im-close ()
  "Close direct message."
  (interactive)
  (slack-if-let-room-and-team (room team)
      (slack-conversations-close room team)
    (let* ((team (slack-team-select))
           (im (slack-select-from-list
                   ((slack-im-names team)
                    "Select Channel: "))))
      (slack-conversations-close im team))))

(defun slack-channel-set-topic ()
  "Set topic for channel."
  (interactive)
  (slack-if-let-room-and-team (room team)
      (slack-conversations-set-topic room team)
    (let* ((team (slack-team-select))
           (room (slack-select-from-list
                     ((slack-channel-names team #'(lambda (channels)
                                                    (cl-remove-if #'slack-room-member-p
                                                                  channels)))
                      "Select Channel: "))))
      (slack-conversations-set-topic room team))))

(defun slack-channel-set-purpose ()
  "Set purpose/description for channel. This works for groups only."
  (interactive)
  (slack-if-let-room-and-team (room team)
      (slack-conversations-set-purpose room team)
    (let* ((team (slack-team-select))
           (room (slack-select-from-list
                     ((slack-channel-names team #'(lambda (channels)
                                                    (cl-remove-if #'slack-room-member-p
                                                                  channels)))
                      "Select Channel: "))))
      (slack-conversations-set-purpose room team))))

(defun slack-channel-rename ()
  "Rename the current public channel, prompting for one if needed."
  (interactive)
  (slack-if-let-room-and-team (room team)
      (slack-conversations-rename room team)
    (let* ((team (slack-team-select))
           (room (slack-select-from-list
                     ((slack-channel-names team #'(lambda (channels)
                                                    (cl-remove-if #'slack-room-member-p
                                                                  channels)))
                      "Select Channel: "))))
      (slack-conversations-rename room team))))

(defun slack-channel-invite ()
  "Invite a user to the current channel, prompting for one if needed."
  (interactive)
  (slack-if-let-room-and-team (room team)
      (slack-conversations-invite room team)
    (let* ((team (slack-team-select))
           (room (slack-select-from-list
                     ((slack-channel-names team
                                           #'(lambda (rooms)
                                               (cl-remove-if #'slack-room-archived-p
                                                             rooms)))
                      "Select Channel: "))))
      (slack-conversations-invite room team))))

(defun slack-channel-leave (&optional team)
  "Leave the current channel, or prompt among TEAM's joined channels."
  (interactive)
  (slack-if-let-room-and-team (cur-room cur-team)
      (slack-conversations-leave cur-room cur-team)
    (let* ((team (or team (slack-team-select)))
           (channel (slack-select-from-list ((slack-channel-names
                                              team
                                              #'(lambda (channels)
                                                  (cl-remove-if-not
                                                   #'slack-room-member-p
                                                   channels)))
                                             "Select Channel: "))))
      (slack-conversations-leave channel team))))

(defun slack-channel-join (&optional team)
  "Join a channel in TEAM, prompting among non-member, non-archived channels."
  (interactive)
  (slack-if-let-room-and-team (cur-room cur-team)
      (slack-conversations-join cur-room cur-team)
    (cl-labels
        ((filter-channel (channels)
                         (cl-remove-if
                          #'(lambda (c)
                              (or (slack-room-member-p c)
                                  (slack-room-archived-p c)))
                          channels)))
      (let* ((team (or team (slack-team-select)))
             (channel (slack-select-from-list
                          ((slack-channel-names team
                                                #'filter-channel)
                           "Select Channel: "))))
        (slack-conversations-join channel team)))))

(defun slack-channel-archive ()
  "Archive selected channel."
  (interactive)
  (slack-if-let-room-and-team (room team)
      (slack-conversations-archive room team)
    (let* ((team (slack-team-select))
           (channel (slack-select-from-list
                        ((slack-channel-names
                          team
                          #'(lambda (channels)
                              (cl-remove-if #'slack-room-archived-p
                                            channels)))
                         "Select Channel: "))))
      (slack-conversations-archive channel team))))

(defun slack-channel-unarchive ()
  "Unarchive selected channel."
  (interactive)
  (slack-if-let-room-and-team (room team)
      (slack-conversations-unarchive room team)
    (let* ((team (slack-team-select))
           (channel (slack-select-from-list
                        ((slack-channel-names
                          team
                          #'(lambda (channels)
                              (cl-remove-if-not #'slack-room-archived-p
                                                channels)))
                         "Select Channel: "))))
      (slack-conversations-unarchive channel team))))

(defvar slack-max-message-attachment-count)

(defvar-local slack-attached-files nil
  "List of `slack-message-compose-buffer-file' objects queued in this buffer.
They are uploaded and attached to the message when you send it, mirroring
the Slack app's draft-then-send file flow.")

(defun slack-file-attach-path (path &optional filename)
  "Attach the file at PATH to the current message draft.
FILENAME defaults to the basename of PATH.  The file is uploaded and
attached when the draft is sent, not immediately, so you can queue
several files and keep editing the message before sending."
  (let ((buf slack-current-buffer))
    (unless (and buf (memq (eieio-object-class-name buf)
                           '(slack-message-buffer slack-thread-message-buffer)))
      (error "Attach files from a message or thread buffer"))
    (when (>= (length slack-attached-files)
              slack-max-message-attachment-count)
      (error "Too many attachments (max %d)"
             slack-max-message-attachment-count))
    (let* ((filename (or filename (file-name-nondirectory path)))
           (file (make-instance 'slack-message-compose-buffer-file
                                :path path :filename filename)))
      (setq slack-attached-files (append slack-attached-files (list file)))
      (slack-attached-files--refresh-overlay)
      (message "Attached %s (%d file(s) queued; send to upload)"
               filename (length slack-attached-files)))))

(defun slack-file-attach (&optional file filename)
  "Attach a file to the current message draft; it uploads when you send.
Mirrors the Slack app: queue one or more files, keep editing the
message, then send to upload them as attachments to that message.
Use `slack-file-attach-list' to review and `slack-file-attach-clear' to
remove them.
When called non-interactively, FILE is the path and FILENAME is the
display name (defaults to the basename of FILE)."
  (interactive
   (let* ((path (expand-file-name (car (find-file-read-args "Select File: " t))))
          (filename (read-from-minibuffer "Filename: "
                                         (file-name-nondirectory path))))
     (list path filename)))
  (slack-file-attach-path file filename))

(defun slack-file-attach-list ()
  "Show the files queued for attachment in the current buffer."
  (interactive)
  (if slack-attached-files
      (message "Attached files: %s"
               (mapconcat (lambda (f) (oref f filename))
                          slack-attached-files ", "))
    (message "No files attached")))

(defun slack-file-attach-clear ()
  "Clear the files queued for attachment in the current buffer."
  (interactive)
  (setq slack-attached-files nil)
  (slack-attached-files--refresh-overlay)
  (message "Cleared attached files"))

(defface slack-attached-files-header-face
  '((t (:foreground "#2aa198" :weight bold)))
  "Face for the attached-files overlay header."
  :group 'slack)

(defface slack-attached-files-file-face
  '((t (:foreground "#268bd2")))
  "Face for file names in the attached-files overlay."
  :group 'slack)

(defface slack-attached-files-remove-face
  '((t (:foreground "#dc322f" :weight bold)))
  "Face for the remove button in the attached-files overlay."
  :group 'slack)

(defvar-local slack-attached-files-overlay nil
  "Overlay displaying `slack-attached-files' above the lui prompt.
Its `before-string' shows the queued files with clickable remove buttons.")

(defun slack-attached-files--remove-button (file)
  "Return a clickable \"remove\" button string for FILE.
Clicking it removes FILE from `slack-attached-files'."
  (let ((map (make-sparse-keymap))
        (action (lambda (&optional _event)
                  (interactive)
                  (slack-file-attach-remove-file file))))
    (define-key map [mouse-1] action)
    (define-key map (kbd "RET") action)
    (propertize " x"
                'face 'slack-attached-files-remove-face
                'mouse-face 'highlight
                'keymap map
                'help-echo "mouse-1: remove this file from the draft")))

(defun slack-attached-files--format ()
  "Return the before-string describing `slack-attached-files'."
  (if (null slack-attached-files)
      ""
    (concat (propertize (format "Attached (%d): " (length slack-attached-files))
                        'face 'slack-attached-files-header-face)
            (mapconcat
             (lambda (file)
               (concat (propertize (oref file filename)
                                   'face 'slack-attached-files-file-face)
                       (slack-attached-files--remove-button file)))
             slack-attached-files
             (propertize "  " 'face 'slack-attached-files-header-face))
            "\n")))

(defun slack-attached-files--refresh-overlay ()
  "Refresh the attached-files overlay for the current buffer.
Creates, updates, or removes the overlay anchored at `lui-input-marker'
so the queued files (with remove buttons) appear just above the prompt."
  (let ((ov slack-attached-files-overlay))
    (if (null slack-attached-files)
        (progn
          (when (overlayp ov)
            (delete-overlay ov))
          (setq slack-attached-files-overlay nil))
      (let ((pos (if (and (boundp 'lui-input-marker)
                          (markerp lui-input-marker))
                     (or (marker-position lui-input-marker) (point-max))
                   (point-max))))
        (if (overlayp ov)
            (move-overlay ov pos pos)
          (setq ov (make-overlay pos pos))
          (overlay-put ov 'insertion-type t)
          (setq slack-attached-files-overlay ov))
        (overlay-put ov 'before-string (slack-attached-files--format))))))

(defun slack-file-attach-remove-file (file)
  "Remove FILE (a `slack-message-compose-buffer-file') from the draft queue."
  (setq slack-attached-files (delq file slack-attached-files))
  (slack-attached-files--refresh-overlay)
  (message "Removed %s (%d file(s) left)"
           (oref file filename) (length slack-attached-files)))

(defun slack--yank-media-extension (type)
  "Return a file extension for image MIME TYPE (a symbol or string)."
  (let* ((s (if (symbolp type) (symbol-name type) (format "%s" type)))
         (ext (and (string-match "image/\\(?:x-\\)?\\([^+;]+\\)" s)
                   (match-string 1 s))))
    (cond
     ((null ext) "dat")
     ((string= ext "jpeg") "jpg")
     (t ext))))

(defun slack--yank-media-handler (type data)
  "Queue yanked media DATA of TYPE onto the current Slack draft.
TYPE is a MIME type symbol (e.g. `image/png').  DATA is the raw
binary content from `gui-get-selection'.  The data is written to a
temp file and attached via `slack-file-attach-path', so it uploads
when the draft is sent."
  (let* ((ext (slack--yank-media-extension type))
         (suffix (concat "." ext))
         (tmp (make-temp-file "slack-yank" nil suffix))
         (filename (concat "pasted-image" suffix))
         (selection-coding-system 'no-conversion)
         (coding-system-for-write 'binary))
    (write-region data nil tmp nil 'quiet)
    (slack-file-attach-path tmp filename)))

(defun slack--yank-media-uri-handler (type data)
  "Queue image file(s) from a yanked `text/uri-list' onto the current draft.
DATA is a string of file:// URIs, one per line.  Each URI pointing to
an image file (by extension) is attached via `slack-file-attach-path';
non-image URIs are skipped."
  (ignore type)
  (let ((count 0))
    (dolist (line (split-string data "[\r\n]+" t))
      (let ((uri (string-trim line)))
        (when (string-prefix-p "file://" uri)
          (let* ((path (url-unhex-string (substring uri 7)))
                 (ext (and path (downcase (or (file-name-extension path) ""))))
                 (image-exts '("png" "jpg" "jpeg" "gif" "webp" "bmp" "svg" "tiff" "tif")))
            (if (and path (file-exists-p path) (member ext image-exts))
                (progn
                  (slack-file-attach-path path (file-name-nondirectory path))
                  (setq count (1+ count)))
              (message "Skipping non-image URI: %s" uri))))))
    (if (zerop count)
        (message "No image files found in URI list")
      (message "Attached %d image file(s) from clipboard" count))))

(defun slack--file-upload-v2 (file filename team channel-id &optional initial-comment thread-ts)
  "Upload FILE as FILENAME using the v2 upload API.
Uses files.getUploadURLExternal + files.completeUploadExternal.
TEAM is the slack team, CHANNEL-ID is the target channel/conversation.
INITIAL-COMMENT and THREAD-TS are optional."
  (let ((file-size (file-attribute-size (file-attributes file))))
    (cl-labels
        ((on-get-url (&key data &allow-other-keys)
           (slack-request-handle-error
            (data "slack-file-upload")
            (let ((upload-url (plist-get data :upload_url))
                  (file-id (plist-get data :file_id)))
              (cl-labels
                  ((on-upload-done (&key _data &allow-other-keys)
                     (slack--file-complete-upload
                      team file-id filename channel-id
                      initial-comment thread-ts)))
                (slack-request
                 (slack-request-create
                  upload-url
                  team
                  :type "POST"
                  :files (list (cons "file" file))
                  :headers (list (cons "Content-Type" "multipart/form-data"))
                  :parser 'ignore
                  :without-auth t
                  :no-retry t
                  :success #'on-upload-done)))))))
      (slack-request
       (slack-request-create
        slack-file-get-upload-url-external
        team
        :type "GET"
        :params (list (cons "filename" filename)
                      (cons "length" (number-to-string file-size)))
        :success #'on-get-url)))))

(defun slack--file-complete-upload (team file-id title channel-id &optional initial-comment thread-ts)
  "Complete a v2 file upload by calling files.completeUploadExternal.
TEAM is the team argument.
FILE-ID is the file-id argument."
  (cl-labels
      ((on-complete (&key data &allow-other-keys)
         (slack-request-handle-error
          (data "slack-file-upload"))))
    (slack-request
     (slack-request-create
      slack-file-complete-upload-external
      team
      :type "POST"
      :data (json-encode
             (append
              (list (cons "files" (vector (list (cons "id" file-id)
                                                (cons "title" (or title ""))))))
              (when channel-id (list (cons "channel_id" channel-id)))
              (when initial-comment (list (cons "initial_comment" initial-comment)))
              (when thread-ts (list (cons "thread_ts" thread-ts)))))
      :headers (list (cons "Content-Type" "application/json;charset=utf-8"))
      :success #'on-complete))))

(define-obsolete-function-alias 'slack-file-upload 'slack-file-attach
  "0.0.4" "Use `slack-file-attach' instead; it now queues files to the draft.")

(define-obsolete-function-alias 'slack-file-upload-quick 'slack-file-attach
  "0.0.4" "Use `slack-file-attach' instead; it now queues files to the draft.")

(defun slack-clipboard-image-upload ()
  "Uploads png image from clipboard.
Obsolete: use `yank-media' or drag-and-drop instead, which queue the
image onto the current draft."
  (interactive)

  (let* ((file (make-temp-file "clip" nil ".png"))
         (selection-coding-system 'no-conversion)
         (coding-system-for-write 'binary))

    (write-region (or (gui-get-selection 'CLIPBOARD 'image/png)
                      (error "No image in CLIPBOARD"))
                  nil file nil 'quiet)

    (slack-file-attach-path file "image.png")))
(make-obsolete 'slack-clipboard-image-upload
               "use `yank-media' or drag-and-drop instead."
               "0.0.4")

;; support drag and drop
(defun slack--dnd-upload (uri action)
  "Queue a dropped file onto the current Slack draft; return `copy' when handled.
The file is attached to the current message or thread buffer draft (uploaded
on send, like the Slack app).  In other buffer types the attach fails with a
clear message.
URI is the uri argument.
ACTION is the action argument."
  (ignore action)
  (when (and (boundp 'slack-current-buffer) slack-current-buffer)
    (let* ((path (dnd-get-local-file-name uri t)))
      (when (and path (file-exists-p path))
        (condition-case err
            (let* ((ext (or (file-name-extension path) "dat"))
                   (tmp (make-temp-file "slack-dnd" nil (concat "." ext))))
              (copy-file path tmp t)
              (slack-file-attach-path tmp (file-name-nondirectory path))
              'copy)
          (error
           (message "Slack DnD upload failed: %s" (error-message-string err))
           'copy))))))

(defun slack-dnd-ensure-first ()
  "Make sure `dnd-protocol-alist' keeps slack first to avoid issues with projectile."
  (add-to-list 'dnd-protocol-alist '("^file:" . slack--dnd-upload)))

(with-eval-after-load 'dnd
  (add-hook 'slack-mode-hook 'slack-dnd-ensure-first)
  (add-hook 'slack-buffer-mode-hook 'slack-dnd-ensure-first))

(defun slack-join-huddle (team-id room-id)
  "Start a huddle in room with ROOM-ID and team with TEAM-ID.
Note this requires you are signed in on Slack in your default browser."
  (interactive (list
                (oref (nth 1 (slack-current-room-and-team)) id)
                (oref (nth 0 (slack-current-room-and-team)) id)))
  (browse-url (format "https://app.slack.com/huddle/%s/%s" team-id room-id)))


;;; Feed buffer navigation
;;
;; Shared by slack-activity-feed-buffer and slack-all-threads-buffer.
;; Both are "feed" buffers that display a list of items with `ts' text
;; properties.  These functions provide entry-to-entry navigation and a
;; generic open-at-point dispatch.

(defun slack-feed-goto-next ()
  "Move point to the next feed entry (next distinct `ts' region)."
  (interactive)
  (if-let ((pos (next-single-property-change (point) 'ts)))
      (if (get-text-property pos 'ts)
          (goto-char pos)
        ;; Landed on a nil gap (separator/header), skip to next ts
        (if-let ((pos2 (next-single-property-change pos 'ts)))
            (goto-char pos2)
          (message "You are on the last message.")))
    (message "You are on the last message.")))

(defun slack-feed-goto-prev ()
  "Move point to the start of the previous feed entry.
An entry is a contiguous region with a non-nil `ts' text property;
entries are separated by nil-`ts' gaps (separators, headers).  Walk
back over the current entry and any gaps, then snap to the start of
the previous entry, so RET always finds a `ts' at point."
  (interactive)
  (let ((pos (point)))
    (when (get-text-property pos 'ts)
      (setq pos (previous-single-property-change pos 'ts nil (point-min))))
    (while (and (< (point-min) pos)
                (null (get-text-property (1- pos) 'ts)))
      (setq pos (previous-single-property-change pos 'ts nil (point-min))))
    (if (and (< (point-min) pos)
             (get-text-property (1- pos) 'ts))
        (goto-char (previous-single-property-change pos 'ts nil (point-min)))
      (message "You are on the first message."))))

(defun slack-feed-open-at-point ()
  "Open the message or thread at point in a feed buffer.
Dispatches to the buffer-specific open function."
  (interactive)
  (if-let* ((ts (get-text-property (point) 'ts))
            (buf slack-current-buffer))
      (slack-feed--open buf ts)
    (message "No message at point.")))

(cl-defgeneric slack-feed--open (buffer ts)
  "Open the item at TS in BUFFER.
Subclasses of `slack-buffer' that act as feed buffers should
specialize this method.")

(defun slack-feed--capture-point-state ()
  "Capture the current feed entry identity, offset, and numeric point."
  (let* ((position (point))
         (ts (get-text-property position 'ts))
         (identity
          (when ts
            (mapcar (lambda (property)
                      (cons property
                            (get-text-property position property)))
                    '(ts room-id file-id activity-feed-ts))))
         (entry-start
          (when ts
            (if (and (> position (point-min))
                     (equal ts (get-text-property (1- position) 'ts)))
                (or (previous-single-property-change
                     position 'ts nil (point-min))
                    (point-min))
              position))))
    (list position identity (and entry-start (- position entry-start)))))

(defun slack-feed--restore-point-state (state)
  "Restore feed point from captured STATE.
Prefer the same entry and intra-entry offset.  When that entry no longer
exists, restore the clamped numeric position instead."
  (pcase-let ((`(,old-point ,identity ,offset) state))
    (if-let ((entry-start
              (and identity (slack-feed--find-entry identity))))
        (let ((entry-end
               (or (next-single-property-change
                    entry-start 'ts nil (point-max))
                   (point-max))))
          (goto-char (min (+ entry-start offset) (1- entry-end))))
      (goto-char (min (max (point-min) old-point) (point-max))))))

(defun slack-feed--find-entry (identity)
  "Return the start of the feed entry matching IDENTITY, or nil."
  (let ((position (point-min))
        found)
    (while (and (< position (point-max)) (not found))
      (if (and (get-text-property position 'ts)
               (cl-every
                (lambda (property-value)
                  (equal (get-text-property position (car property-value))
                         (cdr property-value)))
                identity))
          (setq found position)
        (setq position
              (next-single-property-change
               position 'ts nil (point-max)))))
    found))

(provide 'slack-buffer)
;;; slack-buffer.el ends here
