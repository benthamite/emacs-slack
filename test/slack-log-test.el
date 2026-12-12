;;; slack-log-test.el --- event log tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; Tests for the size limit of the websocket event log buffers.

;;; Code:

(require 'ert)
(require 'slack-log)

(ert-deftest slack-log-test-trim-event-log-keeps-newest-half ()
  "A buffer past the limit loses its oldest lines and keeps the newest."
  (with-temp-buffer
    (let ((slack-event-log-max-size 1000))
      (dotimes (i 200)
        (insert (format "line %03d\n" i)))
      (slack-log--trim-event-log)
      (should (<= (buffer-size) 500))
      (should (> (buffer-size) 400))
      (goto-char (point-min))
      (should (looking-at-p "line [0-9]+$"))
      (goto-char (point-max))
      (forward-line -1)
      (should (looking-at-p "line 199$")))))

(ert-deftest slack-log-test-trim-event-log-leaves-small-buffer ()
  "A buffer under the limit, or with no limit, is left alone."
  (with-temp-buffer
    (insert (make-string 600 ?x))
    (let ((slack-event-log-max-size 1000))
      (slack-log--trim-event-log)
      (should (= (buffer-size) 600)))
    (let ((slack-event-log-max-size nil))
      (insert (make-string 5000 ?y))
      (slack-log--trim-event-log)
      (should (= (buffer-size) 5600)))))

(provide 'slack-log-test)
;;; slack-log-test.el ends here
