;;; telega-bubbles.el --- WeChat-style chat bubbles for telega  -*- lexical-binding: t -*-

;; Copyright (C) 2026 guidao

;; Author: guidao <https://github.com/guidao>
;; Maintainer: guidao
;; Version: 0.1.0
;; Package-Requires: ((emacs "27.1") (telega "0.8.0"))
;; Keywords: communications, telega, convenience
;; URL: https://github.com/guidao/telega-bubbles
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;;
;; WeChat-style message bubbles for telega.el:
;; - Outgoing: right-aligned, avatar on the right, no own name
;; - Incoming: left-aligned, avatar on the left, name + time above bubble
;; - Continuous messages share a unified bubble width
;;
;; Installation (manual):
;;
;;   (add-to-list 'load-path "/path/to/telega-bubbles")
;;   (require 'telega-bubbles)
;;   (telega-bubbles-mode 1)
;;
;; Or with use-package after telega loads:
;;
;;   (use-package telega-bubbles
;;     :load-path "~/path/to/telega-bubbles"
;;     :after telega
;;     :config
;;     (telega-bubbles-mode 1))

;;; Code:

(require 'cl-lib)
(require 'telega-core)
(require 'telega-ins)
(require 'telega-server)
(require 'telega-util)

(declare-function telega-chatbuf--node-by-msg-id "telega-chat" (msg-id))
(declare-function telega-msg-internal-p "telega-msg" (msg))
(declare-function telega-msg-chat "telega-msg" (msg &optional offline-p))
(declare-function telega-msg-sender "telega-msg" (msg))
(declare-function telega-msg-marked-p "telega-msg" (msg))

(defvar telega-chatbuf--ewoc)

(defgroup telega-bubbles nil
  "WeChat-style chat bubbles for telega messages."
  :prefix "telega-bubbles-"
  :group 'telega)

(defconst telega-bubbles-out-spec
  '((((class color) (background light))
     :background "#dcefd4")
    (((class color) (background dark))
     :background "#2a3d2e")
    (t :inherit telega-msg-heading))
  "Face spec for outgoing bubbles.")

(defconst telega-bubbles-in-spec
  '((((class color) (background light))
     :background "#f0f0f0")
    (((class color) (background dark))
     :background "#2c2c2e")
    (t :inherit telega-msg-heading))
  "Face spec for incoming bubbles.")

(defface telega-bubbles-out
  telega-bubbles-out-spec
  "Background bubble face for outgoing messages.
No `:box' — per-line boxes look like stacked rectangles."
  :group 'telega-bubbles)

(defface telega-bubbles-in
  telega-bubbles-in-spec
  "Background bubble face for incoming messages."
  :group 'telega-bubbles)

;; `defface' does not override an already-defined face on reload, so
;; force the live face (and clear any stale :box) every time.
(face-spec-set 'telega-bubbles-out
               telega-bubbles-out-spec
               'face-defface-spec)
(face-spec-set 'telega-bubbles-in
               telega-bubbles-in-spec
               'face-defface-spec)
(set-face-attribute 'telega-bubbles-out nil :box 'unspecified)
(set-face-attribute 'telega-bubbles-in nil :box 'unspecified)

(defcustom telega-bubbles-padding 1
  "Horizontal padding (spaces) inside message bubble content.
Vertical blank pad lines are not used (they look like extra empty rows)."
  :type 'integer
  :group 'telega-bubbles)

(defvar telega-bubbles-mode nil
  "Non-nil when WeChat-style bubbles are enabled.")

(defvar telega-bubbles--default-inserter nil
  "Saved value of `telega-inserter-for-msg-button'.")

(defvar telega-bubbles--refreshing-group nil
  "Non-nil while refreshing a consecutive-message group.")

(defvar-local telega-bubbles--pending-group-refresh-ids nil
  "Message ids queued for a deferred group-width refresh.")

(defvar-local telega-bubbles--group-refresh-timer nil
  "Timer used to refresh grouped messages outside the EWOC printer.")

(defvar telega-bubbles--recenter-timer nil
  "Idle timer to recenter chatbuf prompt after layout settles.")

(defcustom telega-bubbles-recenter-bottom-arg -2
  "Argument to `recenter' when revealing the chatbuf input.
More negative leaves more space above the mode-line (helps with
tall doom-modeline).  Default -2 is safer than telega's -1."
  :type 'integer
  :group 'telega-bubbles)

(defun telega-bubbles--ensure-prompt-visible (&optional buffer)
  "If BUFFER input is off-screen near EOB, jump to it and recenter.
Uses the same \"near prompt\" heuristic as telega (< 2000 chars from
`point-max').  Does nothing when scrolled up reading older history."
  (let ((buf (or buffer (current-buffer))))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when-let ((win (get-buffer-window buf)))
          (with-selected-window win
            (when (and (derived-mode-p 'telega-chat-mode)
                       (bound-and-true-p telega-chatbuf--input-marker)
                       ;; Near bottom (or already at prompt).
                       (or (<= telega-chatbuf--input-marker (point))
                           (< (- (point-max) (point)) 2000))
                       (not (pos-visible-in-window-p
                             telega-chatbuf--input-marker win)))
              (goto-char telega-chatbuf--input-marker)
              (recenter telega-bubbles-recenter-bottom-arg))))))))

(defun telega-bubbles--maybe-recenter-prompt (&rest _)
  "Schedule ensuring chatbuf input is visible after display settles."
  (when (and telega-bubbles-mode
             (or (derived-mode-p 'telega-chat-mode)
                 ;; After `telega-chat--pop-to-buffer' current buffer is chat.
                 (and (buffer-live-p (current-buffer))
                      (with-current-buffer (current-buffer)
                        (derived-mode-p 'telega-chat-mode)))))
    (when (timerp telega-bubbles--recenter-timer)
      (cancel-timer telega-bubbles--recenter-timer))
    (let ((buf (current-buffer)))
      ;; Immediate idle pass, then a short follow-up after images/footer.
      (setq telega-bubbles--recenter-timer
            (run-with-idle-timer
             0 nil
             (lambda (b)
               (telega-bubbles--ensure-prompt-visible b)
               (run-with-timer
                0.15 nil #'telega-bubbles--ensure-prompt-visible b))
             buf)))))

(defun telega-bubbles--make-pad (n)
  "Return N non-breaking spaces so background padding is visible."
  (make-string (max 0 n) (aref telega-symbol-nbsp 0)))

(defun telega-bubbles--prepare-line (line)
  "Copy LINE and drop layout props that would skew width."
  (let ((s (substring line)))
    (remove-text-properties 0 (length s)
                            '(line-prefix nil wrap-prefix nil) s)
    (string-trim-right s "[ \t]+")))

(defun telega-bubbles--line-width (line &optional from to)
  "Return display width of LINE between FROM and TO, including images.
Avoids mutating window state or moving point in the current buffer."
  (let ((slice (if (or from to)
                   (substring line from to)
                 line)))
    (cond
     ((and (fboundp 'string-pixel-width)
           (fboundp 'telega-chars-in-width))
      (telega-chars-in-width
       (let ((max-args (cdr (func-arity #'string-pixel-width))))
         (if (or (eq max-args 'many) (>= max-args 2))
             (funcall #'string-pixel-width slice (current-buffer))
           (funcall #'string-pixel-width slice)))))
     ((and (fboundp 'telega-window-string-width)
           (not (window-minibuffer-p (selected-window))))
      ;; `telega-window-string-width' uses `save-window-excursion', which
      ;; restores `window-point' of non-selected windows into buffer point.
      (save-excursion
        (telega-window-string-width slice)))
     (t
      (string-width slice)))))

(defun telega-bubbles--line-fit-end (line start width)
  "Return largest end position in LINE fitting WIDTH columns from START.
At least one character is returned when START is before the end of LINE."
  (let ((low start)
        (high (length line)))
    ;; Display properties (notably quote/code icons) make `string-width'
    ;; inaccurate.  Binary search keeps the precise pixel-based width
    ;; calculation from becoming quadratic on long lines.
    (while (< low high)
      (let ((mid (/ (+ low high 1) 2)))
        (if (<= (telega-bubbles--line-width line start mid) width)
            (setq low mid)
          (setq high (1- mid)))))
    (if (= low start)
        (min (1+ start) (length line))
      low)))

(defun telega-bubbles--trim-lines (body)
  "Split BODY into lines and drop trailing empties."
  (let ((lines (split-string body "\n")))
    (while (and lines (string-empty-p (car (last lines))))
      (setq lines (butlast lines)))
    (or lines '(""))))

(defun telega-bubbles--available-width (awidth)
  "Max bubble width that fits fill-column and current window."
  (let* ((fill-w (max 10 (- telega-chat-fill-column awidth)))
         (win (get-buffer-window nil t))
         (win-w (when win
                  ;; Pass WIN directly; `with-selected-window' would sync
                  ;; buffer point to WIN's `window-point' when WIN is not
                  ;; the selected window.
                  (max 10 (- (window-body-width win) awidth 1)))))
    (if win-w (min fill-w win-w) fill-w)))

(defun telega-bubbles--wrap-line (line width)
  "Hard-wrap LINE into chunks each at most WIDTH columns.
Avoids soft-wrap breaking bubble backgrounds."
  (setq line (telega-bubbles--prepare-line line))
  (cond
   ((string-empty-p line) (list ""))
   ((<= (telega-bubbles--line-width line) width) (list line))
   (t
    (let ((result ())
          (start 0)
          (len (length line)))
      (while (< start len)
        (let* ((end (telega-bubbles--line-fit-end line start width))
               (scan end)
               (break start))
          ;; Prefer the last word boundary before the hard width limit.
          (while (and (> scan start) (= break start))
            (setq scan (1- scan))
            (when (memq (aref line scan) '(?\s ?\t ?\x3000))
              (setq break (1+ scan))))
          (when (and (> break start) (< break end) (< end len))
            (setq end break))
          (push (substring line start end) result)
          (setq start end)
          (while (and (< start len) (memq (aref line start) '(?\s ?\t)))
            (setq start (1+ start)))))
      (nreverse result)))))

(defun telega-bubbles--wrap-lines (lines width)
  "Hard-wrap each of LINES to WIDTH columns."
  (cl-mapcan (lambda (l) (telega-bubbles--wrap-line l width))
             lines))

(defun telega-bubbles--ins-stretch (end-col face)
  "Insert faced stretch space extending background to END-COL."
  (let ((align-to (if (display-graphic-p)
                      (list (telega-chars-xwidth end-col))
                    end-col)))
    (telega-ins--with-props
        (list 'face face
              'rear-nonsticky '(display)
              'display (list 'space :align-to align-to))
      (telega-ins telega-symbol-nbsp))))

(defun telega-bubbles--ins-bubble-row (line end-col face)
  "Insert LINE inside FACE bubble, stretching background to END-COL."
  (let* ((pad (max 0 telega-bubbles-padding))
         (pad-s (telega-bubbles--make-pad pad))
         (beg (point)))
    (telega-ins pad-s)
    (telega-ins line)
    (telega-ins pad-s)
    (telega-bubbles--ins-stretch end-col face)
    (add-face-text-property beg (point) face 'append)))

(defun telega-bubbles--gaps-workaround-p (chat)
  "Return non-nil if CHAT should use avatar gaps workaround."
  (telega-chat-match-p chat telega-avatar-workaround-gaps-for))

(defun telega-bubbles--ins-avatar (avatar slice gaps-p)
  "Insert AVATAR slice.
When GAPS-P is non-nil, insert a single 2-line-tall image (slice 0)
instead of two separate slices, matching `telega-ins--message0'."
  (if (and gaps-p (zerop slice))
      (telega-ins--image avatar (list 0 0 (telega-chars-xheight 2)))
    (telega-ins--image avatar slice)))

(cl-defun telega-bubbles--ins-body (msg chat sender fwd-info
                                          &key no-header addon-header-inserter)
  "Insert MSG body without avatar."
  (unless no-header
    (telega-ins--message-header msg chat sender addon-header-inserter))
  (when fwd-info
    (telega-ins--msg-fwd-info-inline msg fwd-info
      :sender (when (telega-replies-p chat)
                (telega--fwd-info-source-chat fwd-info))))
  (telega-ins--msg-reply-inline msg)
  (telega-ins--msg-summary-inline msg)
  (telega-ins--msg-translation-inline msg)
  (telega-ins--with-props '(:message-content t)
    (telega-ins--content msg))
  (telega-ins-from-newline
   (telega-ins--msg-sending-state-failed msg))
  (when (telega-msg-match-p msg telega-msg-temex-show-reactions)
    (telega-ins-from-newline
     (if (telega-msg-match-p msg '(chat saved-messages))
         (telega-ins--msg-saved-messages-tags msg)
       (telega-ins--msg-reaction-list msg))))
  (telega-ins-from-newline
   (telega-ins--reply-markup msg))
  (telega-ins-from-newline
   (telega-ins--msg-comments msg)))

(defun telega-bubbles--header-string (msg)
  "Return trimmed message header string used by telega for grouping."
  (string-trim-right
   (telega-ins--as-string
    (telega-ins--message-header msg))
   (rx (1+ (or " " "\n")))))

(defun telega-bubbles--groupable-p (msg1 msg2)
  "Return non-nil if older MSG1 and newer MSG2 would be grouped by telega.

Matches `telega-chatbuf-msg--pp-inserter': same media album, or same
sender within `telega-chat-group-messages-timespan' with matching headers."
  (and msg1 msg2
       (not (telega-msg-internal-p msg1))
       (not (telega-msg-internal-p msg2))
       (not (telega-msg-special-p msg1))
       (not (telega-msg-special-p msg2))
       (or
        ;; Media album grouping.
        (let ((album-id (plist-get msg2 :media_album_id)))
          (and (not (telega-zerop album-id))
               (equal album-id (plist-get msg1 :media_album_id))))
        ;; Sender + timespan + header prefix (telega's check).
        (and (telega-msg-match-p msg2 `(chat ,telega-chat-group-messages-for))
             (equal (plist-get msg1 :sender_id) (plist-get msg2 :sender_id))
             (< (- (plist-get msg2 :date) (plist-get msg1 :date))
                telega-chat-group-messages-timespan)
             (string-prefix-p (telega-bubbles--header-string msg2)
                              (telega-bubbles--header-string msg1))))))

(defun telega-bubbles--group-messages (msg)
  "Return consecutive grouped messages including MSG (oldest first)."
  (if (or (not (bound-and-true-p telega-chatbuf--ewoc))
          (telega-msg-internal-p msg))
      (list msg)
    (let* ((node (telega-chatbuf--node-by-msg-id (plist-get msg :id)))
           (msgs (list msg)))
      (if (null node)
          msgs
        ;; Walk older messages.
        (let ((n (ewoc-prev telega-chatbuf--ewoc node))
              (cur msg))
          (while n
            (let ((m (ewoc-data n)))
              (if (telega-bubbles--groupable-p m cur)
                  (progn
                    (push m msgs)
                    (setq cur m
                          n (ewoc-prev telega-chatbuf--ewoc n)))
                (setq n nil)))))
        ;; Walk newer messages.
        (let ((n (ewoc-next telega-chatbuf--ewoc node))
              (cur msg))
          (while n
            (let ((m (ewoc-data n)))
              (if (telega-bubbles--groupable-p cur m)
                  (progn
                    (setq msgs (nconc msgs (list m))
                          cur m
                          n (ewoc-next telega-chatbuf--ewoc n)))
                (setq n nil)))))
        msgs))))

(defun telega-bubbles--msg-natural-width (msg &optional max-w)
  "Return natural bubble width for MSG content (with padding).
Hard-wrap to MAX-W so long lines do not exceed the screen."
  (let* ((chat (telega-msg-chat msg))
         (telega-msg--current msg)
         (fwd-info (plist-get msg :forward_info))
         (sender (if (and (telega-replies-p chat) fwd-info)
                     (telega--msg-origin-sender
                      (plist-get fwd-info :origin))
                   (telega-msg-sender msg)))
         (avatar (telega-msg-sender-avatar-image sender))
         (awidth (if (and telega-chat-show-avatars avatar)
                     (length (telega-image--telega-text avatar 1))
                   0))
         (max-w (or max-w (telega-bubbles--available-width awidth)))
         (pad (max 0 telega-bubbles-padding))
         (inner-w (max 1 (- max-w (* 2 pad))))
         (body (let ((telega-chat-fill-column max-w))
                 (telega-ins--as-string
                  (telega-bubbles--ins-body msg chat sender fwd-info
                    :no-header t))))
         (lines (telega-bubbles--wrap-lines
                 (mapcar #'telega-bubbles--prepare-line
                         (telega-bubbles--trim-lines body))
                 inner-w))
         (widths (mapcar (lambda (l)
                           (+ (telega-bubbles--line-width l) (* 2 pad)))
                         lines)))
    (min max-w (apply #'max 1 widths))))

(defun telega-bubbles--group-max-width (msg &optional max-w)
  "Max natural bubble width among consecutive grouped messages of MSG.
Never exceeds MAX-W (screen/fill available width)."
  (let* ((avatar (telega-msg-sender-avatar-image (telega-msg-sender msg)))
         (awidth (if (and telega-chat-show-avatars avatar)
                     (length (telega-image--telega-text avatar 1))
                   0))
         (max-w (or max-w (telega-bubbles--available-width awidth))))
    (min max-w
         (apply #'max 1
                (mapcar (lambda (m)
                          (telega-bubbles--msg-natural-width m max-w))
                        (telega-bubbles--group-messages msg))))))

(defun telega-bubbles--flush-group-refresh (buffer)
  "Refresh grouped messages queued in BUFFER.
This runs from a timer so it cannot re-enter the EWOC pretty printer."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq telega-bubbles--group-refresh-timer nil)
      (let ((ids (prog1 telega-bubbles--pending-group-refresh-ids
                   (setq telega-bubbles--pending-group-refresh-ids nil)))
            (telega-bubbles--refreshing-group t))
        (when (and telega-bubbles-mode
                   (derived-mode-p 'telega-chat-mode)
                   (bound-and-true-p telega-chatbuf--ewoc))
          (with-telega-deferred-events
            (with-telega-buffer-modify
             (telega-save-excursion
               (dolist (id ids)
                 (when-let* ((node (telega-chatbuf--node-by-msg-id id)))
                   (ewoc-invalidate telega-chatbuf--ewoc node)))))))))))

(defun telega-bubbles--schedule-group-refresh (ids)
  "Queue message IDS for refresh after the current EWOC render."
  (dolist (id ids)
    (cl-pushnew id telega-bubbles--pending-group-refresh-ids :test #'equal))
  (unless (timerp telega-bubbles--group-refresh-timer)
    (setq telega-bubbles--group-refresh-timer
          (run-with-timer 0 nil #'telega-bubbles--flush-group-refresh
                          (current-buffer)))))

(defun telega-bubbles--sync-group-width (msg group-width)
  "Update MSG's group width and defer refreshing changed peers.
Refreshing synchronously here would re-enter the EWOC pretty printer and can
move a message past the chat input marker, making telega save it as a draft."
  (unless telega-bubbles--refreshing-group
    (let (refresh-ids)
      (dolist (m (telega-bubbles--group-messages msg))
        (let ((old (plist-get m :telega-bubbles-group-width)))
          (plist-put m :telega-bubbles-group-width group-width)
          (when (and (not (eq m msg))
                     (or (null old) (/= old group-width))
                     (bound-and-true-p telega-chatbuf--ewoc)
                     (telega-chatbuf--node-by-msg-id (plist-get m :id)))
            (push (plist-get m :id) refresh-ids))))
      (when refresh-ids
        (telega-bubbles--schedule-group-refresh refresh-ids)))))

(cl-defun telega-bubbles--ins-bubble
    (msg &key no-header sender addon-header-inserter outgoing)
  "Insert MSG as a bubble.  OUTGOING non-nil means right side."
  (let ((insert-pos (point-marker)))
    (unwind-protect
        (let* ((chat (telega-msg-chat msg))
               (telega-msg--current msg)
               (fwd-info (plist-get msg :forward_info))
               (sender (or sender
                           (if (and (telega-replies-p chat) fwd-info)
                               (telega--msg-origin-sender
                                (plist-get fwd-info :origin))
                             (telega-msg-sender msg))))
               (avatar (telega-msg-sender-avatar-image sender))
               ;; Consecutive grouping: only the first message shows avatar
               ;; (incoming left / outgoing right).  Follow-ups get :no-header.
               (show-avatar-p (and telega-chat-show-avatars avatar (not no-header)))
               ;; Still reserve avatar column so grouped bubbles stay aligned.
               (awidth (if (and telega-chat-show-avatars avatar)
                           (length (telega-image--telega-text avatar 1))
                         0))
               (gaps-p (telega-bubbles--gaps-workaround-p chat))
               (content-width (telega-bubbles--available-width awidth))
               (show-name-p (and (not outgoing)
                                 (or addon-header-inserter (not no-header))))
               (bubble-face (if outgoing
                                'telega-bubbles-out
                              'telega-bubbles-in))
               (pad (max 0 telega-bubbles-padding))
               ;; Cap by screen, then take max across consecutive group.
               (bubble-w (telega-bubbles--group-max-width msg content-width))
               (inner-w (max 1 (- bubble-w (* 2 pad))))
               (body (let ((telega-chat-fill-column content-width))
                       (telega-ins--as-string
                        (telega-bubbles--ins-body msg chat sender fwd-info
                          ;; Name is rendered separately for incoming.
                          :no-header (if addon-header-inserter no-header t)
                          :addon-header-inserter addon-header-inserter))))
               ;; Hard-wrap so no soft-wrapped visual lines break the bubble.
               (lines (telega-bubbles--wrap-lines
                       (mapcar #'telega-bubbles--prepare-line
                               (telega-bubbles--trim-lines body))
                       inner-w))
               (start-col (if outgoing
                              (max 0 (- content-width bubble-w))
                            awidth))
               (end-col (+ start-col bubble-w))
               ;; Avatar slices emitted.  With gaps-p, a single 2-line image
               ;; sets this to 2 immediately.
               (ava-i 0)
               (row 0))

          (plist-put msg :telega-bubbles-group-width bubble-w)
          (telega-bubbles--sync-group-width msg bubble-w)

          ;; Ensure layout calculation did not move point away from the EWOC
          ;; node slot (e.g., into the chat input area).
          (goto-char insert-pos)

          ;; Incoming: [ava] Name time  then bubble...
          ;; With gaps workaround, full 2-line avatar sits on the name line.
          (when show-name-p
            (when show-avatar-p
              (telega-bubbles--ins-avatar avatar 0 gaps-p)
              (setq ava-i (if gaps-p 2 1)))
            (telega-ins--msg-sender sender :with-username-p nil)
            (when-let ((date (or (telega--tl-get msg :scheduling_state :send_date)
                                 (plist-get msg :date))))
              (telega-ins--with-face 'telega-shadow
                (telega-ins " ")
                (telega-ins--date date)))
            (telega-ins "\n"))

          ;; Outgoing: blank line above the first bubble of a group.
          (when (and outgoing (not no-header))
            (telega-ins "\n"))

          (dolist (line lines)
            (when (> row 0)
              (telega-ins "\n"))
            (if outgoing
                (progn
                  (when (> start-col 0)
                    (telega-ins--move-to-column start-col))
                  (telega-bubbles--ins-bubble-row line end-col bubble-face)
                  (when (and show-avatar-p (< ava-i 2))
                    (telega-ins--move-to-column content-width)
                    (telega-bubbles--ins-avatar avatar ava-i gaps-p)
                    (setq ava-i (if gaps-p 2 (1+ ava-i)))))
              (progn
                (cond
                 ((and show-avatar-p (< ava-i 2))
                  (telega-bubbles--ins-avatar avatar ava-i gaps-p)
                  (setq ava-i (if gaps-p 2 (1+ ava-i))))
                 ((> awidth 0)
                  (telega-ins (telega-bubbles--make-pad awidth))))
                (telega-bubbles--ins-bubble-row line end-col bubble-face)))
            (setq row (1+ row)))

          ;; Only needed without gaps workaround (two 1-line slices).
          (while (and show-avatar-p (not gaps-p) (< ava-i 2))
            (telega-ins "\n")
            (if outgoing
                (progn
                  (telega-ins--move-to-column content-width)
                  (telega-ins--image avatar ava-i))
              (telega-ins--image avatar ava-i))
            (setq ava-i (1+ ava-i))))
      (set-marker insert-pos nil)))
  t)

(cl-defun telega-bubbles-ins-message (msg &rest args)
  "Inserter: bubble layout for normal messages, default for special."
  (declare (indent 1))
  ;; Use (is-outgoing t) so pending/sending messages stay on the right.
  ;; Plain `is-outgoing' is nil while `:sending_state' is set, which
  ;; caused a left-then-right jump after send succeeds.
  (let ((outgoing (telega-msg-match-p msg '(is-outgoing t))))
    (cond
     ((telega-msg-special-p msg)
      (apply #'telega-ins--message msg args))
     ((telega-msg-marked-p msg)
      (telega-ins--line-wrap-prefix (telega-symbol 'mark)
        (apply #'telega-bubbles--ins-bubble msg
               (append args (list :outgoing outgoing)))))
     (t
      (apply #'telega-bubbles--ins-bubble msg
             (append args (list :outgoing outgoing)))))))

;;;###autoload
(defun telega-bubbles-mode (&optional arg)
  "Toggle WeChat-style bubbles in telega.
With ARG, enable if positive, disable otherwise."
  (interactive (list (or current-prefix-arg 'toggle)))
  (let ((enable (if (eq arg 'toggle)
                    (not telega-bubbles-mode)
                  (> (prefix-numeric-value arg) 0))))
    (if enable
        (progn
          (unless telega-bubbles--default-inserter
            (setq telega-bubbles--default-inserter
                  telega-inserter-for-msg-button))
          (setq telega-inserter-for-msg-button
                #'telega-bubbles-ins-message
                telega-bubbles-mode t)
          (advice-add 'telega-chatbuf--switch-in :after
                      #'telega-bubbles--maybe-recenter-prompt)
          (advice-add 'telega-chat--pop-to-buffer :after
                      #'telega-bubbles--maybe-recenter-prompt))
      (advice-remove 'telega-chatbuf--switch-in
                     #'telega-bubbles--maybe-recenter-prompt)
      (advice-remove 'telega-chat--pop-to-buffer
                     #'telega-bubbles--maybe-recenter-prompt)
      (when (timerp telega-bubbles--recenter-timer)
        (cancel-timer telega-bubbles--recenter-timer)
        (setq telega-bubbles--recenter-timer nil))
      (when telega-bubbles--default-inserter
        (setq telega-inserter-for-msg-button
              telega-bubbles--default-inserter))
      (setq telega-bubbles-mode nil))
    (when (called-interactively-p 'any)
      (message "telega-bubbles-mode %s"
               (if telega-bubbles-mode "enabled" "disabled")))
    telega-bubbles-mode))

(provide 'telega-bubbles)

;;; telega-bubbles.el ends here
