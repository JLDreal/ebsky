;;; ebsky.el --- A Bluesky client for Emacs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: Abby
;; Version: 0.1.0
;; Package-Requires: ((emacs "27.1") (request "0.3.3"))
;; Keywords: comm, bsky, bluesky
;; URL: https://github.com/TODO/ebsky

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A Bluesky (AT Protocol) client for Emacs.
;; Provides feed browsing and posting via a formatted buffer.
;;
;; Usage:
;;   M-x ebsky   — open the feed buffer

;;; Code:

(require 'ebsky-auth)
(require 'ebsky-api)
(require 'url)

;;; Faces

(defface ebsky-display-name-face
  '((t :weight bold))
  "Face for the post author's display name.")

(defface ebsky-handle-face
  '((t :foreground "cyan"))
  "Face for the post author's @handle.")

(defface ebsky-date-face
  '((t :foreground "gray"))
  "Face for the post date.")

(defface ebsky-separator-face
  '((t :foreground "gray"))
  "Face for the post separator lines.")

(defface ebsky-image-face
  '((t :foreground "blue" :slant italic))
  "Face for image placeholder text.")

(defface ebsky-stats-face
  '((t :foreground "gray"))
  "Face for post statistics (like and reply counts).")

(defface ebsky-liked-face
  '((t :foreground "red"))
  "Face for the like indicator when the viewer has liked a post.")

(defface ebsky-compose-counter-face
  '((t :foreground "gray"))
  "Face for the character counter when within the limit.")

(defface ebsky-compose-counter-warn-face
  '((t :foreground "yellow"))
  "Face for the character counter when close to the limit.")

(defface ebsky-compose-counter-over-face
  '((t :foreground "red" :weight bold))
  "Face for the character counter when over the limit.")

(defconst ebsky-compose-char-limit 300
  "Maximum number of characters allowed in a Bluesky post.")


;;; Feed buffer

(defvar ebsky-feed-buffer-name "*ebsky*"
  "Name of the ebsky feed buffer.")

(defvar ebsky-feed-items nil
  "List of raw feed items currently displayed.")

(defun ebsky--text-width (&optional window)
  "Return the usable text width of WINDOW, excluding margins."
  (let ((win (or window (selected-window))))
    (- (window-body-width win)
       (or (car (window-margins win)) 0)
       (or (cdr (window-margins win)) 0))))

(defun ebsky--separator (&optional col-width)
  "Return a separator string of COL-WIDTH (default: full window text width)."
  (propertize (make-string (or col-width (ebsky--text-width)) ?─)
              'face 'ebsky-separator-face))


;;; Post rendering

(defun ebsky--insert-image (thumb alt)
  "Fetch image from THUMB URL and insert it inline, falling back to ALT text."
  (if (and (not (string-empty-p thumb)) (display-images-p))
      (condition-case _
          (let* ((buf  (url-retrieve-synchronously thumb t t 5))
                 (data (when buf
                         (with-current-buffer buf
                           (goto-char (point-min))
                           (when (re-search-forward "\r?\n\r?\n" nil t)
                             (buffer-substring-no-properties (point) (point-max)))))))
            (if data
                (progn (insert-image (create-image data nil t)
                                     (if (string-empty-p alt) "[image]" alt))
                       (insert "\n"))
              (insert (propertize (if (string-empty-p alt) "[image]"
                                    (concat "[image: " alt "]"))
                                  'face 'ebsky-image-face) "\n")))
        (error
         (insert (propertize (if (string-empty-p alt) "[image]"
                               (concat "[image: " alt "]"))
                             'face 'ebsky-image-face) "\n")))
    (insert (propertize (if (string-empty-p alt) "[image]"
                           (concat "[image: " alt "]"))
                       'face 'ebsky-image-face) "\n")))

(defun ebsky--render-post-card (post &optional indent-str)
  "Insert a formatted post card for POST into the current buffer.
INDENT-STR is prepended visually to each line via text properties (default \"\").
Tags the inserted region with the `ebsky-post-data' text property."
  (let* ((record       (alist-get 'record post))
         (author       (alist-get 'author post))
         (display-name (or (alist-get 'displayName author) ""))
         (handle       (or (alist-get 'handle author) "unknown"))
         (text         (or (alist-get 'text record) ""))
         (indexed      (or (alist-get 'indexedAt post) ""))
         (date         (substring indexed 0 (min 10 (length indexed))))
         (embed        (alist-get 'embed post))
         (images       (when embed
                         (or (alist-get 'images embed)
                             (alist-get 'images (alist-get 'media embed)))))
         (viewer       (alist-get 'viewer post))
         (like-uri     (alist-get 'like viewer))
         (like-count   (or (alist-get 'likeCount post) 0))
         (reply-count  (or (alist-get 'replyCount post) 0))
         (indent       (or indent-str ""))
         (col-width    (max 40 (- (ebsky--text-width) (length indent))))
         (sep-width    (- (ebsky--text-width) (length indent) 5))
         (name-str     (propertize display-name 'face 'ebsky-display-name-face))
         (date-str     (propertize date 'face 'ebsky-date-face))
         (pad          (max 1 (- col-width (length display-name) (length date))))
         (like-str     (if like-uri
                           (propertize (format "♥ %d" like-count) 'face 'ebsky-liked-face)
                         (propertize (format "♥ %d" like-count) 'face 'ebsky-stats-face)))
         (stats-str    (concat like-str
                               (propertize (format "  💬 %d" reply-count)
                                           'face 'ebsky-stats-face))))
    (let ((start (point)))
      (insert name-str (make-string pad ?\s) date-str "\n")
      (insert (propertize (concat "@" handle) 'face 'ebsky-handle-face) "\n")
      (insert (ebsky--separator sep-width) "\n")
      (unless (string-empty-p text)
        (let ((text-start (point)))
          (insert text "\n")
          (let ((fill-column col-width))
            (fill-region text-start (point)))))
      (when images
        (seq-do (lambda (img)
                  (ebsky--insert-image (or (alist-get 'thumb img) "")
                                       (or (alist-get 'alt img) "")))
                images))
      (insert stats-str "\n")
      (insert (ebsky--separator sep-width) "\n\n")
      ;; tag the whole region for interaction
      (put-text-property start (point) 'ebsky-post-data post)
      (when (not (string-empty-p indent))
        (add-text-properties start (point)
                             `(line-prefix ,indent wrap-prefix ,indent))))))

(defun ebsky--render-item (item)
  "Insert a formatted post card for feed ITEM."
  (ebsky--render-post-card (alist-get 'post item)))

(defun ebsky--render-feed (items)
  "Render all feed ITEMS into the current buffer."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (seq-do #'ebsky--render-item items)))

;;; Thread rendering

(defun ebsky--collect-parents (node)
  "Return a list of parent post objects from oldest to newest, not including NODE's post."
  (let ((parent (alist-get 'parent node)))
    (when (and parent
               (equal (alist-get '$type parent) "app.bsky.feed.defs#threadViewPost"))
      (append (ebsky--collect-parents parent)
              (list (alist-get 'post parent))))))

(defun ebsky--render-thread-node (node depth)
  "Recursively render thread NODE and its replies at indentation DEPTH."
  (when (equal (alist-get '$type node) "app.bsky.feed.defs#threadViewPost")
    (ebsky--render-post-card (alist-get 'post node)
                              (make-string (* depth 2) ?\s))
    (seq-do (lambda (reply)
              (ebsky--render-thread-node reply (1+ depth)))
            (alist-get 'replies node))))

;;; Navigation

(defun ebsky--post-start (&optional pos)
  "Return start position of the post at POS (default: point), or nil."
  (let ((p (or pos (point))))
    (when (get-text-property p 'ebsky-post-data)
      (or (previous-single-property-change (1+ p) 'ebsky-post-data nil (point-min))
          (point-min)))))

(defun ebsky-next-post ()
  "Move to the start of the next post."
  (interactive)
  (let ((end (next-single-property-change (point) 'ebsky-post-data nil (point-max))))
    (if (< end (point-max))
        (goto-char end)
      (message "No more posts"))))

(defun ebsky-previous-post ()
  "Move to the start of the current or previous post."
  (interactive)
  (let ((start (ebsky--post-start)))
    (cond
     ((null start) (message "No post at point"))
     ((> (point) start) (goto-char start))
     ((> start (point-min))
      (let ((prev (ebsky--post-start (1- start))))
        (if prev (goto-char prev)
          (message "Already at first post"))))
     (t (message "Already at first post")))))

;;; Interaction

(defun ebsky--post-at-point ()
  "Return the post alist at point, or nil."
  (get-text-property (point) 'ebsky-post-data))

(defun ebsky-like-post-at-point ()
  "Toggle like on the post at point."
  (interactive)
  (let ((post (ebsky--post-at-point)))
    (unless post (user-error "No post at point"))
    (let* ((uri      (alist-get 'uri post))
           (cid      (alist-get 'cid post))
           (viewer   (alist-get 'viewer post))
           (like-uri (alist-get 'like viewer)))
      (if like-uri
          (if (ebsky-api-unlike-post like-uri)
              (message "Unliked.")
            (user-error "Failed to unlike post"))
        (if (ebsky-api-like-post uri cid)
            (message "Liked!")
          (user-error "Failed to like post"))))))

(defun ebsky-open-thread-at-point ()
  "Open the comment thread for the post at point."
  (interactive)
  (let ((post (ebsky--post-at-point)))
    (unless post (user-error "No post at point"))
    (let* ((uri    (alist-get 'uri post))
           (thread (ebsky-api-get-thread uri)))
      (unless thread (user-error "Could not fetch thread"))
      (let ((buf (get-buffer-create "*ebsky-thread*")))
        (with-current-buffer buf
          (ebsky-thread-mode)
          (let ((inhibit-read-only t))
            (erase-buffer)
            (dolist (p (ebsky--collect-parents thread))
              (ebsky--render-post-card p ""))
            (ebsky--render-thread-node thread 0))
          (goto-char (point-min)))
        (pop-to-buffer buf '((display-buffer-below-selected)
                             (window-height . 20)))))))

(defun ebsky-reply-to-post-at-point ()
  "Open a compose buffer pre-addressed as a reply to the post at point."
  (interactive)
  (unless (ebsky--ensure-session)
    (user-error "Authentication failed"))
  (let ((post (ebsky--post-at-point)))
    (unless post (user-error "No post at point"))
    (let* ((author (alist-get 'author post))
           (handle (alist-get 'handle author))
           (buf (get-buffer-create ebsky-compose-buffer-name)))
      (with-current-buffer buf
        (ebsky-compose-mode)
        (erase-buffer)
        (setq ebsky--compose-attachments nil
              ebsky--compose-reply-to post)
        (insert (concat "@" handle " "))
        (ebsky--compose-update-header))
      (pop-to-buffer buf '((display-buffer-below-selected)
                           (window-height . 10))))))

;;; Compose buffer

(defvar ebsky-compose-buffer-name "*ebsky-compose*"
  "Name of the ebsky compose buffer.")

(defvar-local ebsky--compose-attachments nil
  "List of (file-path . alt-text) cons pairs attached to this compose buffer.")

(defvar-local ebsky--compose-reply-to nil
  "The post alist this compose buffer is replying to, or nil for a new post.")

(defun ebsky--compose-update-header ()
  "Refresh `header-line-format' to reflect current attachment and char count state."
  (let* ((count (length (buffer-string)))
         (remaining (- ebsky-compose-char-limit count))
         (counter-face (cond ((< remaining 0)  'ebsky-compose-counter-over-face)
                             ((< remaining 20) 'ebsky-compose-counter-warn-face)
                             (t                'ebsky-compose-counter-face)))
         (counter-str (propertize (format "%d/%d" count ebsky-compose-char-limit)
                                  'face counter-face)))
    (setq header-line-format
          (concat (if ebsky--compose-reply-to "Replying  " "")
                  "C-c C-p: send  C-c C-c: cancel  C-c C-a: attach image"
                  (when ebsky--compose-attachments
                    (format "  [%d image(s) attached]"
                            (length ebsky--compose-attachments)))
                  "  " counter-str))))

(defun ebsky-compose-attach (file)
  "Attach an image FILE to the current compose buffer, prompting for alt text."
  (interactive "fImage file: ")
  (unless (derived-mode-p 'ebsky-compose-mode)
    (user-error "Not in an ebsky compose buffer"))
  (let ((alt (read-string "Alt text (optional): ")))
    (push (cons (expand-file-name file) alt) ebsky--compose-attachments)
    (ebsky--compose-update-header)
    (message "Attached: %s" (file-name-nondirectory file))))

(defun ebsky-compose-send ()
  "Upload attachments (if any) and post the buffer contents to Bluesky."
  (interactive)
  (unless (derived-mode-p 'ebsky-compose-mode)
    (user-error "Not in an ebsky compose buffer"))
  (let ((text (string-trim (buffer-string))))
    (when (string-empty-p text)
      (user-error "Post is empty"))
    (when (> (length text) ebsky-compose-char-limit)
      (user-error "Post exceeds %d character limit (%d chars)"
                  ebsky-compose-char-limit (length text)))
    (let* ((attachments (reverse ebsky--compose-attachments))
           (images (when attachments
                     (message "Uploading %d image(s)…" (length attachments))
                     (mapcar (lambda (pair)
                               (let ((blob (ebsky-api-upload-blob (car pair))))
                                 (unless blob
                                   (user-error "Failed to upload %s"
                                               (file-name-nondirectory (car pair))))
                                 (cons blob (cdr pair))))
                             attachments))))
      (if (ebsky-api-create-post text images ebsky--compose-reply-to)
          (progn
            (message "Posted!")
            (kill-buffer (current-buffer)))
        (user-error "Failed to post")))))

(defun ebsky-compose-abort ()
  "Discard the compose buffer without posting."
  (interactive)
  (kill-buffer (current-buffer))
  (message "Post cancelled."))

(defvar ebsky-compose-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-p") #'ebsky-compose-send)
    (define-key map (kbd "C-c C-c") #'ebsky-compose-abort)
    (define-key map (kbd "C-c C-a") #'ebsky-compose-attach)
    map)
  "Keymap for `ebsky-compose-mode'.")

(defun ebsky--compose-after-change (&rest _)
  "Update the header after buffer changes."
  (ebsky--compose-update-header))

(define-derived-mode ebsky-compose-mode text-mode "Ebsky-Compose"
  "Major mode for composing a Bluesky post."
  (setq truncate-lines nil
        word-wrap t)
  (add-hook 'after-change-functions #'ebsky--compose-after-change nil t)
  (ebsky--compose-update-header))

;;; Modes

(defvar ebsky-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "g")   #'ebsky-refresh)
    (define-key map (kbd "p")   #'ebsky-post)
    (define-key map (kbd "n")   #'ebsky-next-post)
    (define-key map (kbd "P")   #'ebsky-previous-post)
    (define-key map (kbd "l")   #'ebsky-like-post-at-point)
    (define-key map (kbd "r")   #'ebsky-reply-to-post-at-point)
    (define-key map (kbd "RET") #'ebsky-open-thread-at-point)
    map)
  "Keymap for `ebsky-mode'.")

(define-derived-mode ebsky-mode special-mode "Ebsky"
  "Major mode for browsing a Bluesky feed."
  (setq truncate-lines nil
        word-wrap t)
)

(defvar ebsky-thread-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "n") #'ebsky-next-post)
    (define-key map (kbd "P") #'ebsky-previous-post)
    (define-key map (kbd "l") #'ebsky-like-post-at-point)
    (define-key map (kbd "r") #'ebsky-reply-to-post-at-point)
    map)
  "Keymap for `ebsky-thread-mode'.")

(define-derived-mode ebsky-thread-mode special-mode "Ebsky-Thread"
  "Major mode for viewing a Bluesky post thread."
  (setq truncate-lines nil
        word-wrap t))

;;; Entry points

(defun ebsky--ensure-session ()
  "Ensure a valid session exists, prompting for credentials if needed.
Tries in order: existing session, saved refresh token, auth-source, prompt.
Returns t if authenticated, nil otherwise."
  (or ebsky--session
      (ebsky--load-saved-session)
      (when-let ((creds (ebsky--auth-source-credentials)))
        (ebsky-auth-create-session (car creds) (cadr creds)))
      (let* ((handle   (read-string "Bluesky handle: "))
             (password (read-passwd  "App password: ")))
        (ebsky-auth-create-session handle password))))

(defun ebsky-refresh ()
  "Reload the timeline in the current ebsky buffer."
  (interactive)
  (let ((items (ebsky-api-get-timeline)))
    (setq ebsky-feed-items items)
    (ebsky--render-feed items)))

;;;###autoload
(defun ebsky ()
  "Open the Bluesky feed buffer."
  (interactive)
  (unless (ebsky--ensure-session)
    (user-error "Authentication failed"))
  (let ((buf (get-buffer-create ebsky-feed-buffer-name)))
    (with-current-buffer buf
      (ebsky-mode)
      (ebsky-refresh))
    (switch-to-buffer buf)))

;;;###autoload
(defun ebsky-post ()
  "Open a compose buffer for a new Bluesky post.
If a region is active, pre-fill it with the selected text."
  (interactive)
  (unless (ebsky--ensure-session)
    (user-error "Authentication failed"))
  (let ((initial-text (when (use-region-p)
                        (buffer-substring-no-properties
                         (region-beginning) (region-end)))))
    (let ((buf (get-buffer-create ebsky-compose-buffer-name)))
      (with-current-buffer buf
        (ebsky-compose-mode)
        (erase-buffer)
        (setq ebsky--compose-attachments nil
              ebsky--compose-reply-to nil)
        (when initial-text
          (insert initial-text))
        (ebsky--compose-update-header))
      (pop-to-buffer buf '((display-buffer-below-selected)
                           (window-height . 10))))))

(provide 'ebsky)
;;; ebsky.el ends here
