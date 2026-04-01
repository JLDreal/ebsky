;;; ebsky-api.el --- AT Protocol API calls for ebsky  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Wrappers around the Bluesky XRPC HTTP endpoints.
;; All functions assume a valid session exists in `ebsky--session'.

;;; Code:

(require 'request)
(require 'json)
(require 'ebsky-auth)

(defconst ebsky-api-base-url "https://bsky.social/xrpc"
  "Base URL for the Bluesky XRPC API.")

;;; Internal helpers

(defun ebsky--api-headers ()
  (when ebsky--session
    (list (cons "Authorization" (concat "Bearer " (plist-get ebsky--session :access-jwt)))
          (cons "Content-Type" "application/json"))))

(defun ebsky--mime-type (file-path)
  "Return the MIME type string for FILE-PATH based on its extension."
  (let ((ext (downcase (or (file-name-extension file-path) ""))))
    (cond ((member ext '("jpg" "jpeg")) "image/jpeg")
          ((string= ext "png")  "image/png")
          ((string= ext "gif")  "image/gif")
          ((string= ext "webp") "image/webp")
          (t "application/octet-stream"))))

;;; Public API

(defun ebsky-api-get-timeline (&optional limit)
  "Return a list of feed items from the home timeline.
LIMIT is the maximum number of posts to fetch (default 50).
Returns nil if no session is active."
  (when ebsky--session
    (let (result)
      (request (concat ebsky-api-base-url "/app.bsky.feed.getTimeline")
        :type "GET"
        :headers (ebsky--api-headers)
        :params (when limit (list (cons "limit" (number-to-string limit))))
        :parser 'json-read
        :sync t
        :success (cl-function
                  (lambda (&key data &allow-other-keys)
                    (setq result (append (alist-get 'feed data) nil))))
        :error (cl-function
                (lambda (&key _error-thrown &allow-other-keys)
                  nil)))
      result)))

(defun ebsky-api-upload-blob (file-path)
  "Upload the image at FILE-PATH as a blob.
Returns the blob ref alist on success, nil on failure."
  (when (and ebsky--session (file-readable-p file-path))
    (let* ((mime-type (ebsky--mime-type file-path))
           (data (with-temp-buffer
                   (set-buffer-multibyte nil)
                   (insert-file-contents-literally file-path)
                   (buffer-string)))
           result)
      (request (concat ebsky-api-base-url "/com.atproto.repo.uploadBlob")
        :type "POST"
        :headers (list (cons "Authorization"
                             (concat "Bearer " (plist-get ebsky--session :access-jwt)))
                       (cons "Content-Type" mime-type))
        :data data
        :parser 'json-read
        :sync t
        :success (cl-function
                  (lambda (&key data &allow-other-keys)
                    (setq result (alist-get 'blob data))))
        :error (cl-function
                (lambda (&key &allow-other-keys) nil)))
      result)))

(defun ebsky-api-create-post (text &optional images reply-post)
  "Create a new post with TEXT on Bluesky.
IMAGES is an optional list of (blob-ref . alt-text) cons pairs.
REPLY-POST, if non-nil, is the post alist being replied to.
Returns t on success, nil on failure or when TEXT is empty or no session exists."
  (when (and ebsky--session (not (string-empty-p text)))
    (let* ((record `(("$type"     . "app.bsky.feed.post")
                     ("text"      . ,text)
                     ("createdAt" . ,(format-time-string "%Y-%m-%dT%H:%M:%S.000Z" nil t))))
           (record (if reply-post
                       (let* ((p-uri (alist-get 'uri reply-post))
                              (p-cid (alist-get 'cid reply-post))
                              (existing-reply (alist-get 'reply (alist-get 'record reply-post)))
                              (root-ref (or (alist-get 'root existing-reply)
                                            `(("uri" . ,p-uri) ("cid" . ,p-cid))))
                              (parent-ref `(("uri" . ,p-uri) ("cid" . ,p-cid))))
                         (append record `(("reply" . (("root"   . ,root-ref)
                                                       ("parent" . ,parent-ref))))))
                     record))
           (record (if images
                       (append record
                               `(("embed" . (("$type"  . "app.bsky.embed.images")
                                             ("images" . ,(vconcat
                                                           (mapcar (lambda (img)
                                                                     `(("image" . ,(car img))
                                                                       ("alt"   . ,(cdr img))))
                                                                   images)))))))
                     record))
           success)
      (request (concat ebsky-api-base-url "/com.atproto.repo.createRecord")
        :type "POST"
        :headers (ebsky--api-headers)
        :data (json-encode
               `(("repo"       . ,(plist-get ebsky--session :did))
                 ("collection" . "app.bsky.feed.post")
                 ("record"     . ,record)))
        :parser 'json-read
        :sync t
        :success (cl-function
                  (lambda (&key _data &allow-other-keys)
                    (setq success t)))
        :error (cl-function
                (lambda (&key _error-thrown &allow-other-keys)
                  nil)))
      success)))

(defun ebsky-api-like-post (uri cid)
  "Like the post identified by URI and CID.
Returns the like record URI on success, nil on failure."
  (when ebsky--session
    (let (result)
      (request (concat ebsky-api-base-url "/com.atproto.repo.createRecord")
        :type "POST"
        :headers (ebsky--api-headers)
        :data (json-encode
               `(("repo"       . ,(plist-get ebsky--session :did))
                 ("collection" . "app.bsky.feed.like")
                 ("record"     . (("$type"     . "app.bsky.feed.like")
                                  ("subject"   . (("uri" . ,uri) ("cid" . ,cid)))
                                  ("createdAt" . ,(format-time-string "%Y-%m-%dT%H:%M:%S.000Z" nil t))))))
        :parser 'json-read
        :sync t
        :success (cl-function
                  (lambda (&key data &allow-other-keys)
                    (setq result (alist-get 'uri data))))
        :error (cl-function
                (lambda (&key &allow-other-keys) nil)))
      result)))

(defun ebsky-api-unlike-post (like-uri)
  "Delete the like record at LIKE-URI.
Returns t on success, nil on failure."
  (when ebsky--session
    (let (success
          (rkey (car (last (split-string like-uri "/")))))
      (request (concat ebsky-api-base-url "/com.atproto.repo.deleteRecord")
        :type "POST"
        :headers (ebsky--api-headers)
        :data (json-encode
               `(("repo"       . ,(plist-get ebsky--session :did))
                 ("collection" . "app.bsky.feed.like")
                 ("rkey"       . ,rkey)))
        :parser 'json-read
        :sync t
        :success (cl-function
                  (lambda (&key &allow-other-keys)
                    (setq success t)))
        :error (cl-function
                (lambda (&key &allow-other-keys) nil)))
      success)))

(defun ebsky-api-get-thread (uri)
  "Fetch the post thread rooted at URI.
Returns the thread node alist, or nil on failure."
  (when ebsky--session
    (let (result)
      (request (concat ebsky-api-base-url "/app.bsky.feed.getPostThread")
        :type "GET"
        :headers (ebsky--api-headers)
        :params `(("uri" . ,uri))
        :parser 'json-read
        :sync t
        :success (cl-function
                  (lambda (&key data &allow-other-keys)
                    (setq result (alist-get 'thread data))))
        :error (cl-function
                (lambda (&key &allow-other-keys) nil)))
      result)))

(provide 'ebsky-api)
;;; ebsky-api.el ends here
