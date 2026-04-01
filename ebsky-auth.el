;;; ebsky-auth.el --- Authentication for ebsky  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Handles credential retrieval via auth-source and session management
;; with the Bluesky AT Protocol API.
;;
;; Session persistence: on successful login the refresh JWT is saved to
;; `ebsky--session-file'.  On the next Emacs start, `ebsky--load-saved-session'
;; exchanges that token for a fresh access/refresh pair automatically.

;;; Code:

(require 'auth-source)
(require 'request)
(require 'json)

;;; State

(defvar ebsky--session nil
  "Current authenticated session plist.
Keys: :access-jwt :refresh-jwt :handle :did")

(defvar ebsky--base-url "https://bsky.social/"
  "Base URL for the Bluesky API.")

(defvar ebsky--session-file
  (expand-file-name "ebsky-session" user-emacs-directory)
  "File used to persist the Bluesky refresh token between Emacs sessions.")

(defun ebsky--url (endpoint)
  "Return the full API URL for ENDPOINT."
  (concat ebsky--base-url endpoint))

;;; Internal helpers

(defun ebsky--auth-parse-response (data)
  "Parse a createSession/refreshSession response DATA alist into a session plist.
Returns a plist with keys :access-jwt :refresh-jwt :handle :did,
or nil if required fields accessJwt or did are missing."
  (let ((access-jwt  (alist-get 'accessJwt data))
        (refresh-jwt (alist-get 'refreshJwt data))
        (handle (alist-get 'handle data))
        (did (alist-get 'did data)))
    (when (and access-jwt did)
      (list :access-jwt access-jwt :refresh-jwt refresh-jwt :handle handle :did did))))

(defun ebsky--save-session ()
  "Persist the refresh JWT and identity to `ebsky--session-file'."
  (when ebsky--session
    (with-temp-file ebsky--session-file
      (insert (format "%S\n"
                      (list :refresh-jwt (plist-get ebsky--session :refresh-jwt)
                            :handle      (plist-get ebsky--session :handle)
                            :did         (plist-get ebsky--session :did)))))))

;;; Public API

(defun ebsky-auth-clear-session ()
  "Clear the current authenticated session and remove the saved token file."
  (setq ebsky--session nil)
  (when (file-exists-p ebsky--session-file)
    (delete-file ebsky--session-file)))

(defun ebsky-auth-create-session (handle password)
  "Authenticate with HANDLE and PASSWORD against the Bluesky API.
On success, populates `ebsky--session', saves the refresh token, and returns t.
On failure, returns nil."
  (request (ebsky--url "xrpc/com.atproto.server.createSession")
      :type "POST"
      :headers '(("Content-Type" . "application/json"))
      :data (json-encode (list (cons "identifier" handle) (cons "password" password)))
      :parser 'json-read
      :sync t
      :success (cl-function
                (lambda (&key data &allow-other-keys)
                  (setq ebsky--session (ebsky--auth-parse-response data))
                  (ebsky--save-session)))
      :error (cl-function
              (lambda (&key &allow-other-keys)
                nil)))
  (if ebsky--session t nil))

(defun ebsky-auth-refresh-session ()
  "Refresh the access token using the stored refresh JWT.
Returns t on success, nil on failure (clears the session on failure)."
  (when-let ((refresh-jwt (and ebsky--session
                               (plist-get ebsky--session :refresh-jwt))))
    (request (ebsky--url "xrpc/com.atproto.server.refreshSession")
        :type "POST"
        :headers `(("Authorization" . ,(concat "Bearer " refresh-jwt)))
        :parser 'json-read
        :sync t
        :success (cl-function
                  (lambda (&key data &allow-other-keys)
                    (setq ebsky--session (ebsky--auth-parse-response data))
                    (ebsky--save-session)))
        :error (cl-function
                (lambda (&key &allow-other-keys)
                  (setq ebsky--session nil))))
    (if ebsky--session t nil)))

(defun ebsky--load-saved-session ()
  "Restore a session from `ebsky--session-file' by refreshing its token.
Returns t if a valid session is restored, nil otherwise."
  (when (file-readable-p ebsky--session-file)
    (condition-case nil
        (progn
          (with-temp-buffer
            (insert-file-contents ebsky--session-file)
            (setq ebsky--session (read (current-buffer))))
          (ebsky-auth-refresh-session))
      (error
       (setq ebsky--session nil)
       nil))))

(defun ebsky--auth-source-credentials ()
  "Return (handle password) from auth-source for bsky.social, or nil."
  (when-let ((entry (car (auth-source-search :host "bsky.social" :max 1))))
    (let* ((handle  (plist-get entry :user))
           (secret  (plist-get entry :secret))
           (password (if (functionp secret) (funcall secret) secret)))
      (when (and handle password)
        (list handle password)))))

(provide 'ebsky-auth)
;;; ebsky-auth.el ends here
