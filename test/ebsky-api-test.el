;;; ebsky-api-test.el --- Tests for ebsky-api  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'ebsky-api)

;;; Helpers

(defun ebsky-test--set-session ()
  "Set a fake session for tests that require authentication."
  (setq ebsky--session
        '(:access-jwt "test-access-token"
          :refresh-jwt "test-refresh-token"
          :handle "test.bsky.social"
          :did "did:plc:test123")))

;;; ebsky--api-headers

(ert-deftest ebsky-api-headers-authorization ()
  "Headers include Authorization: Bearer <access-jwt>."
  (ebsky-test--set-session)
  (let ((headers (ebsky--api-headers)))
    (should (equal (cdr (assoc "Authorization" headers))
                   "Bearer test-access-token"))))

(ert-deftest ebsky-api-headers-content-type ()
  "Headers include Content-Type: application/json."
  (ebsky-test--set-session)
  (let ((headers (ebsky--api-headers)))
    (should (equal (cdr (assoc "Content-Type" headers))
                   "application/json"))))

(ert-deftest ebsky-api-headers-no-session ()
  "Headers returns nil when no session is active."
  (setq ebsky--session nil)
  (should (null (ebsky--api-headers))))

;;; ebsky-api-get-timeline

(ert-deftest ebsky-api-get-timeline-returns-posts ()
  "get-timeline returns a list of feed items on success."
  (ebsky-test--set-session)
  (cl-letf (((symbol-function 'request)
             (lambda (_url &rest args)
               (let ((success-fn (plist-get args :success)))
                 (funcall success-fn
                          :data '((feed . [((post . ((text . "Hello"))))]))))))
           )
    (let ((result (ebsky-api-get-timeline)))
      (should (not (null result))))))

(ert-deftest ebsky-api-get-timeline-no-session ()
  "get-timeline returns nil when no session is active."
  (setq ebsky--session nil)
  (should (null (ebsky-api-get-timeline))))

;;; ebsky-api-create-post

(ert-deftest ebsky-api-create-post-success ()
  "create-post returns t on a successful API response."
  (ebsky-test--set-session)
  (cl-letf (((symbol-function 'request)
             (lambda (_url &rest args)
               (let ((success-fn (plist-get args :success)))
                 (funcall success-fn :data '((uri . "at://test")))))))
    (should (eq t (ebsky-api-create-post "Hello Bluesky")))))

(ert-deftest ebsky-api-create-post-failure ()
  "create-post returns nil on an API error."
  (ebsky-test--set-session)
  (cl-letf (((symbol-function 'request)
             (lambda (_url &rest args)
               (let ((error-fn (plist-get args :error)))
                 (funcall error-fn :error-thrown '(error "Forbidden"))))))
    (should (null (ebsky-api-create-post "Hello Bluesky")))))

(ert-deftest ebsky-api-create-post-empty-text ()
  "create-post returns nil without making a request when text is empty."
  (ebsky-test--set-session)
  (should (null (ebsky-api-create-post ""))))

(ert-deftest ebsky-api-create-post-no-session ()
  "create-post returns nil when no session is active."
  (setq ebsky--session nil)
  (should (null (ebsky-api-create-post "Hello Bluesky"))))

;;; ebsky-api-test.el ends here
