;;; ebsky-auth-test.el --- Tests for ebsky-auth  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'ebsky-auth)

;;; ebsky--auth-parse-response

(ert-deftest ebsky-auth-parse-response-returns-plist ()
  "A complete response returns a plist with all four keys."
  (let* ((data '((accessJwt  . "access-token-123")
                 (refreshJwt . "refresh-token-456")
                 (handle     . "you.bsky.social")
                 (did        . "did:plc:abc123")))
         (result (ebsky--auth-parse-response data)))
    (should (equal (plist-get result :access-jwt)  "access-token-123"))
    (should (equal (plist-get result :refresh-jwt) "refresh-token-456"))
    (should (equal (plist-get result :handle)      "you.bsky.social"))
    (should (equal (plist-get result :did)         "did:plc:abc123"))))

(ert-deftest ebsky-auth-parse-response-missing-did ()
  "A response missing the DID returns nil."
  (let ((data '((accessJwt  . "access-token-123")
                (refreshJwt . "refresh-token-456")
                (handle     . "you.bsky.social"))))
    (should (null (ebsky--auth-parse-response data)))))

(ert-deftest ebsky-auth-parse-response-missing-jwt ()
  "A response missing accessJwt returns nil."
  (let ((data '((refreshJwt . "refresh-token-456")
                (handle     . "you.bsky.social")
                (did        . "did:plc:abc123"))))
    (should (null (ebsky--auth-parse-response data)))))

(ert-deftest ebsky-auth-parse-response-empty ()
  "An empty response returns nil."
  (should (null (ebsky--auth-parse-response '()))))

;;; ebsky-auth-clear-session

(ert-deftest ebsky-auth-clear-session-sets-nil ()
  "Clearing session sets ebsky--session to nil."
  (setq ebsky--session '(:access-jwt "tok" :did "did:plc:abc"))
  (ebsky-auth-clear-session)
  (should (null ebsky--session)))

;;; ebsky-auth-create-session

(ert-deftest ebsky-auth-create-session-success ()
  "A successful HTTP response populates ebsky--session and returns t."
  ;; cl-letf temporarily replaces `request' with a fake that calls :success
  ;; directly, simulating a 200 response without hitting the network.
  (setq ebsky--session nil)
  (cl-letf (((symbol-function 'request)
             (lambda (_url &rest args)
               (let ((success-fn (plist-get args :success)))
                 (funcall success-fn
                          :data '((accessJwt  . "access-token-123")
                                  (refreshJwt . "refresh-token-456")
                                  (handle     . "you.bsky.social")
                                  (did        . "did:plc:abc123")))))))
    (should (eq t (ebsky-auth-create-session "you.bsky.social" "app-password")))
    (should (equal (plist-get ebsky--session :access-jwt) "access-token-123"))
    (should (equal (plist-get ebsky--session :did)        "did:plc:abc123"))))

(ert-deftest ebsky-auth-create-session-failure ()
  "A failed HTTP response returns nil and leaves ebsky--session nil."
  (setq ebsky--session nil)
  (cl-letf (((symbol-function 'request)
             (lambda (_url &rest args)
               (let ((error-fn (plist-get args :error)))
                 (funcall error-fn :error-thrown '(error "Unauthorized"))))))
    (should (null (ebsky-auth-create-session "you.bsky.social" "wrong-password")))
    (should (null ebsky--session))))

;;; ebsky-auth-test.el ends here
