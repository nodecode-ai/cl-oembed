(in-package #:oembed)

(define-condition oembed-error (error)
  ((url :initarg :url :initform nil :reader error-url)
   (reason :initarg :reason :initform nil :reader error-reason))
  (:documentation "Everything this library signals.")
  (:report (lambda (e stream)
             (format stream "~@[~A: ~]~A" (error-url e) (or (error-reason e) (type-of e))))))

(define-condition no-endpoint (oembed-error) ()
  (:default-initargs :reason "this page offers no oEmbed")
  (:documentation "The link is not of a known provider and its page names no endpoint."))

(define-condition refused-address (oembed-error) ()
  (:documentation "The address is not on the public web, see *ALLOW-PRIVATE-ADDRESSES*."))

(define-condition request-failed (oembed-error)
  ((status :initarg :status :initform nil :reader request-status))
  (:documentation "The provider did not answer, or not with 200. 404 means it does not know the link, 401 that it is private."))

(define-condition invalid-response (oembed-error) ()
  (:documentation "The answer is not oEmbed."))
