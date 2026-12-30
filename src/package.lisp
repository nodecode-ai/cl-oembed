(defpackage #:oembed
  (:use #:cl)
  (:documentation "Turns a link into what its site says about it: https://oembed.com")
  (:export
   ;; asking
   #:fetch #:endpoint #:discover #:update-providers
   ;; answers
   #:embed #:photo #:video #:link #:rich
   #:title #:author-name #:author-url #:provider-name #:provider-url
   #:thumbnail-url #:thumbnail-width #:thumbnail-height #:cache-age
   #:url #:html #:width #:height #:field #:fields
   #:parse-json #:parse-xml
   ;; errors
   #:oembed-error #:error-url
   #:no-endpoint #:refused-address #:request-failed #:request-status #:invalid-response
   ;; settings
   #:*http-get* #:*allow-private-addresses* #:*timeout* #:*max-octets*))
