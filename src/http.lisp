(in-package #:oembed)

(defvar *allow-private-addresses* nil
  "Links often come from users. Unless this is true, links into your own network are refused, also after a redirect.")

(defvar *timeout* 15
  "Seconds one request may take, redirects included.")

(defvar *max-octets* (* 2 1024 1024)
  "How much of an answer is read. The rest is dropped.")

(defvar *http-get* 'http-get
  "How pages and endpoints are read: a function of a URL that returns the body as octets, the status, and the headers as a
hash table with lowercase names. Bind it to use a cache, a proxy or another HTTP client. It then checks addresses itself.")

(defun private-ipv4-p (a b c)
  (or (member a '(0 10 127))
      (>= a 224)
      (and (= a 100) (<= 64 b 127))
      (and (= a 169) (= b 254))
      (and (= a 172) (<= 16 b 31))
      (and (= a 192) (= b 168))
      (and (= a 192) (= b 0) (member c '(0 2)))
      (and (= a 198) (member b '(18 19)))
      (and (= a 198) (= b 51) (= c 100))
      (and (= a 203) (= b 0) (= c 113))))

(defun private-address-p (address)
  "True for addresses that are not on the public internet. ADDRESS is a vector of 4 or 16 octets."
  (flet ((word (i) (+ (ash (aref address (* 2 i)) 8) (aref address (1+ (* 2 i)))))
         (ipv4-at (i) (private-ipv4-p (aref address i) (aref address (+ i 1)) (aref address (+ i 2)))))
    (ecase (length address)
      (4 (ipv4-at 0))
      (16 (cond ((and (loop for i below 5 always (zerop (word i))) (member (word 5) '(0 #xffff)))
                 ;; ::, ::1 and IPv4 written as IPv6
                 (or (and (zerop (word 5)) (zerop (word 6))) (ipv4-at 12)))
                ((and (= (word 0) #x64) (= (word 1) #xff9b)) (or (= (word 2) 1) (ipv4-at 12)))
                ((= (word 0) #x2002) (ipv4-at 2))
                ;; global addresses all start with 001
                (t (or (/= (ash (word 0) -13) 1)
                       (and (= (word 0) #x2001) (member (word 1) '(0 #xdb8))))))))))

(defun check-address (url)
  "Signals REFUSED-ADDRESS unless URL is a web address that is reachable for everybody."
  (flet ((refuse (reason) (error 'refused-address :url url :reason reason)))
    (let* ((uri (handler-case (quri:uri url) (error () (refuse "not a URL"))))
           (host (quri:uri-host uri)))
      (unless (member (quri:uri-scheme uri) '("http" "https") :test #'equalp) (refuse "only http and https links can be read"))
      (when (or (null host) (string= host "")) (refuse "the URL names no host"))
      (unless *allow-private-addresses*
        ;; the system's own lookup, which also knows that 2130706433 is 127.0.0.1
        (let ((addresses (handler-case (usocket:get-hosts-by-name (string-trim "[]" host))
                           (error () (error 'request-failed :url url :reason (format nil "~A was not found" host))))))
          (when (or (null addresses) (some #'private-address-p addresses))
            (refuse (format nil "~A is not on the public web" host))))))))

(defun read-octets (stream deadline)
  (let ((octets (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer t))
        (chunk (make-array 16384 :element-type '(unsigned-byte 8))))
    (loop for start = (fill-pointer octets)
          for wanted = (min (- *max-octets* start) (length chunk))
          for end = (read-sequence chunk stream :end wanted)
          do (when (> (get-internal-real-time) deadline) (error "it took more than ~A seconds" *timeout*))
             (when (> (+ start end) (array-dimension octets 0))
               (setf octets (adjust-array octets (* 2 (+ start end)))))
             (setf (fill-pointer octets) (+ start end))
             (replace octets chunk :start1 start :end2 end)
          ;; Fewer than wanted means the end. Asking again would read past it, where a server that has hung up is an error.
          until (or (< end wanted) (= (+ start end) *max-octets*)))
    (coerce octets '(simple-array (unsigned-byte 8) (*)))))

(defun http-get (url)
  "Reads URL and follows up to five redirects, each only to a public address."
  (let ((deadline (+ (get-internal-real-time) (* *timeout* internal-time-units-per-second)))
        (at url))
    (loop repeat 6 do
      (check-address at)
      (handler-case
          (multiple-value-bind (stream status headers)
              (handler-bind ((dex:http-request-failed #'dex:ignore-and-continue))
                (dex:get at :want-stream t :force-binary t :max-redirects 0 :keep-alive nil
                            :connect-timeout (min 5 *timeout*) :read-timeout *timeout*
                            :headers '(("Accept" . "application/json, text/xml, text/html, */*;q=0.5")
                                       ("User-Agent" . "cl-oembed/1.0 (+https://nodecode.ai/docs/cl-oembed)"))))
            (unwind-protect
                 (let ((location (and (<= 300 status 399) (gethash "location" headers))))
                   (unless location (return-from http-get (values (read-octets stream deadline) status headers)))
                   (setf at (quri:render-uri (quri:merge-uris (quri:uri location) (quri:uri at)))))
              (close stream)))
        (oembed-error (e) (error e))
        (error (e) (error 'request-failed :url at :reason (format nil "no answer: ~A" e)))))
    (error 'request-failed :url url :reason "too many redirects")))

(defun get-url (url)
  "The body and headers behind URL, or REQUEST-FAILED."
  (multiple-value-bind (body status headers) (funcall *http-get* url)
    (unless (= status 200)
      (error 'request-failed :url url :status status
                             :reason (case status
                                       (404 "the provider doesn't know this link (404)")
                                       (401 "this is private (401)")
                                       (501 "the provider doesn't speak this format (501)")
                                       (t (format nil "the answer was ~D" status)))))
    (values body headers)))

(defun octets-to-text (octets)
  "OCTETS as text, without the byte order mark some sites begin with."
  (string-left-trim (list (code-char #xfeff))
                    (if (stringp octets) octets (babel:octets-to-string (coerce octets '(vector (unsigned-byte 8))) :encoding :utf-8 :errorp nil))))
