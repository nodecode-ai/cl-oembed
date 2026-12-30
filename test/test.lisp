(defpackage #:oembed/test
  (:use #:cl #:fiveam)
  (:export #:run-tests))
(in-package #:oembed/test)

(def-suite oembed)
(in-suite oembed)

(defun run-tests ()
  (run! 'oembed))

;;; A web made of an alist: URL -> body, or (status body &rest headers)

(defvar *asked* nil "The URLs that were read, newest first.")

(defun web (pages)
  (lambda (url)
    (push url *asked*)
    (let ((page (cdr (assoc url pages :test #'string=)))
          (headers (make-hash-table :test 'equal)))
      (destructuring-bind (status body &rest more) (cond ((null page) '(404 "")) ((stringp page) (list 200 page)) (t page))
        (loop for (name value) on more by #'cddr do (setf (gethash name headers) value))
        (values (babel:string-to-octets body :encoding :utf-8) status headers)))))

(defmacro with-web (pages &body body)
  `(let ((*asked* nil) (oembed:*http-get* (web (list ,@(loop for (url page) in pages collect `(cons ,url ,page))))))
     ,@body))

(defun has (string part) (and (search part string) t))

;;; Answers

(defparameter *video*
  "{\"version\":\"1.0\",\"type\":\"video\",\"title\":\"Caf\\u00e9 \\ud83c\\udfac\",\"author_name\":\"Ann\",\"author_url\":\"https://v.test/ann\",
    \"provider_name\":\"V\",\"provider_url\":\"javascript:alert(1)\",\"html\":\"<iframe src=\\\"https://v.test/1\\\"></iframe>\",\"width\":640,\"height\":\"360\",
    \"thumbnail_url\":\"//v.test/1.jpg\",\"thumbnail_width\":null,\"cache_age\":\"3600\",\"duration\":12.5}")

(test json
  (let ((e (oembed:parse-json *video*)))
    (is (typep e 'oembed:video))
    (is (string= (format nil "Café ~C" (code-char #x1f3ac)) (oembed:title e)))
    (is (string= "Ann" (oembed:author-name e)))
    (is (string= "https://v.test/ann" (oembed:author-url e)))
    (is (null (oembed:provider-url e)) "a javascript: link is not a web address")
    (is (string= "javascript:alert(1)" (oembed:field e "provider_url")) "the raw value stays there")
    (is (eql 640 (oembed:width e)))
    (is (eql 360 (oembed:height e)) "sizes also come as strings")
    (is (null (oembed:thumbnail-width e)))
    (is (string= "https://v.test/1.jpg" (oembed:thumbnail-url e)))
    (is (eql 3600 (oembed:cache-age e)))
    (is (= 12.5 (oembed:field e "duration")))
    (is (null (oembed:field e "nothing")))
    (is (has (princ-to-string e) "Café"))))

(test byte-order-mark
  (let ((mark (coerce #(#xef #xbb #xbf) '(vector (unsigned-byte 8)))))
    (flet ((marked (text) (concatenate '(vector (unsigned-byte 8)) mark (babel:string-to-octets text :encoding :utf-8))))
      (is (string= "é" (oembed:title (oembed:parse-json (marked "{\"type\":\"link\",\"title\":\"é\"}")))))
      (is (string= "é" (oembed:title (oembed:parse-xml (marked "<oembed><type>link</type><title>é</title></oembed>"))))))))

(test kinds
  (is (typep (oembed:parse-json "{\"type\":\"photo\",\"url\":\"http://p.test/a.jpg\",\"width\":1,\"height\":2}") 'oembed:photo))
  (is (typep (oembed:parse-json "{\"type\":\"link\"}") 'oembed:link))
  (is (typep (oembed:parse-json "{\"type\":\"rich\",\"html\":\"<b>x</b>\",\"width\":\"100%\"}") 'oembed:rich))
  (is (null (oembed:width (oembed:parse-json "{\"type\":\"rich\",\"html\":\"<b>x</b>\",\"width\":\"100%\"}")))))

(test not-oembed
  (dolist (json '("" "<html>" "[]" "null" "3" "{}" "{\"type\":\"movie\"}" "{\"type\":3}" "{\"type\":\"photo\"}"
                  "{\"type\":\"photo\",\"url\":\"data:text/html,x\"}" "{\"type\":\"video\"}" "{\"type\":\"rich\",\"html\":null}" "{\"type\":\"link\""))
    (signals oembed:invalid-response (oembed:parse-json json))))

(test xml
  (let ((e (oembed:parse-xml "<?xml version=\"1.0\" encoding=\"utf-8\" standalone=\"yes\"?>
<oembed><version>1.0</version><type>photo</type><title>Bird &amp; tree</title><url>http://p.test/a.jpg?x=1&amp;y=2</url><width>240</width><height>160</height></oembed>")))
    (is (typep e 'oembed:photo))
    (is (string= "Bird & tree" (oembed:title e)))
    (is (string= "http://p.test/a.jpg?x=1&y=2" (oembed:url e)))
    (is (eql 240 (oembed:width e))))
  (is (string= "<b>x</b>" (oembed:html (oembed:parse-xml "<oembed><type>rich</type><html><![CDATA[<b>x</b>]]></html></oembed>"))))
  (is (string= "<b>x</b>" (oembed:html (oembed:parse-xml "<oembed><type>rich</type><html>&lt;b&gt;x&lt;/b&gt;</html></oembed>"))))
  (signals oembed:invalid-response (oembed:parse-xml "<rss></rss>"))
  (signals oembed:invalid-response (oembed:parse-xml "")))

;;; Providers

(test known-providers
  (loop for (url part) in '(("https://www.youtube.com/watch?v=dQw4w9WgXcQ" "youtube.com/oembed")
                            ("http://www.youtube.com/watch?v=dQw4w9WgXcQ" "youtube.com/oembed")
                            ("https://youtu.be/dQw4w9WgXcQ" "youtube.com/oembed")
                            ("https://vimeo.com/76979871" "vimeo.com/api/oembed.json")
                            ("https://www.flickr.com/photos/bees/2341623661/" "flickr.com/services/oembed")
                            ("https://soundcloud.com/forss/flickermood" "soundcloud.com/oembed")
                            ("https://open.spotify.com/track/298gs9ATwr2rD9tGYJKlQR" "spotify.com/oembed")
                            ("https://www.tiktok.com/@scout2015/video/6718335390845095173" "tiktok.com/oembed"))
        do (is (has (or (oembed:endpoint url) "") part) "~A gave ~A" url (oembed:endpoint url)))
  (is (null (oembed:endpoint "https://example.com/")))
  (is (null (oembed:endpoint "")))
  (is (null (search "{format}" (oembed:endpoint "https://vimeo.com/76979871")))))

(test look-alikes
  (dolist (url '("https://evil.test/.youtube.com/watch?v=1" "https://evil.test/?https://www.youtube.com/watch?v=1" "https://www.youtube.com.evil.test/watch?v=1"
                 "https://evil.test#.flickr.com/photos/1/2" "https://evil.test\\.flickr.com/photos/1/2" "https://a@evil.test/www.youtube.com/watch?v=1"
                 "ftp://www.youtube.com/watch?v=1" "javascript:https://www.youtube.com/watch?v=1"))
    (is (null (oembed:endpoint url)) "~A gave ~A" url (oembed:endpoint url))))

(test patterns
  (flet ((fits (pattern url) (oembed::pattern-match-p pattern url)))
    (is (fits "https://*.a.test/x/*" "https://b.c.a.test/x/1/2"))
    (is (not (fits "https://*.a.test/x/*" "https://a.test/x/1")))
    (is (not (fits "https://*.a.test/x/*" "https://b.a.test/y/1")))
    (is (fits "https://a.test/*/show/*" "https://a.test/show/show/show/"))
    (is (fits "https://a.test/*" "https://A.TEST/x"))
    (is (not (fits "https://a.test/X" "https://a.test/x")))
    (is (fits "https://a.test/" "https://a.test"))
    (is (fits "https://a.test/x" "https://a.test/x#part"))
    (is (fits "spotify:*" "spotify:track:1"))
    ;; no blow-up
    (is (not (fits (format nil "https://a.test/~{~A~}b" (loop repeat 40 collect "*a")) (format nil "https://a.test/~A" (make-string 3000 :initial-element #\a)))))))

;;; Asking

(test fetch-from-a-known-provider
  (with-web (("https://vimeo.com/api/oembed.json?url=https%3A%2F%2Fvimeo.com%2F1%3Fa%3Db%26c&maxwidth=640&format=json" *video*))
    (is (typep (oembed:fetch "https://vimeo.com/1?a=b&c" :max-width 640) 'oembed:video))
    (is (= 1 (length *asked*)) "the page itself is not read")))

(test fetch-by-discovery
  (with-web (("https://blog.test/post" "<!DOCTYPE html><head><LINK REL='alternate' TYPE='text/xml+oembed' HREF='https://blog.test/x.xml?url=1'>
<link rel=alternate type=application/json+oembed href=\"/oembed?url=https%3A%2F%2Fblog.test%2Fpost&amp;v=2\" title=\"A &quot;b&quot;\"><link rel=stylesheet href=a.css></head>")
             ("https://blog.test/oembed?url=https%3A%2F%2Fblog.test%2Fpost&v=2" *video*)
             ("https://blog.test/oembed?url=https%3A%2F%2Fblog.test%2Fpost&v=2&maxwidth=300" *video*))
    (is (equal '((:json . "https://blog.test/oembed?url=https%3A%2F%2Fblog.test%2Fpost&v=2") (:xml . "https://blog.test/x.xml?url=1"))
               (oembed:discover "https://blog.test/post")))
    (is (typep (oembed:fetch "https://blog.test/post") 'oembed:video))
    (is (typep (oembed:fetch "https://blog.test/post" :max-width 300) 'oembed:video))
    (setf *asked* nil)
    (signals oembed:no-endpoint (oembed:fetch "https://blog.test/post" :discover nil))
    (is (null *asked*) "without discovery nothing is read")))

(test discovery-in-the-headers
  (with-web (("https://h.test/1" (list 200 "" "link" "<https://h.test/style.css>; rel=preload, <https://h.test/o?url=1&format=json>; rel=\"alternate\"; type=\"application/json+oembed\"; title=\"One, two\""))
             ("https://h.test/o?url=1&format=json" *video*))
    (is (equal '((:json . "https://h.test/o?url=1&format=json")) (oembed:discover "https://h.test/1")))
    (is (typep (oembed:fetch "https://h.test/1") 'oembed:video))))

(test only-xml
  (with-web (("https://x.test/1" "<link type='text/xml+oembed' href='https://x.test/o'>") ("https://x.test/o" "<oembed><type>link</type><title>T</title></oembed>"))
    (is (string= "T" (oembed:title (oembed:fetch "https://x.test/1"))))))

(test errors
  (with-web (("https://plain.test/" "<html></html>") ("https://gone.test/" "<link type='application/json+oembed' href='/o'>") ("https://private.test/" "<link type='application/json+oembed' href='/o'>") ("https://private.test/o" (list 401 "")))
    (signals oembed:no-endpoint (oembed:fetch "https://plain.test/"))
    (is (eql 404 (handler-case (oembed:fetch "https://gone.test/") (oembed:request-failed (e) (oembed:request-status e)))))
    (is (eql 401 (handler-case (oembed:fetch "https://private.test/") (oembed:request-failed (e) (oembed:request-status e)))))
    (is (has (handler-case (oembed:fetch "https://plain.test/") (oembed:oembed-error (e) (princ-to-string e))) "https://plain.test/"))))

(test update-providers
  (let ((oembed::*providers* oembed::*providers*))
    (with-web (("https://oembed.com/providers.json" "[{\"provider_name\":\"N\",\"endpoints\":[{\"url\":\"https://n.test/o.{format}\",\"schemes\":[\"https://n.test/*\"]},{\"url\":\"https://n.test/none\"}]}]"))
      (is (eql 1 (oembed:update-providers)))
      (is (string= "https://n.test/o.json" (oembed:endpoint "https://n.test/1"))))
    (with-web (("https://oembed.com/providers.json" "oops"))
      (signals oembed:oembed-error (oembed:update-providers))
      (is (string= "https://n.test/o.json" (oembed:endpoint "https://n.test/1")) "a broken list changes nothing"))))

;;; Addresses. A server on this machine counts who gets through.

(defun call-with-server (function answer)
  (let* ((socket (usocket:socket-listen "127.0.0.1" 0 :reuse-address t)) (port (usocket:get-local-port socket)) (count 0) (stop nil)
         (thread (bt:make-thread
                  (lambda ()
                    (loop until stop
                          do (handler-case
                                 (when (usocket:wait-for-input socket :timeout 0.1 :ready-only t)
                                   (let ((c (usocket:socket-accept socket)))
                                     (unwind-protect
                                          (let ((s (usocket:socket-stream c)))
                                            (incf count)
                                            (loop for line = (read-line s nil "") until (< (length line) 2))
                                            (funcall answer s)
                                            (finish-output s))
                                       (ignore-errors (usocket:socket-close c)))))
                               (error () nil)))))))
    (unwind-protect (funcall function port (lambda () count))
      (setf stop t)
      (bt:join-thread thread)
      (usocket:socket-close socket))))

(defun answer (stream status body &rest headers)
  (format stream "HTTP/1.1 ~A~C~CContent-Length: ~D~C~C~:{~A: ~A~C~C~}Connection: close~C~C~C~C~A"
          status #\Return #\Newline (length body) #\Return #\Newline
          (loop for (name value) on headers by #'cddr collect (list name value #\Return #\Newline)) #\Return #\Newline #\Return #\Newline body))

(test private-addresses-are-refused
  (call-with-server
   (lambda (port count)
     (dolist (host '("127.0.0.1" "localhost" "127.1" "2130706433" "0x7f000001" "0177.0.0.1" "0" "[::1]" "[::ffff:127.0.0.1]" "[::ffff:7f00:1]"))
       (signals oembed:oembed-error (oembed:fetch (format nil "http://~A:~D/" host port))))
     (is (zerop (funcall count)) "no request may arrive")
     (let ((oembed:*allow-private-addresses* t))
       (is (string= "In here" (oembed:title (oembed:fetch (format nil "http://127.0.0.1:~D/" port)))))
       (is (= 2 (funcall count)))))
   (let ((n 0))
     (lambda (s)
       (if (= 1 (incf n))
           (answer s "200 OK" "<link type='application/json+oembed' href='/o'>")
           (answer s "200 OK" "{\"type\":\"link\",\"title\":\"In here\"}"))))))

(test addresses
  (flet ((private (&rest octets) (oembed::private-address-p (coerce octets 'vector))))
    (dolist (a '((10 1 2 3) (127 0 0 1) (172 16 0 1) (172 31 255 255) (192 168 1 1) (169 254 169 254) (100 64 0 1) (0 0 0 0) (224 0 0 1) (255 255 255 255) (198 18 0 1) (192 0 2 1)
                 (0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0) (0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 1) (0 0 0 0 0 0 0 0 0 0 255 255 10 0 0 1) (0 0 0 0 0 0 0 0 0 0 0 0 127 0 0 1)
                 (254 128 0 0 0 0 0 0 0 0 0 0 0 0 0 1) (253 0 0 0 0 0 0 0 0 0 0 0 0 0 0 1) (255 2 0 0 0 0 0 0 0 0 0 0 0 0 0 1) (0 100 255 155 0 0 0 0 0 0 0 0 10 0 0 1)
                 (32 2 127 0 0 1 0 0 0 0 0 0 0 0 0 1) (32 1 13 184 0 0 0 0 0 0 0 0 0 0 0 1)))
      (is (apply #'private a) "~A" a))
    (dolist (a '((8 8 8 8) (172 15 0 1) (172 32 0 1) (100 63 0 1) (100 128 0 1) (192 167 1 1) (169 253 1 1) (223 255 255 255)
                 (32 1 72 96 72 96 0 0 0 0 0 0 0 0 136 136) (38 6 71 0 0 16 0 0 0 0 0 0 104 20 23 154) (0 0 0 0 0 0 0 0 0 0 255 255 8 8 8 8)))
      (is (not (apply #'private a)) "~A" a))))

(test only-the-web
  (dolist (url '("file:///etc/passwd" "ftp://example.com/" "gopher://example.com/" "example.com" "" "http://" "/etc/passwd" "javascript:alert(1)"))
    (signals oembed:oembed-error (oembed:fetch url))))

(test redirects-limits-and-time
  (let ((oembed:*allow-private-addresses* t))
    ;; follows, then reads
    (let ((n 0))
      (call-with-server
       (lambda (port count)
         (is (string= "End" (oembed:title (oembed:parse-json (oembed::get-url (format nil "http://127.0.0.1:~D/a" port))))))
         (is (= 3 (funcall count))))
       (lambda (s) (if (< (incf n) 3) (answer s "302 Found" "" "Location" "/b") (answer s "200 OK" "{\"type\":\"link\",\"title\":\"End\"}")))))
    ;; does not go in circles
    (call-with-server
     (lambda (port count)
       (signals oembed:request-failed (oembed::get-url (format nil "http://127.0.0.1:~D/a" port)))
       (is (<= (funcall count) 6)))
     (lambda (s) (answer s "302 Found" "" "Location" "/a")))
    ;; reads chunks, and not past the last one
    (call-with-server
     (lambda (port count) (declare (ignore count)) (is (= 20005 (length (oembed::get-url (format nil "http://127.0.0.1:~D/" port))))))
     (lambda (s)
       (format s "HTTP/1.1 200 OK~C~CTransfer-Encoding: chunked~C~C~C~C" #\Return #\Newline #\Return #\Newline #\Return #\Newline)
       (dolist (n '(20000 5)) (format s "~X~C~C~A~C~C" n #\Return #\Newline (make-string n :initial-element #\a) #\Return #\Newline))
       (format s "0~C~C~C~C" #\Return #\Newline #\Return #\Newline)))
    ;; stops reading
    (let ((oembed:*max-octets* 1000))
      (call-with-server (lambda (port count) (declare (ignore count)) (is (= 1000 (length (oembed::get-url (format nil "http://127.0.0.1:~D/" port))))))
                        (lambda (s) (answer s "200 OK" (make-string 50000 :initial-element #\a)))))
    ;; stops waiting, also when something keeps dripping in
    (let ((oembed:*timeout* 1) (start (get-internal-real-time)))
      (call-with-server (lambda (port count) (declare (ignore count)) (signals oembed:request-failed (oembed::get-url (format nil "http://127.0.0.1:~D/" port))))
                        (lambda (s)
                          (format s "HTTP/1.1 200 OK~C~CContent-Length: 400000~C~C~C~C" #\Return #\Newline #\Return #\Newline #\Return #\Newline)
                          (loop repeat 40 do (dotimes (i 2000) (write-char #\a s)) (finish-output s) (sleep 0.1))))
      (is (< (- (get-internal-real-time) start) (* 6 internal-time-units-per-second)))))
  ;; a public page may not send us inside: the check runs for every hop
  (let ((hops nil))
    (handler-case (progn (oembed::check-address "http://169.254.169.254/latest/meta-data") (push :through hops)) (oembed:refused-address () (push :refused hops)))
    (is (equal '(:refused) hops))))
