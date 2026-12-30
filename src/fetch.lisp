(in-package #:oembed)

(defun update-providers ()
  "Reads the current list of providers from oembed.com, for as long as this image runs. Returns how many endpoints it has."
  (let ((providers (handler-case (read-providers (octets-to-text (get-url "https://oembed.com/providers.json")))
                     (oembed-error (e) (error e))
                     (error () (error 'invalid-response :url "https://oembed.com/providers.json" :reason "not a list of providers")))))
    (length (setf *providers* providers))))

(defun with-query (endpoint &rest parameters)
  "ENDPOINT with the PARAMETERS that have a value, a plist of names and values, added to its query."
  (with-output-to-string (out)
    (write-string endpoint out)
    (loop with separator = (cond ((null (position #\? endpoint)) #\?)
                                 ((find (char endpoint (1- (length endpoint))) "?&") nil)
                                 (t #\&))
          for (name value) on parameters by #'cddr
          when value do (format out "~@[~C~]~A=~A" separator name (quri:url-encode (princ-to-string value)))
                        (setf separator #\&))))

(defun replace-all (old new text)
  (loop with start = 0
        for found = (search old text :start2 start)
        collect (subseq text start found) into parts
        while found do (setf start (+ found (length old)))
        finally (return (format nil (concatenate 'string "~{~A~^" (substitute #\- #\~ new) "~}") parts))))

(defun endpoint (url)
  "Where to ask about URL if it is a link of a known provider, or NIL. Reads nothing from the web."
  (loop for (endpoint . patterns) in *providers*
        when (some (lambda (pattern) (pattern-match-p pattern url)) patterns)
          return (replace-all "{format}" "json" endpoint)))

(defun oembed-type (text)
  (cond ((search "json+oembed" text :test #'char-equal) :json)
        ((search "xml+oembed" text :test #'char-equal) :xml)))

(defun link-header-endpoints (header)
  "The oEmbed addresses in a Link header, as (TYPE . HREF)."
  (loop for open = (position #\< header) then (position #\< header :start close)
        for close = (and open (position #\> header :start open))
        while close
        collect (cons (oembed-type (subseq header close (position #\< header :start close)))
                      (subseq header (1+ open) close))))

(defun discover (url)
  "Reads the page at URL and returns the oEmbed addresses it names, as (:JSON . ADDRESS) and (:XML . ADDRESS), JSON first."
  (multiple-value-bind (body headers) (get-url url)
    (let* ((page (let ((plump:*tag-dispatchers* plump:*html-tags*)) (plump:parse (octets-to-text body))))
           (found (append
                   (let ((header (gethash "link" headers)))
                     (loop for h in (if (listp header) header (list header)) append (link-header-endpoints h)))
                   (loop for element in (plump:get-elements-by-tag-name page "link")
                         for href = (plump:attribute element "href")
                         when href collect (cons (oembed-type (or (plump:attribute element "type") "")) href))))
           (endpoints (loop for (type . href) in found
                            when type collect (cons type (quri:render-uri (quri:merge-uris (quri:uri (string-trim " " href)) (quri:uri url)))))))
      (stable-sort (remove-duplicates endpoints :test #'equal :from-end t) (lambda (a b) (and (eq a :json) (eq b :xml))) :key #'car))))

(defun fetch (url &key max-width max-height (discover t))
  "What the site of URL says about it, an EMBED. MAX-WIDTH and MAX-HEIGHT limit the size of what is embedded, in pixels.

Known providers are asked at once. For other links the page itself is read, to see whether it names an endpoint. With
DISCOVER false such links signal NO-ENDPOINT, and only known providers are ever contacted."
  (let ((endpoint (endpoint url)))
    (flet ((ask (address format)
             (let ((body (get-url address)))
               (ecase format (:json (parse-json body url)) (:xml (parse-xml body url))))))
      (if endpoint
          (ask (with-query endpoint "url" url "maxwidth" max-width "maxheight" max-height "format" "json") :json)
          (let ((found (first (and discover (discover url)))))
            (unless found (error 'no-endpoint :url url))
            (ask (with-query (cdr found) "maxwidth" max-width "maxheight" max-height) (car found)))))))
