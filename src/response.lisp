(in-package #:oembed)

(defclass embed ()
  ((fields :initarg :fields :reader fields
           :documentation "All that the provider sent, a hash table with the names of the specification."))
  (:documentation "What a provider says about a link. One of PHOTO, VIDEO, LINK and RICH."))

(defclass photo (embed) () (:documentation "A picture: URL, WIDTH and HEIGHT."))
(defclass video (embed) () (:documentation "A player: HTML, WIDTH and HEIGHT."))
(defclass link (embed) () (:documentation "A page there is nothing to show of but its title and the like."))
(defclass rich (embed) () (:documentation "Anything else that comes as HTML, such as a post: HTML, WIDTH and HEIGHT."))

(defun field (embed name)
  "The value NAME has in the provider's answer, as it was sent, or NIL."
  (values (gethash name (fields embed))))

(defun text-field (embed name)
  (let ((value (field embed name)))
    (and (stringp value) (string/= value "") value)))

(defun number-field (embed name)
  "Sizes also come as \"640\" and as \"100%\"."
  (let ((value (field embed name)))
    (cond ((realp value) (round value))
          ((and (stringp value) (string/= value "") (every #'digit-char-p value)) (parse-integer value)))))

(defun web-field (embed name)
  "NIL for javascript: and other links that are not of the web."
  (let ((value (text-field embed name)))
    (when value
      (let ((value (if (and (> (length value) 2) (string= "//" value :end2 2)) (concatenate 'string "https:" value) value)))
        (when (or (eql 0 (search "https://" value :test #'char-equal)) (eql 0 (search "http://" value :test #'char-equal)))
          value)))))

(macrolet ((define-fields (&rest fields)
             `(progn ,@(loop for (function reader documentation) in fields
                             for name = (substitute #\_ #\- (string-downcase function))
                             collect `(defun ,function (embed) ,documentation (,reader embed ,name))))))
  (define-fields
    (title text-field "The title, or NIL.")
    (author-name text-field "Who made it, or NIL.")
    (author-url web-field "The author's page, or NIL.")
    (provider-name text-field "The site's name, or NIL.")
    (provider-url web-field "The site, or NIL.")
    (thumbnail-url web-field "A small picture of it, or NIL.")
    (thumbnail-width number-field "In pixels, or NIL.")
    (thumbnail-height number-field "In pixels, or NIL.")
    (cache-age number-field "How many seconds the provider suggests to keep this answer, or NIL.")
    (url web-field "Where the picture of a PHOTO is.")
    (html text-field "The code that shows a VIDEO or RICH. It is the provider's: put it in a sandboxed iframe unless you trust the provider.")
    (width number-field "In pixels, or NIL when the provider gives none.")
    (height number-field "In pixels, or NIL when the provider gives none.")))

(defmethod print-object ((embed embed) stream)
  (print-unreadable-object (embed stream :type t)
    (format stream "~@[~S~]~@[ ~A~]" (title embed) (provider-name embed))))

(defun make-embed (fields url)
  (flet ((invalid (control &rest arguments)
           (error 'invalid-response :url url :reason (apply #'format nil control arguments))))
    (let* ((type (gethash "type" fields))
           (class (and (stringp type) (cdr (assoc type '(("photo" . photo) ("video" . video) ("link" . link) ("rich" . rich)) :test #'string-equal)))))
      (unless class (invalid "the answer has ~:[no type~;the unknown type ~:*~S~]" type))
      (let ((embed (make-instance class :fields fields)))
        (when (and (eq class 'photo) (null (url embed))) (invalid "a photo without a url"))
        (when (and (member class '(video rich)) (null (html embed))) (invalid "a ~(~A~) without html" class))
        embed))))

(defun parse-json (json &optional url)
  "The EMBED in JSON, a string or octets."
  (let ((parsed (handler-case (com.inuoe.jzon:parse (octets-to-text json))
                  (error () (error 'invalid-response :url url :reason "the answer is not JSON")))))
    (unless (hash-table-p parsed) (error 'invalid-response :url url :reason "the answer is not a JSON object"))
    (maphash (lambda (name value) (when (eq value 'null) (setf (gethash name parsed) nil))) parsed)
    (make-embed parsed url)))

(defun parse-xml (xml &optional url)
  "The EMBED in XML, a string or octets."
  (let* ((plump:*tag-dispatchers* plump:*xml-tags*)
         (root (first (plump:get-elements-by-tag-name (plump:parse (octets-to-text xml)) "oembed")))
         (fields (make-hash-table :test 'equal)))
    (unless root (error 'invalid-response :url url :reason "the answer is not oEmbed XML"))
    (loop for child across (plump:child-elements root)
          do (setf (gethash (plump:tag-name child) fields) (string-trim '(#\Space #\Tab #\Newline #\Return) (plump:text child))))
    (make-embed fields url)))
