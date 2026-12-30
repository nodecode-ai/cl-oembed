(in-package #:oembed)

;;; A provider is (ENDPOINT PATTERN...), a pattern a string such as "https://*.flickr.com/photos/*".

(defun read-providers (json)
  "The providers in JSON, which looks like https://oembed.com/providers.json."
  (loop for provider across (com.inuoe.jzon:parse json)
        nconc (loop for endpoint across (gethash "endpoints" provider)
                    for schemes = (gethash "schemes" endpoint)
                    when (plusp (length schemes))
                      collect (cons (gethash "url" endpoint) (coerce schemes 'list)))))

(defun wildcard-match-p (pattern text &key (test #'char=) (wild (constantly t)))
  "Whether TEXT fits PATTERN, in which * stands for any number of characters that are WILD."
  (let ((p 0) (i 0) (star nil) (resume 0))
    (loop while (< i (length text))
          do (cond ((and (< p (length pattern)) (char/= (char pattern p) #\*) (funcall test (char pattern p) (char text i)))
                    (incf p) (incf i))
                   ((and (< p (length pattern)) (char= (char pattern p) #\*))
                    (setf star p resume i) (incf p))
                   ((and star (funcall wild (char text resume)))
                    (incf resume) (setf p (1+ star) i resume))
                   (t (return-from wildcard-match-p nil))))
    (loop while (and (< p (length pattern)) (char= (char pattern p) #\*)) do (incf p))
    (= p (length pattern))))

(defun split-url (url)
  "The host of URL and the rest after it, or NIL when it is not a web address."
  (let ((start (cond ((eql 0 (search "https://" url :test #'char-equal)) 8)
                     ((eql 0 (search "http://" url :test #'char-equal)) 7))))
    (when start
      (let ((end (or (position-if (lambda (c) (find c "/?#")) url :start start) (length url))))
        (values (subseq url start end) (subseq url end))))))

(defun pattern-match-p (pattern url)
  (multiple-value-bind (pattern-host pattern-rest) (split-url pattern)
    (if (null pattern-host)
        ;; such as spotify:*
        (wildcard-match-p pattern url)
        (multiple-value-bind (host rest) (split-url url)
          (and host
               ;; a * in the host must not reach into the path: https://evil.test/.flickr.com/ is not Flickr
               (wildcard-match-p pattern-host host :test #'char-equal :wild (lambda (c) (or (alphanumericp c) (find c "-."))))
               (flet ((fits (rest) (wildcard-match-p (if (string= pattern-rest "") "/" pattern-rest) (if (string= rest "") "/" rest))))
                 (or (fits rest) (fits (subseq rest 0 (position #\# rest))))))))))
