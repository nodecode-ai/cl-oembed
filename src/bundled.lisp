(in-package #:oembed)

(defparameter *providers*
  (macrolet ((bundled ()
               `',(read-providers (uiop:read-file-string (asdf:system-relative-pathname "cl-oembed" "src/providers.json") :external-format :utf-8))))
    (bundled))
  "The providers of https://oembed.com as of this version. UPDATE-PROVIDERS gets the current ones.")
