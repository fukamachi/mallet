(defpackage #:fixture/client/consumer
  (:use #:cl)
  (:import-from #:fixture/part/reader
                #:read-item)
  (:documentation "Read items through the entry of fixture/part."))
(in-package #:fixture/client/consumer)

(defun consume (stream)
  (list (read-item stream)
        (fixture/part:read-all stream)
        (fixture/part/writer:write-item stream)))
