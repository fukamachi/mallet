(defpackage #:portability/shadowing
  (:use #:cl)
  (:shadow #:if)
  (:export #:if #:run))
