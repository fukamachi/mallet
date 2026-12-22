;; Test file for unused-local-nicknames rule

;; Case 1: One unused nickname among multiple
(defpackage #:test1/config
  (:use #:cl)
  (:local-nicknames
   (#:alex1 #:alexandria)  ; Unused
   (#:glob #:trivial-glob))
  (:export #:load-config))
(in-package #:test1/config)

(defun load-config ()
  "Load configuration."
  (glob:glob "*.conf"))

;; Case 2: Multiple unused nicknames
(defpackage #:test2/config
  (:use #:cl)
  (:local-nicknames
   (#:alex2 #:alexandria)  ; Unused
   (#:glob #:trivial-glob)
   (#:spare #:some-package))  ; Unused
  (:export #:load-config))
(in-package #:test2/config)

(defun load-config ()
  "Load configuration."
  (glob:glob "*.conf"))
