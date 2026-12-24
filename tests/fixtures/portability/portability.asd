(defsystem "portability"
  :depends-on (:alexandria)
  :components ((:file "src/package")
               (:file "src/uses-package" :depends-on ("src/package"))))
