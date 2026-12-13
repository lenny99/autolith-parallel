(asdf:defsystem "parallel"
  :defsystem-depends-on ("autolith-asdf")
  :class autolith-asdf:system
  :version "0.1.0"
  :depends-on ("bordeaux-threads"
               "dexador"
               "uiop"
               "yason")
  :capabilities ("skill" "tool")
  :activate "parallel-lode:activate"
  :components ((:file "source")))
