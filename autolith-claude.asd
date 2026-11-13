(defsystem "autolith-claude"
  :description "Claude subscription providers for Autolith."
  :license "MIT"
  :version "0.1.0"
  :depends-on ((:require "sb-md5"))
  :serial t
  :components ((:module "src"
                :serial t
                :components ((:file "package")
                             (:file "meridian")
                              (:file "claude-code")
                              (:file "token-estimate")
                              (:file "web")))))
