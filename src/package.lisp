(defpackage #:autolith-claude
  (:use #:cl)
  (:local-nicknames (#:al   #:autolith)
                    (#:llm  #:cl-llm-provider-api)
                    (#:rfc  #:cl-rfc8628)
                    (#:json #:argo))
  (:export #:*meridian-base-url*
           #:meridian-provider
           #:meridian-health
           #:meridian-models
           #:*web-backend-env-files*))
