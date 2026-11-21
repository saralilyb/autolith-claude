(in-package #:autolith-claude)

;;;; Claude subscription models through a local Meridian proxy.
;;;;
;;;; Meridian speaks the Anthropic Messages API and forwards requests to the
;;;; Claude Agent SDK under the logged-in subscription. The provider below
;;;; reuses Autolith's Anthropic client for request projection and stream
;;;; parsing and changes only the transport: the endpoint, the headers that
;;;; select Meridian's passthrough adapter and session, and the credentials.

(defparameter *meridian-base-url*
  (or (uiop:getenv "AUTOLITH_MERIDIAN_URL") "http://127.0.0.1:3456")
  "Base URL of the Meridian proxy, without a trailing slash.")

(defparameter *meridian-adapter* "passthrough"
  "Meridian adapter selected per request. Passthrough returns tool_use blocks
to Autolith instead of running tools inside the Agent SDK.")

(defun meridian-url (path)
  "Return the Meridian URL for PATH."
  (concatenate 'string (string-right-trim "/" *meridian-base-url*) path))

(defparameter *meridian-unauthenticated-key* "x-meridian-auth-disabled-7f3c9a1e"
  "Placeholder sent when MERIDIAN_API_KEY is unset. Autolith redacts the active
credential from tool traffic, so it must never occur in ordinary text.")

(defun meridian-api-key ()
  "Return MERIDIAN_API_KEY, or the placeholder when proxy authentication is off."
  (let ((key (uiop:getenv "MERIDIAN_API_KEY")))
    (if (and key (plusp (length key))) key *meridian-unauthenticated-key*)))


;;;; -- Credentials --

(defclass meridian-credential-source (rfc:credential-source)
  ()
  (:documentation "Supplies the Meridian proxy key from the environment.
Meridian itself holds the Claude login, so nothing is stored here."))

(defmethod rfc:credential-source-label ((source meridian-credential-source))
  "Meridian")

(defmethod rfc:credential-source-pathname ((source meridian-credential-source))
  (merge-pathnames ".config/meridian/" (user-homedir-pathname)))

(defmethod rfc:credential-source-load ((source meridian-credential-source))
  (make-instance 'rfc:oauth-credentials
                 :access-token  (meridian-api-key)
                 :refresh-token nil
                 :id-token      nil
                 ;; Redacted like the key, so it must not be ordinary text either.
                 :account-id    "x-meridian-account-7f3c9a1e"
                 :expires-at    nil
                 :source-path   (rfc:credential-source-pathname source)))

(defmethod rfc:credential-source-save ((source meridian-credential-source)
                                       credentials)
  (declare (ignore credentials))
  nil)

(defclass meridian-credential-manager (al::credential-manager rfc:static-credential-manager)
  ()
  (:documentation "A never-refreshing manager for the Meridian proxy key."))

(defmethod al::credential-manager-provider-label ((manager meridian-credential-manager))
  "Meridian")

(defun meridian-credential-manager-create ()
  "Return a static credential manager reading the Meridian key."
  (let ((source (make-instance 'meridian-credential-source)))
    (make-instance 'meridian-credential-manager
                   :primary-source   source
                   :bootstrap-source source)))


;;;; -- Provider --

(defclass meridian-provider (al::anthropic-api-key-provider)
  ()
  (:documentation "Claude Messages through Meridian on a Claude subscription."))

(defmethod llm:provider-account-label ((provider meridian-provider))
  "Claude subscription (Meridian)")

(defmethod al::provider-model-price ((provider meridian-provider) configuration &key usage)
  "Subscription usage has no per-token price; report zero instead of API list prices."
  (declare (ignore configuration usage))
  (llm:make-model-price :input 0 :cache-read 0 :cache-write 0 :output 0
                        :source "Claude subscription via Meridian"))

(defmethod al::provider-prompt-cache-lifetime ((provider meridian-provider))
  "Meridian's Agent SDK sessions write the prompt cache with a one-hour lifetime."
  3600)

(defun meridian-request-headers (credentials conversation)
  "Return the headers for one Meridian Messages request.
The conversation identifier keys Meridian's SDK session, so the rounds of one
tool loop resume the same session and its prompt cache."
  (list (cons "x-api-key" (rfc:oauth-credentials-access-token credentials))
        (cons "anthropic-version" al::*anthropic-api-version*)
        (cons "Content-Type" "application/json")
        (cons "Accept" "text/event-stream")
        (cons "User-Agent" (al::provider-user-agent))
        (cons "x-meridian-agent" *meridian-adapter*)
        (cons "x-litellm-session-id" (al::conversation-identifier conversation))))

(defmethod al::provider-open-response-stream
    ((provider meridian-provider) (request hash-table) &key credentials conversation)
  "POST REQUEST to Meridian and return the SSE response."
  (llm:provider-post-event-stream
   (setinka:config :provider-endpoint (llm:provider-configuration provider))
   (json:json-encode-utf8 request)
   :headers      (meridian-request-headers credentials conversation)
   :keep-alive-p t))

(defun meridian-provider-create (configuration &key reasoning-summaries-p)
  "Registration factory: create a Meridian provider for CONFIGURATION."
  (declare (ignore reasoning-summaries-p))
  (make-instance 'meridian-provider
                 :configuration      configuration
                 :credential-manager (meridian-credential-manager-create)
                 :session-id         (al::make-identifier)))


;;;; -- Request Context --
;;;;
;;;; Autolith sends per-request context (agenda, notices, images) as trailing
;;;; text that the next request omits. Meridian resumes an SDK session only
;;;; when the new history extends the stored one, so a dropped block reads as
;;;; rewritten history and forces a full replay with a cold cache. Meridian
;;;; ignores <system-reminder> spans inside a text block when it hashes
;;;; lineage, so the context is folded into the final block as a reminder.
;;;; The resumed SDK transcript keeps earlier reminders.

(defun meridian--reminder (texts)
  "Return TEXTS as one <system-reminder> span to append to a block."
  ;; Newlines stay inside the tags: Meridian strips only the tagged span, so
  ;; anything outside it would still change the block's lineage hash.
  (format nil "<system-reminder>~%~%~{~A~^~%~%~}~%</system-reminder>"
          (mapcar (lambda (text)
                    (uiop:frob-substrings text '("</system-reminder>")
                                          "</system_reminder>"))
                  texts)))

(defun meridian--fold-into-block (block reminder)
  "Append REMINDER to BLOCK's final text and return true, or NIL when BLOCK has none."
  (let ((type (gethash "type" block)))
    (cond
      ((equal type "text")
       (setf (gethash "text" block)
             (concatenate 'string (gethash "text" block) reminder))
       t)
      ((equal type "tool_result")
       (let ((content (gethash "content" block)))
         (cond
           ((stringp content)
            (setf (gethash "content" block) (concatenate 'string content reminder))
            t)
           ((and (vectorp content) (plusp (length content)))
            (meridian--fold-into-block (aref content (1- (length content)))
                                       reminder))))))))

(defun meridian--fold-into-request (request reminder)
  "Append REMINDER to the final user message of REQUEST; return NIL when impossible."
  (let* ((messages (gethash "messages" request))
         (final    (and (plusp (length messages))
                        (aref messages (1- (length messages)))))
         (content  (and final
                        (equal (gethash "role" final) "user")
                        (gethash "content" final))))
    (cond
      ((stringp content)
       (setf (gethash "content" final) (concatenate 'string content reminder))
       t)
      ((and (vectorp content) (plusp (length content)))
       (meridian--fold-into-block (aref content (1- (length content))) reminder)))))

(defun meridian--without-suffix (projection)
  "Return a copy of PROJECTION with no suffix texts."
  (make-instance 'llm:wire-request
                 :model   (llm:wire-request-model projection)
                 :items   (llm:wire-request-items projection)
                 :prefix  (llm:wire-request-prefix projection)
                 :suffix  '()
                 :options (llm:wire-request-options projection)))

(defmethod llm::provider-request-object :around
    ((provider meridian-provider) (projection llm:wire-request) (tools vector)
     &rest arguments &key &allow-other-keys)
  "Fold suffix texts into the final block so Meridian can resume the session.
Fall back to the ordinary trailing block when the final message has no text."
  (let ((texts (remove-if-not (lambda (text) (and (stringp text) (plusp (length text))))
                              (llm:wire-request-suffix projection))))
    (if (null texts)
        (call-next-method)
        (multiple-value-bind (request volatile)
            (apply #'call-next-method provider (meridian--without-suffix projection)
                   tools arguments)
          (if (meridian--fold-into-request request (meridian--reminder texts))
              (values request (max volatile 1))
              (call-next-method))))))

;;;; -- Health and Models --

(defun meridian-get-json (path)
  "GET PATH from Meridian and decode the JSON body."
  (json:json-decode
   (dexador:get (meridian-url path)
                :headers '(("Accept" . "application/json"))
                :force-string t
                :connect-timeout 5
                :read-timeout 15)))

(defun meridian-health ()
  "Return Meridian's health document."
  (meridian-get-json "/health"))

(defun meridian--efforts (model)
  "Return the reasoning efforts MODEL's capabilities mark as supported."
  (let* ((capabilities (json:json-get model "capabilities"))
         (effort       (and (json:json-object-p capabilities)
                            (json:json-get capabilities "effort"))))
    (when (json:json-object-p effort)
      (remove-if-not (lambda (name)
                       (let ((entry (json:json-get effort name)))
                         (and (json:json-object-p entry)
                              (eq t (json:json-get entry "supported")))))
                     '("low" "medium" "high" "xhigh" "max")))))

(defun meridian-models (&optional configuration)
  "Model discovery: list Meridian's models as Autolith model metadata."
  (declare (ignore configuration))
  (loop for model across (json:json-get (meridian-get-json "/v1/models") "data")
        collect (list :name              (json:json-get model "id")
                      :description       (json:json-get model "display_name")
                      :context-window    (json:json-get model "context_window")
                      :reasoning-efforts (meridian--efforts model))))

(defun meridian-authenticate (provider &key stream open-browser-p)
  "Check that Meridian is up and logged in; Meridian owns the Claude login."
  (declare (ignore provider open-browser-p))
  (let* ((health (meridian-health))
         (auth   (json:json-get health "auth")))
    (unless (and (json:json-object-p auth)
                 (eq t (json:json-get auth "loggedIn")))
      (error "Meridian at ~A is not logged in; run claude login." *meridian-base-url*))
    (format (or stream *standard-output*) "~&Meridian ~A: ~A (~A)~%"
            (json:json-get health "version")
            (json:json-get auth "planName")
            (json:json-get auth "email"))
    "meridian"))


;;;; -- Registration --

(defparameter *meridian-seed-models*
  '((:name "claude-opus-5-5"   :context-window 1000000
     :reasoning-efforts ("low" "medium" "high" "xhigh" "max"))
    (:name "claude-sonnet-5-5" :context-window 1000000
     :reasoning-efforts ("low" "medium" "high" "xhigh" "max"))
    (:name "claude-haiku-4-5"  :context-window 200000))
  "Offline model metadata until (models) refreshes from Meridian.")

(al::register-provider
 "meridian"
 :description              "Claude subscription through Meridian"
 :family                   :anthropic
 :protocol                 :messages
 :endpoint                 (meridian-url "/v1/messages")
 :models                   *meridian-seed-models*
 :model-discovery          #'meridian-models
 :model-discovery-endpoint (meridian-url "/v1/models")
 :factory                  #'meridian-provider-create
 :authenticator            #'meridian-authenticate)
