;;;; Loaded as user init by tests/check in an isolated Autolith process.

(asdf:initialize-output-translations
 `(:output-translations (t ,(uiop:ensure-directory-pathname (uiop:getenv "XDG_CACHE_HOME")))
                        :ignore-inherited-configuration))
(asdf:load-asd (merge-pathnames "autolith-claude.asd"
                               (uiop:getenv "AUTOLITH_CLAUDE_TEST_ROOT")))
(asdf:load-system "autolith-claude")

(in-package #:autolith-claude)

(defun test-path (name)
  (merge-pathnames name (uiop:ensure-directory-pathname (uiop:getenv "HOME"))))

(defun check-login (state expected)
  "Check the registered authenticator without a real account."
  (with-open-file (out (test-path "login")
                       :direction :output :if-exists :supersede)
    (write-line state out))
  (let* ((*claude-code-directory* (test-path "cli/"))
         (provider (al::provider-authentication-provider
                    al::*user-init-configuration* "claude-code"))
         (output (make-string-output-stream))
         (ok (handler-case
                 (progn (al::provider-authenticate provider :stream output) t)
               (al::authentication-error (condition)
                 (assert (not (search "private@" (princ-to-string condition))))
                 nil))))
    (assert (eq expected ok))
    (assert (not (search "private@" (get-output-stream-string output))))))

(defun test-provider (name model &optional (mode :live))
  (al::provider-create
   (al::configuration-copy al::*user-init-configuration*
                           :model-provider name :model model
                           :web-search-mode mode)))

(defun check-dispatch (registry provider)
  "Serve fixture responses at the HTTP boundary, including a cached find."
  (let* ((configuration (llm:provider-configuration provider))
         (context (make-instance 'al::tool-context
                                 :configuration configuration
                                 :conversation (al::conversation-create configuration)
                                 :agent (make-instance 'al::agent :provider provider)))
         (url "https://fixture.invalid/test")
         (fetches 0))
    (flet ((run (command item expected)
             (let* ((call (jobj "namespace" "web" "name" "run"
                                "arguments" (jobj command (vector item))))
                    (result (al::tool-registry-execute-native-call registry call context)))
               (assert (al::tool-result-success-p result))
               (assert (search expected (al::tool-result-content result))))))
      (sb-int:encapsulate 'dexador:get 'fixture
        (lambda (next request &rest options)
          (declare (ignore next options))
          (assert (string= request "http://127.0.0.1:1/search?format=json&q=test"))
          (argo:json-encode
           (jobj "results" (vector (jobj "title" "Fixture" "url" url))))))
      (sb-int:encapsulate 'dexador:post 'fixture
        (lambda (next request &key headers content &allow-other-keys)
          (declare (ignore next))
          (assert (string= request "http://127.0.0.1:2/v1/scrape"))
          (assert (null (assoc "Authorization" headers :test #'string-equal)))
          (assert (string= url (gethash "url" (argo:json-decode content))))
          (incf fetches)
          (argo:json-encode (jobj "data" (jobj "markdown" "Test page")))))
      (unwind-protect
           (progn
             (run "search_query" (jobj "q" "test") "[s1] Fixture")
             (run "open" (jobj "ref_id" "s1") "[p2]")
             (run "find" (jobj "ref_id" "p2" "pattern" "test") "1: Test page")
             (assert (= fetches 1)))
        (sb-int:unencapsulate 'dexador:get 'fixture)
        (sb-int:unencapsulate 'dexador:post 'fixture)))))

(defun check-web (name)
  "Use the host's discovery schema, wire encoder and tool dispatcher."
  (let* ((registry (al::default-tools--register-web (make-instance 'al::tool-registry)))
         (schemas (al::tool-registry-provider-schemas
                   registry :canonical-names '("web.run")))
         (provider (test-provider name "claude-opus-5-5"))
         (*web-backend-env-files* nil))
    (assert (plusp (length schemas)))
    (assert (zerop (length (al::provider-request-tool-namespaces provider schemas))))
    (let ((*web-backend-env-files* (list (test-path "missing.env")
                                         (test-path "cli/")
                                         (test-path "web.env"))))
      (with-open-file (out (third *web-backend-env-files*)
                           :direction :output :if-exists :supersede)
        (write-line "SEARXNG_URL=http://127.0.0.1:1" out))
      (dolist (mode '(:disabled :cached :indexed))
        (let ((restricted (test-provider name "claude-opus-5-5" mode)))
          (assert (zerop (length (al::provider-request-tool-namespaces
                                  restricted schemas))))))
      (assert (null (al::provider-standalone-web-search-endpoint
                     provider :hosted-web-search-p t)))
      (flet ((commands ()
               (let* ((offered (al::provider-request-tool-namespaces provider schemas))
                      (tools (llm:provider-wire-tools provider offered))
                      (schema (gethash "input_schema" (aref tools 0))))
                 (gethash "properties" schema))))
        (let ((search (commands)))
          (assert (gethash "search_query" search))
          (assert (null (gethash "open" search)))
          (assert (null (gethash "weather" search))))
        (with-open-file (out (third *web-backend-env-files*)
                             :direction :output :if-exists :append)
          (write-line "FIRECRAWL_API_URL=http://127.0.0.1:2" out))
        (assert (gethash "open" (commands)))
        (check-dispatch registry provider))
      (let ((native (test-provider "chatgpt" "gpt-6.2-sol")))
        (assert (uiop:string-prefix-p "https://"
                 (al::provider-standalone-web-search-endpoint native
                                                               :hosted-web-search-p nil))))
      (delete-file (third *web-backend-env-files*))
      (assert (null (al::provider-standalone-web-search-endpoint provider))))))

(let ((*claude-code-directory* (test-path "cli/")))
  (claude-code--check-version)
  (assert (probe-file (test-path "cli/checked-version"))))
(check-login "yes" t)
(dolist (failure '("no" "error" "invalid" "missing" "string"))
  (check-login failure nil))
(let ((type (claude-code--error-type "Not logged in · Please run /login" nil)))
  (assert (equal type "authentication_error"))
  (assert (search "claude auth login" (claude-code--error-message type ""))))
(install-web-search)
(check-web "claude-code")
(check-web "meridian")
(format t "~&autolith-claude checks passed~%")
