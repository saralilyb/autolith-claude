;;;; web.run through self-hosted SearXNG and Firecrawl.
;;;;
;;;; Autolith's web.run asks the model provider's own search endpoint, which
;;;; only the ChatGPT and Grok subscriptions have. For other providers it is
;;;; served here in live mode with a configured backend: search_query by SearXNG,
;;;; open/find/click by Firecrawl. Backend settings come from the process
;;;; environment or from .env files, read at call time so a key is never
;;;; copied. With no backend configured, web.run is left to Autolith.

(in-package #:autolith-claude)

(defvar *web-backend-env-files*
  (list (merge-pathnames ".hermes/.env" (user-homedir-pathname)))
  "KEY=value files naming SEARXNG_URL, FIRECRAWL_API_URL and FIRECRAWL_API_KEY,
tried in order after the process environment. The default is the Hermes Agent
profile ~/.hermes/.env, so an existing Hermes setup works unchanged. Missing
or unreadable files are skipped.")

(defparameter *web-result-counts* '(("short" . 5) ("medium" . 8) ("long" . 12)))

(defparameter *web-page-lines* 120
  "Lines of an opened page returned per call.")

(defstruct web-state
  (counter 0)
  ;; Reference id to URL.
  (refs  (make-hash-table :test 'equal))
  ;; URL to (markdown-lines . link-vector).
  (pages (make-hash-table :test 'equal)))

(defvar *web-states* (make-hash-table :test 'eq :weakness :key :synchronized t)
  "Conversation to WEB-STATE.")

(defun web--env-value (path name)
  ;; Search discovery also runs during ordinary channel startup.
  (handler-case
      (with-open-file (in path :external-format :utf-8 :if-does-not-exist nil)
        (when in
          (loop for line = (read-line in nil)
                while line
                when (uiop:string-prefix-p (concatenate 'string name "=") line)
                  return (string-trim " \"'" (subseq line (1+ (length name)))))))
    (file-error () nil)
    (stream-error () nil)))

(defun web--sources ()
  "Places backend settings are read from, in order."
  (cons :environment *web-backend-env-files*))

(defun web--value (source name)
  "NAME's non-empty value in SOURCE, the process environment or a .env path."
  (let ((value (if (eq source :environment)
                   (uiop:getenv name)
                   (web--env-value source name))))
    (and (plusp (length value)) value)))

(defun web--configured-p (name)
  "True when some source has a non-empty setting for NAME."
  (some (lambda (source) (web--value source name)) (web--sources)))

(defparameter *web-local-route* "autolith-claude:local-web"
  "Internal route for web.run. Never send a provider request to a search backend.")

(defun web--endpoint
    (next provider &key (hosted-web-search-p
                         (al::provider-request-hosted-web-search-p provider)))
  "Offer the local route only where Autolith has no native search."
  (or (funcall next provider :hosted-web-search-p hosted-web-search-p)
      (and (not hosted-web-search-p)
           (typep provider 'llm:subscription-provider)
           (let ((config (llm:provider-configuration provider)))
             (and config
                  ;; These backends cannot enforce cached or indexed access.
                  (eq (setinka:config :web-search-mode config) :live)
                  (not (al::provider--standalone-web-search-base config))))
           (or (web--configured-p "SEARXNG_URL")
               (web--configured-p "FIRECRAWL_API_URL"))
           *web-local-route*)))

(defun web--local-declaration ()
  "Keep Autolith's argument shapes and offer just the configured commands."
  (let* ((schema (al::web-run-provider-schema))
         (parameters (gethash "parameters" schema))
         (properties (gethash "properties" parameters))
         (commands (append (when (web--configured-p "SEARXNG_URL")
                             '("search_query" "response_length"))
                           (when (web--configured-p "FIRECRAWL_API_URL")
                             '("open" "find" "click"))))
         (selected (jobj)))
    (when commands
      (dolist (name commands)
        (setf (gethash name selected) (gethash name properties)))
      (setf (gethash "properties" parameters) selected
            (gethash "description" schema)
            "Access the web through the configured backends. Use result IDs or URLs as ref_id.")
      schema)))

(defun web--namespaces (next provider namespaces &rest options)
  "Expand the lazy web.run declaration before non-Responses encoders use it."
  (let ((selected (apply next provider namespaces options)))
    (if (and (typep provider 'llm:subscription-provider)
             (not (typep provider 'llm:responses-api-provider)))
        (al::provider-request--map-web-run
         selected
         (lambda (tool)
           (if (equal *web-local-route*
                      (apply #'al::provider-standalone-web-search-endpoint provider options))
               (web--local-declaration)
               tool)))
        selected)))

(defun install-web-search ()
  "Autolith 0.76+ checks the route at discovery and again before tool execution."
  (loop for (name wrapper) in
        '((al::provider-standalone-web-search-endpoint web--endpoint)
          (al::provider-request-tool-namespaces web--namespaces))
        do (when (sb-int:encapsulated-p name 'local-web)
             (sb-int:unencapsulate name 'local-web))
           (sb-int:encapsulate name 'local-web (symbol-function wrapper))))

(defun web--call-backends (name function)
  "Call FUNCTION with each source's NAME value and the source until one
returns; signal the last failure when none does."
  (let ((failure nil))
    (dolist (source (web--sources))
      (let ((base (web--value source name)))
        (when base
          (handler-case (return-from web--call-backends
                          (funcall function (string-right-trim "/" base) source))
            (error (condition) (setf failure condition))))))
    (error 'al::tool-error
           :message (if failure
                        (format nil "~A backends failed: ~A" name failure)
                        (format nil "~A is not set in the environment or in ~
                                     autolith-claude:*web-backend-env-files*."
                                name))
           :tool-name "web.run")))

(defun web--ref (state prefix url)
  (let ((ref (format nil "~A~D" prefix (incf (web-state-counter state)))))
    (setf (gethash ref (web-state-refs state)) url)
    ref))

(defun web--resolve (state ref)
  (or (gethash ref (web-state-refs state))
      (and (uiop:string-prefix-p "http" ref) ref)
      (error 'al::tool-error :message (format nil "Unknown ref_id ~A." ref)
                             :tool-name "web.run")))

(defun web--search (state query count out)
  (let* ((q       (gethash "q" query))
         (domains (gethash "domains" query))
         (recency (gethash "recency" query))
         (terms   (format nil "~A~{ site:~A~}" q (coerce (or domains #()) 'list)))
         (range   (and (integerp recency)
                       (cond ((<= recency 1) "day") ((<= recency 7) "week")
                             ((<= recency 31) "month") (t "year"))))
         (results (web--call-backends
                   "SEARXNG_URL"
                   (lambda (base path)
                     (declare (ignore path))
                     (gethash "results"
                              (argo:json-decode
                               (dexador:get (format nil "~A/search?format=json&q=~A~@[&time_range=~A~]"
                                                    base (quri:url-encode terms) range)
                                            :connect-timeout 5 :read-timeout 20)))))))
    (format out "## Search: ~A~%" terms)
    (loop for result across results
          repeat count
          do (format out "~%[~A] ~A~%~A~%~@[~A~%~]"
                     (web--ref state "s" (gethash "url" result))
                     (gethash "title" result) (gethash "url" result)
                     (gethash "content" result)))
    (when (zerop (length results))
      (format out "No results.~%"))))

(defun web--page (state url)
  "Return URL's (lines . links), scraping it through Firecrawl once."
  (or (gethash url (web-state-pages state))
      (setf (gethash url (web-state-pages state))
            (web--call-backends
             "FIRECRAWL_API_URL"
              (lambda (base source)
                (let* ((key  (web--value source "FIRECRAWL_API_KEY"))
                      (body (dexador:post (format nil "~A/v1/scrape" base)
                                          :headers `(("Content-Type" . "application/json")
                                                     ,@(when key
                                                         `(("Authorization" . ,(format nil "Bearer ~A" key)))))
                                          :content (argo:json-encode
                                                    (jobj "url" url "formats" (vector "markdown" "links")
                                                          "onlyMainContent" t))
                                          :connect-timeout 5 :read-timeout 60))
                      (data (gethash "data" (argo:json-decode body))))
                 (cons (coerce (uiop:split-string (or (gethash "markdown" data) "")
                                                  :separator '(#\Newline))
                               'vector)
                       (coerce (or (gethash "links" data) #()) 'vector))))))))

(defun web--open (state url line out)
  (destructuring-bind (lines . links) (web--page state url)
    (let* ((start (max 0 (1- (or line 1))))
           (end   (min (length lines) (+ start *web-page-lines*))))
      (format out "## [~A] ~A (lines ~D-~D of ~D)~%"
              (web--ref state "p" url) url (1+ start) end (length lines))
      (loop for index from start below end
            do (format out "~D: ~A~%" (1+ index) (aref lines index)))
      (when (and (= start 0) (plusp (length links)))
        (format out "~%Links (click with this ref_id and id):~%")
        (loop for link across links
              for id from 0 below 60
              do (format out "  ~D. ~A~%" id link))))))

(defun web--find (state url pattern out)
  (let ((lines (car (web--page state url)))
        (hits  0))
    (format out "## Find ~S in ~A~%" pattern url)
    (loop for line across lines
          for number from 1
          when (search pattern line :test #'char-equal)
            do (format out "~D: ~A~%" number line)
               (when (>= (incf hits) 30) (return)))
    (when (zerop hits)
      (format out "No matches.~%"))))

(defun web--run (state arguments)
  (let ((count (or (cdr (assoc (gethash "response_length" arguments) *web-result-counts*
                               :test #'equal))
                   8)))
    (with-output-to-string (out)
      (flet ((each (key function)
               (loop for item across (or (gethash key arguments) #())
                     do (funcall function item)
                        (terpri out))))
        (each "search_query" (lambda (query) (web--search state query count out)))
        (each "open" (lambda (item)
                       (web--open state (web--resolve state (gethash "ref_id" item))
                                  (gethash "lineno" item) out)))
        (each "find" (lambda (item)
                       (web--find state (web--resolve state (gethash "ref_id" item))
                                  (gethash "pattern" item) out)))
        (each "click" (lambda (item)
                        (let* ((page  (web--resolve state (gethash "ref_id" item)))
                               (links (cdr (web--page state page)))
                               (id    (gethash "id" item)))
                          (unless (and (integerp id) (< -1 id (length links)))
                            (error 'al::tool-error :message (format nil "No link ~A on ~A." id page)
                                                   :tool-name "web.run"))
                          (web--open state (aref links id) 1 out))))
        (dolist (key '("image_query" "screenshot" "finance" "weather" "sports" "time"))
          (when (plusp (length (or (gethash key arguments) #())))
            (format out "~A is not available through SearXNG/Firecrawl.~%" key)))))))

(defmethod al::tool-execute :around ((tool al::web-run-tool) (context al::tool-context)
                                     (arguments hash-table))
  "Serve web.run locally when the provider has no search endpoint of its own
and a SearXNG or Firecrawl backend is configured."
  (if (equal (nth-value 1 (al::web--search-route context)) *web-local-route*)
      (let* ((conversation (al::tool-context-conversation context))
             (state (or (gethash conversation *web-states*)
                        (setf (gethash conversation *web-states*) (make-web-state)))))
        (al::tool-success (web--run state arguments)))
      (call-next-method)))

(install-web-search)
