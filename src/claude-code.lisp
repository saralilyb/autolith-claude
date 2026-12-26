(in-package #:autolith-claude)

;;;; Claude subscription models through the Claude Code CLI, without a proxy.
;;;;
;;;; Each request runs `claude -p` with stream-json input and output and speaks
;;;; the Agent SDK control protocol on its stdio:
;;;;
;;;; - Autolith's tools are served by an in-process ("sdk") MCP server named
;;;;   *CLAUDE-CODE-TOOL-SERVER*. The model sees them as mcp__al__NAME; the
;;;;   prefix is removed before Autolith sees a tool call.
;;;; - --max-turns 1 stops the CLI at the tool boundary. Its tools/call request
;;;;   gets a placeholder, which the next request rewinds with
;;;;   --resume-session-at before sending Autolith's real tool results.
;;;; - The CLI's stream_event lines are raw Anthropic SSE events. A pump thread
;;;;   writes them into a pipe that Autolith's Anthropic stream parser reads
;;;;   like an HTTP response body.
;;;;
;;;; Sessions: a request whose history extends the previous request of the same
;;;; conversation resumes the CLI session and sends only the new user message,
;;;; so the prompt cache stays warm. Any other history (first request after a
;;;; restart, compaction, edits) starts a fresh session from a transcript
;;;; written from Autolith's own history.

(defvar *claude-executable*
  (or (uiop:getenv "AUTOLITH_CLAUDE_EXECUTABLE")
      (namestring (merge-pathnames ".local/bin/claude" (user-homedir-pathname))))
  "The Claude Code CLI.")

(defvar *claude-code-directory*
  (merge-pathnames ".cache/autolith-claude/" (user-homedir-pathname))
  "Working directory of CLI processes. It holds the system prompt files; the
CLI keeps transcripts under ~/.claude/projects/.")

(defparameter *claude-code-tool-server* "al"
  "Name of the in-process MCP server carrying Autolith's tools.")

(defvar *claude-code-timeout* 1800
  "Seconds one CLI process may run before it is killed.")

(defparameter *claude-code-transcript-version* "2.1.321"
  "Claude Code version recorded in written transcripts.")

(defparameter *claude-code-efforts* '("low" "medium" "high" "xhigh" "max")
  "Reasoning efforts passed to the CLI's --effort.")

(defparameter *claude-code-suffix-key* "x_autolith_suffix_blocks"
  "Private request key: the count of per-request context blocks at the end of
the final message. It is read locally and never sent.")

(defun jobj (&rest keys-and-values)
  "Return a JSON object built from alternating KEYS-AND-VALUES."
  (apply #'llm::json-object keys-and-values))

(defun claude-code--tool-prefix ()
  (format nil "mcp__~A__" *claude-code-tool-server*))

(defun uuid4 ()
  "Return a random RFC 4122 version 4 UUID string."
  (let ((bytes (make-array 16 :element-type '(unsigned-byte 8))))
    (with-open-file (random "/dev/urandom" :element-type '(unsigned-byte 8))
      (read-sequence bytes random))
    (setf (aref bytes 6) (logior #x40 (logand (aref bytes 6) #x0f))
          (aref bytes 8) (logior #x80 (logand (aref bytes 8) #x3f)))
    (flet ((hex (start end)
             (format nil "~(~{~2,'0x~}~)" (coerce (subseq bytes start end) 'list))))
      (format nil "~A-~A-~A-~A-~A"
              (hex 0 4) (hex 4 6) (hex 6 8) (hex 8 10) (hex 10 16)))))


;;;; -- JSON Content --

(defun claude-code--json-vector-p (value)
  (and (vectorp value) (not (stringp value))))

(defun claude-code--copy (value &key prefix-tool-names)
  "Copy JSON VALUE without cache_control keys.
With PREFIX-TOOL-NAMES, tool_use names gain the MCP prefix the model uses."
  (cond
    ((hash-table-p value)
     (let ((copy (make-hash-table :test 'equal)))
       (maphash (lambda (key item)
                  (unless (equal key "cache_control")
                    (setf (gethash key copy)
                          (claude-code--copy item :prefix-tool-names prefix-tool-names))))
                value)
       (when (and prefix-tool-names
                  (equal (gethash "type" copy) "tool_use")
                  (stringp (gethash "name" copy)))
         (setf (gethash "name" copy)
               (concatenate 'string (claude-code--tool-prefix) (gethash "name" copy))))
       copy))
    ((claude-code--json-vector-p value)
     (map 'vector (lambda (item)
                    (claude-code--copy item :prefix-tool-names prefix-tool-names))
          value))
    (t value)))

(defun claude-code--blocks (content)
  "Return message CONTENT as a vector of blocks."
  (if (stringp content)
      (vector (jobj "type" "text" "text" content))
      content))

(defun claude-code--digest (message &optional (drop 0))
  "Return a digest of MESSAGE's role and content, ignoring cache markers and
the final DROP blocks."
  (let* ((blocks (claude-code--blocks (gethash "content" message)))
         (kept   (subseq blocks 0 (max 0 (- (length blocks) drop)))))
    (format nil "~(~{~2,'0x~}~)"
            (coerce (sb-md5:md5sum-string
                     (argo:json-encode
                      (vector (gethash "role" message) (claude-code--copy kept)))
                     :external-format :utf-8)
                    'list))))

(defun claude-code--digests (messages suffix-blocks)
  "Digest every message; the final one excludes SUFFIX-BLOCKS context blocks."
  (let ((last (1- (length messages))))
    (map 'vector #'identity
         (loop for message across messages
               for index from 0
               collect (claude-code--digest message (if (= index last) suffix-blocks 0))))))


;;;; -- Sessions --

(defstruct claude-code-session
  "CLI session state of one Autolith conversation."
  (id           (uuid4) :type string)
  (conversation nil)
  ;; Final assistant entry of the last good request, where the next resumes.
  (resume-uuid  nil)
  ;; Message digests of that request.
  (digests      #())
  ;; Pump thread of the running request.
  (thread       nil))

(defvar *claude-code-sessions* (make-hash-table :test 'equal :synchronized t)
  "Conversation identifier to CLAUDE-CODE-SESSION.")

(defun claude-code--await (session)
  "Wait until SESSION's previous CLI process has finished."
  (let ((thread (claude-code-session-thread session)))
    (when thread
      (sb-thread:join-thread thread :default nil :timeout *claude-code-timeout*))))

(defun claude-code--continuation (session messages digests)
  "Return the single new user message when MESSAGES extend SESSION's last
request by Autolith's copy of the reply and one user message, else NIL."
  (let* ((stored (and session
                      (claude-code-session-resume-uuid session)
                      (claude-code-session-digests session)))
         (count  (length stored)))
    (when (and stored
               (= (length messages) (+ count 2))
               (every #'string= stored (subseq digests 0 count))
               (equal (gethash "role" (aref messages count)) "assistant"))
      (aref messages (1+ count)))))

(defun claude-code--project-directory (directory)
  "Return the ~/.claude/projects directory holding DIRECTORY's transcripts."
  (let ((path (string-right-trim "/" (namestring (truename directory)))))
    (merge-pathnames
     (format nil ".claude/projects/~A/"
             (substitute-if #\- (lambda (c) (not (alphanumericp c))) path))
     (user-homedir-pathname))))

(defun claude-code--stop-reason (content)
  (if (and (claude-code--json-vector-p content)
           (some (lambda (block) (equal (gethash "type" block) "tool_use")) content))
      "tool_use"
      "end_turn"))

(defparameter *claude-code-placeholder* "Autolith executes this call (placeholder 5d81b0c4)."
  "The CLI's own result for a forwarded tool call. Removed from the transcript
after each request, since the CLI replays sibling tool results of one tool_use.")

(defun claude-code--transcript-path (session-id)
  (merge-pathnames (format nil "~A.jsonl" session-id)
                   (claude-code--project-directory *claude-code-directory*)))

(defun claude-code--placeholder-content-p (content)
  "Return true when tool result CONTENT is exactly the placeholder reply."
  (or (equal content *claude-code-placeholder*)
      (and (claude-code--json-vector-p content)
           (= (length content) 1)
           (equal (gethash "type" (aref content 0)) "text")
           (equal (gethash "text" (aref content 0)) *claude-code-placeholder*))))

(defun claude-code--placeholder-entry-p (entry)
  "Return true when transcript ENTRY is the CLI's placeholder tool result.
The content must match exactly: Autolith's own tool results may quote it."
  (let* ((message (and (hash-table-p entry)
                       (equal (gethash "type" entry) "user")
                       (gethash "message" entry)))
         (content (and (hash-table-p message) (gethash "content" message))))
    (and (claude-code--json-vector-p content)
         (plusp (length content))
         (every (lambda (block)
                  (and (equal (gethash "type" block) "tool_result")
                       (claude-code--placeholder-content-p (gethash "content" block))))
                content))))

(defun claude-code--drop-placeholders (session-id)
  "Remove placeholder tool results from SESSION-ID's transcript. The CLI
chains parallel tool calls through their results (tool_use A, result A,
tool_use B), so children of a removed entry take over its parent."
  (let ((path (claude-code--transcript-path session-id)))
    (when (probe-file path)
      (let* ((lines   (uiop:read-file-lines path :external-format :utf-8))
             (entries (mapcar (lambda (raw) (ignore-errors (argo:json-decode raw))) lines))
             (removed (make-hash-table :test 'equal)))
        (loop for entry in entries
              when (claude-code--placeholder-entry-p entry)
                do (setf (gethash (gethash "uuid" entry) removed)
                         (gethash "parentUuid" entry)))
        (when (plusp (hash-table-count removed))
          (flet ((surviving-parent (uuid)
                   (loop while (and (stringp uuid) (nth-value 1 (gethash uuid removed)))
                         do (setf uuid (gethash uuid removed)))
                   uuid))
            (let ((temporary (make-pathname :type "tmp" :defaults path)))
              (with-open-file (out temporary :direction :output :if-exists :supersede
                                             :external-format :utf-8)
                (loop for raw in lines
                      for entry in entries
                      for parent = (and (hash-table-p entry) (gethash "parentUuid" entry))
                      unless (claude-code--placeholder-entry-p entry)
                        do (if (and (stringp parent) (nth-value 1 (gethash parent removed)))
                               (progn (setf (gethash "parentUuid" entry)
                                            (or (surviving-parent parent) :null))
                                      (write-line (argo:json-encode entry) out))
                               (write-line raw out))))
              (rename-file temporary path))))))))


;;;; -- Announcements --
;;;;
;;;; The CLI attaches its own context (environment, model, account, date) when
;;;; the transcript it resumes has not announced the current value yet. A
;;;; transcript written from Autolith's history announces nothing, so these
;;;; blocks are recorded after each run and written back at the same message
;;;; positions; the CLI then adds nothing and the prompt prefix is unchanged.

(defun claude-code--announcement-path (conversation-id)
  (merge-pathnames (format nil "announcements/~A.json" conversation-id)
                   *claude-code-directory*))

(defun claude-code--transcript-chain (session-id leaf-uuid)
  "Return SESSION-ID's transcript entries from the root to LEAF-UUID."
  (let ((path    (claude-code--transcript-path session-id))
        (by-uuid (make-hash-table :test 'equal)))
    (when (probe-file path)
      (with-open-file (in path :external-format :utf-8)
        (loop for raw = (read-line in nil)
              while raw
              do (let ((entry (ignore-errors (argo:json-decode raw))))
                   (when (and (hash-table-p entry) (stringp (gethash "uuid" entry)))
                     (setf (gethash (gethash "uuid" entry) by-uuid) entry))))))
    (loop with chain = '()
          for entry = (gethash leaf-uuid by-uuid)
            then (gethash (gethash "parentUuid" entry) by-uuid)
          repeat (hash-table-count by-uuid)
          while entry
          do (push entry chain)
          finally (return chain))))

(defun claude-code--rendered-attachment-p (entry)
  (and (equal (gethash "type" entry) "attachment")
       (claude-code--json-vector-p (gethash "rendered" entry))
       (plusp (length (gethash "rendered" entry)))))

(defun claude-code--chain-announcements (chain)
  "Return (INDEX . ENTRY) for each rendered attachment in CHAIN, where INDEX
counts the conversation messages before it. One assistant message may span
several entries sharing its message id."
  (let ((index 0) (message-id nil) (announcements '()))
    (dolist (entry chain (nreverse announcements))
      (let ((type (gethash "type" entry)))
        (cond ((and (equal type "user") (not (eq (gethash "isMeta" entry) t)))
               (incf index)
               (setf message-id nil))
              ((equal type "assistant")
               (let ((id (gethash "id" (gethash "message" entry))))
                 (unless (and id (equal id message-id))
                   (incf index))
                 (setf message-id id)))
              ((claude-code--rendered-attachment-p entry)
               (push (cons index entry) announcements)))))))

(defun claude-code--record-announcements (session)
  "Save the announcements on SESSION's resume chain with its request digests."
  (let ((conversation (claude-code-session-conversation session))
        (leaf         (claude-code-session-resume-uuid session)))
    (when (and conversation leaf)
      (let ((path (claude-code--announcement-path conversation))
            (announcements (claude-code--chain-announcements
                            (claude-code--transcript-chain (claude-code-session-id session) leaf))))
        (ensure-directories-exist path)
        (with-open-file (out path :direction :output :if-exists :supersede
                                  :external-format :utf-8)
          (write-string
           (argo:json-encode
            (jobj "digests"       (coerce (claude-code-session-digests session) 'vector)
                  "announcements" (map 'vector (lambda (item)
                                                 (jobj "index" (car item) "entry" (cdr item)))
                                       announcements)))
           out))
        ;; The account context includes the login's email address.
        (sb-posix:chmod (namestring path) #o600)
        (length announcements)))))

(defun claude-code--stored-announcements (conversation-id digests limit)
  "Return CONVERSATION-ID's recorded (INDEX . ENTRY) announcements whose
preceding messages still match DIGESTS, at most at index LIMIT."
  (let* ((path   (claude-code--announcement-path conversation-id))
         (stored (and (probe-file path)
                      (ignore-errors (argo:json-decode (uiop:read-file-string
                                                        path :external-format :utf-8))))))
    (when (hash-table-p stored)
      (let* ((old    (gethash "digests" stored))
             (common (or (mismatch old digests :test #'equal)
                         (min (length old) (length digests)))))
        (loop for item across (gethash "announcements" stored)
              for index = (gethash "index" item)
              when (<= index (min common limit))
                collect (cons index (gethash "entry" item)))))))

(defun claude-code--write-transcript (session-id model history &optional announcements)
  "Write HISTORY as the CLI transcript of SESSION-ID and return its pathname.
ANNOUNCEMENTS holds (INDEX . ENTRY) attachments written before message INDEX."
  (let* ((cwd    (string-right-trim "/" (namestring (truename *claude-code-directory*))))
         (path   (claude-code--transcript-path session-id))
         (parent :null))
    (ensure-directories-exist path)
    (with-open-file (out path :direction :output :if-exists :supersede
                              :external-format :utf-8)
      (labels ((emit (entry)
                 (let ((uuid (uuid4)))
                   (setf (gethash "parentUuid" entry) parent
                         (gethash "uuid" entry)       uuid
                         (gethash "sessionId" entry)  session-id
                         (gethash "cwd" entry)        cwd)
                   (write-line (argo:json-encode entry) out)
                   (setf parent uuid)))
               (announce (predicate)
                 (loop for (index . entry) in announcements
                       when (funcall predicate index)
                         do (emit entry))))
        (loop for message across history
              for index from 0
              for role    = (gethash "role" message)
              for content = (claude-code--copy (gethash "content" message)
                                               :prefix-tool-names t)
              do (announce (lambda (at) (= at index)))
                 (emit
                  (jobj "parentUuid"  :null
                        "isSidechain" (argo:json-false)
                        "type"        role
                        "message"     (if (equal role "assistant")
                                          (jobj "id"            (format nil "msg_autolith_~D" index)
                                                "type"          "message"
                                                "role"          "assistant"
                                                "model"         model
                                                "content"       content
                                                "stop_reason"   (claude-code--stop-reason content)
                                                "stop_sequence" :null
                                                "usage"         (jobj "input_tokens" 0
                                                                      "output_tokens" 0))
                                          (jobj "role" role "content" content))
                        "uuid"        ""
                        "timestamp"   (format nil "2026-01-01T00:00:~2,'0D.~3,'0DZ"
                                              (mod (floor index 1000) 60) (mod index 1000))
                        "userType"    "external"
                        "cwd"         cwd
                        "sessionId"   session-id
                        "version"     *claude-code-transcript-version*)))
        (announce (lambda (at) (>= at (length history))))))
    (values path (unless (eq parent :null) parent))))


;;;; -- Process --

(defparameter *claude-code-environment*
  '(;; Subscriptions meter `claude -p`'s default caller name, sdk-cli, about
    ;; 2x heavier per token than a client's own name (anthropics/claude-code#97074).
    ;; Off the sdk-* names the CLI offers its artifact tool, which stays off.
    "CLAUDE_CODE_ENTRYPOINT=autolith" "CLAUDE_CODE_DISABLE_ARTIFACT=1"
    ;; Fine-grained tool streaming skips the API's JSON validation of tool
    ;; input, so long string arguments can arrive invalid.
    "CLAUDE_CODE_ENABLE_FINE_GRAINED_TOOL_STREAMING=0"
    ;; Autolith owns context, memory, instructions and compaction. The CLI's
    ;; token reminder and memory notes would also move the cached prefix.
    "CLAUDE_CODE_DISABLE_ATTACHMENTS=1" "CLAUDE_CODE_DISABLE_AUTO_MEMORY=1"
    "CLAUDE_CODE_DISABLE_CLAUDE_MDS=1" "CLAUDE_CODE_TOTAL_TOKENS_REMINDER=off"
    "DISABLE_AUTO_COMPACT=1" "DISABLE_COMPACT=1" "ENABLE_TOOL_SEARCH=false"
    ;; Files enter the conversation only through Autolith's tools, not because a
    ;; turn mentions @path.
    "CLAUDE_CODE_DISABLE_FILE_MENTIONS=1"
    ;; No telemetry, error reports, feature-flag fetches, session titles or
    ;; self-updates; this also shortens each spawn.
    "DISABLE_TELEMETRY=1" "DISABLE_ERROR_REPORTING=1"
    "CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC=1" "CLAUDE_CODE_DISABLE_TERMINAL_TITLE=1"
    "DISABLE_FEEDBACK_COMMAND=1" "DISABLE_AUTOUPDATER=1")
  "NAME=VALUE entries every CLI process gets, replacing inherited values.")

(defparameter *claude-code-fixed-thinking-models* '("claude-haiku-4-5")
  "Models without adaptive thinking. Every other model is asked for summarized
thinking, since Claude 4.7 and later omit the thinking text by default.")

(defun claude-code--request-environment (model short-lived-p)
  "NAME=VALUE entries for one request of MODEL. SHORT-LIVED-P conversations
(child agents, inference frames) call in bursts and end, so their prompt cache
is written for five minutes at 1.25x instead of the CLI's hour at 2x."
  (append
   (unless (member model *claude-code-fixed-thinking-models* :test #'equal)
     (list (format nil "CLAUDE_CODE_EXTRA_BODY=~A"
                   (argo:json-encode
                    (jobj "thinking" (jobj "type" "adaptive" "display" "summarized"))))))
   (when short-lived-p
     (list "CLAUDE_CODE_PROMPT_CACHE_TTL=5m"))))

(defparameter *claude-code-dropped-prefixes*
  '("ANTHROPIC_" "CLAUDECODE" "CLAUDE_CODE_USE_" "AWS_" "AZURE_" "GOOGLE_" "GCLOUD_"
    "CLOUDSDK_" "VERTEX_")
  "Inherited names starting with these never reach the CLI: API keys and endpoint
 overrides, the nested-session marker, and the Bedrock, Vertex and Foundry
 backend switches with their cloud credentials, any of which would bill API usage
 instead of the subscription.")

(defparameter *claude-code-dropped-suffixes*
  '("_KEY" "_TOKEN" "_SECRET" "_PASSWORD" "_CREDENTIALS")
  "Inherited names ending in these never reach the CLI, except CLAUDE_CODE_*
 ones (the login's CLAUDE_CODE_OAUTH_TOKEN). The CLI runs no tools of its own, so
 other providers' keys and secret-manager tokens (OP_SERVICE_ACCOUNT_TOKEN,
 BWS_ACCESS_TOKEN) have no use there.")

(defun claude-code--default-config-directory-p (value)
  "True when VALUE names the CLI's default ~/.claude. Exporting it as
CLAUDE_CONFIG_DIR makes the CLI look for a different macOS Keychain item, so the
login reads as signed out."
  (let ((given    (ignore-errors (probe-file (uiop:ensure-directory-pathname value))))
        (default  (ignore-errors (probe-file (merge-pathnames ".claude/" (user-homedir-pathname))))))
    (and given default (equal given default))))

(defun claude-code--inherited-p (entry)
  "True when the inherited NAME=VALUE ENTRY may reach the CLI."
  (let* ((split (or (position #\= entry) (length entry)))
         (name  (subseq entry 0 split)))
    (not (or (some (lambda (prefix) (uiop:string-prefix-p prefix name))
                   *claude-code-dropped-prefixes*)
             (and (not (uiop:string-prefix-p "CLAUDE_CODE_" name))
                  (some (lambda (suffix) (uiop:string-suffix-p name suffix))
                        *claude-code-dropped-suffixes*))
             (and (string= name "CLAUDE_CONFIG_DIR")
                  (claude-code--default-config-directory-p
                   (subseq entry (min (1+ split) (length entry)))))))))

(defun claude-code--environment (&key model short-lived-p)
  "The CLI environment: *CLAUDE-CODE-ENVIRONMENT* and the request's entries
over the inherited environment that CLAUDE-CODE--INHERITED-P admits, so requests
use the subscription login and carry no other credentials."
  (flet ((name (entry)
           (subseq entry 0 (or (position #\= entry) (length entry)))))
    (let* ((entries (append *claude-code-environment*
                            (claude-code--request-environment model short-lived-p)))
           (set     (mapcar #'name entries)))
      (append entries
              (remove-if-not (lambda (entry)
                               (and (claude-code--inherited-p entry)
                                    (not (member (name entry) set :test #'string=))))
                             (sb-ext:posix-environ))))))

(defun claude-code--reap-refresh-lock ()
  "Remove the empty .oauth_refresh.lock a CLI that exited mid-refresh left in
the login directory (anthropics/claude-code#95236). Every later request fails
until it is gone. Only a lock past the CLI's 60 s stale window is removed, and
rmdir refuses one with contents."
  (let* ((configured (uiop:getenv "CLAUDE_CONFIG_DIR"))
         (directory  (if (plusp (length configured))
                         (uiop:ensure-directory-pathname configured)
                         (merge-pathnames ".claude/" (user-homedir-pathname))))
         (lock       (namestring (merge-pathnames ".oauth_refresh.lock" directory))))
    (ignore-errors
     (let ((stat (sb-posix:stat lock)))
       (when (and (sb-posix:s-isdir (sb-posix:stat-mode stat))
                  (> (- (sb-posix:time) (sb-posix:stat-mtime stat)) 60))
         (sb-posix:rmdir lock))))))

(defparameter *claude-code-minimum-version* '(2 1 280)
  "Oldest CLI known to keep the tool payload; older ones reply with title JSON.")

(defvar *claude-code-checked-executables* (make-hash-table :test 'equal :synchronized t)
  "Executables whose version was found sufficient.")

(defun claude-code--probe (&rest arguments)
  "Run a CLI check with the same directory and credential filtering as a turn."
  (ensure-directories-exist *claude-code-directory*)
  (uiop:run-program (cons *claude-executable* arguments)
                    :directory *claude-code-directory*
                    :environment (claude-code--environment)
                    :output :string :error-output nil :ignore-error-status t))

(defun claude-code--check-version ()
  "Signal an error once per executable when the CLI is older than
*CLAUDE-CODE-MINIMUM-VERSION*."
  (unless (gethash *claude-executable* *claude-code-checked-executables*)
    (let* ((output  (claude-code--probe "--version"))
           (version (ignore-errors
                     (mapcar #'parse-integer
                             (uiop:split-string (subseq output 0 (position #\Space output))
                                                :separator ".")))))
      (when (and version
                 (minusp (loop for have in version
                               for need in *claude-code-minimum-version*
                               unless (= have need) return (- have need)
                               finally (return 0))))
        (error "Claude Code ~{~A~^.~} at ~A is older than ~{~A~^.~}; update it with `claude update`."
               version *claude-executable* *claude-code-minimum-version*))
      (setf (gethash *claude-executable* *claude-code-checked-executables*) t))))

(defvar *claude-code-max-processes* 4
  "CLI processes (about 250 MB each) running at once across conversations,
child agents and inference frames. Further requests wait for a free slot.")

(defvar *claude-code-process-lock* (sb-thread:make-mutex :name "claude-code processes"))
(defvar *claude-code-process-freed* (sb-thread:make-waitqueue :name "claude-code processes"))
(defvar *claude-code-process-count* 0
  "CLI processes currently holding a slot.")

(defun claude-code--acquire-process-slot ()
  "Wait up to *CLAUDE-CODE-TIMEOUT* seconds for a free CLI process slot."
  (let ((deadline (+ (get-internal-real-time)
                     (* *claude-code-timeout* internal-time-units-per-second))))
    (sb-thread:with-mutex (*claude-code-process-lock*)
      (loop while (>= *claude-code-process-count* *claude-code-max-processes*)
            do (let ((left (/ (- deadline (get-internal-real-time))
                              internal-time-units-per-second)))
                 (unless (plusp left)
                   (error "No Claude Code process slot became free within ~A s: ~A of ~A ~
                           slots busy. Raise ~S to run more CLI processes at once."
                          *claude-code-timeout* *claude-code-process-count*
                          *claude-code-max-processes* '*claude-code-max-processes*))
                 (sb-thread:condition-wait *claude-code-process-freed*
                                           *claude-code-process-lock*
                                           :timeout left)))
      (incf *claude-code-process-count*))))

(defun claude-code--release-process-slot ()
  (sb-thread:with-mutex (*claude-code-process-lock*)
    (setf *claude-code-process-count* (max 0 (1- *claude-code-process-count*)))
    (sb-thread:condition-broadcast *claude-code-process-freed*)))

(defun claude-code--system-text (request)
  "Join the request's system blocks into one prompt."
  (let ((system (gethash "system" request)))
    (cond
      ((stringp system) system)
      ((claude-code--json-vector-p system)
       (format nil "~{~A~^~%~%~}"
               (loop for block across system
                     for text = (gethash "text" block)
                     when (stringp text) collect text)))
      (t ""))))

(defun claude-code--arguments (&key model effort session-id launch resume-uuid system-file)
  "Return the CLI arguments for one request."
  (append
   (list "-p" "--output-format" "stream-json" "--verbose"
         "--input-format" "stream-json" "--include-partial-messages"
         "--model" model "--max-turns" "1" "--tools" ""
         "--setting-sources=" "--strict-mcp-config" "--disable-slash-commands"
         "--mcp-config" (argo:json-encode
                         (jobj "mcpServers"
                               (jobj *claude-code-tool-server*
                                     (jobj "type" "sdk" "name" *claude-code-tool-server*))))
         "--permission-mode" "bypassPermissions")
   (when system-file
     (list "--system-prompt-file" (namestring system-file)))
   (when (member effort *claude-code-efforts* :test #'equal)
     (list "--effort" effort))
   (ecase launch
     (:new    (list "--session-id" session-id))
    ((:replay :resume)
     (append (list "--resume" session-id)
             (when resume-uuid (list "--resume-session-at" resume-uuid)))))))

(defun claude-code--mcp-tools (request)
  "Return the request's tool declarations in MCP tools/list form."
  (let ((tools (gethash "tools" request)))
    (if (claude-code--json-vector-p tools)
        (map 'vector (lambda (tool)
                       (jobj "name"        (gethash "name" tool)
                             "description" (or (gethash "description" tool) "")
                             "inputSchema" (or (gethash "input_schema" tool)
                                               (jobj "type" "object"))))
             tools)
        #())))

(defun claude-code--send (stream object)
  (write-string (argo:json-encode object) stream)
  (terpri stream)
  (finish-output stream))

(defun claude-code--mcp-reply (message tools)
  "Answer one JSON-RPC MESSAGE addressed to the tool server."
  (let ((method (gethash "method" message)))
    (jobj "jsonrpc" "2.0"
          "id"      (or (gethash "id" message) 0)
          "result"
          (cond
            ((equal method "initialize")
             (jobj "protocolVersion" "2025-06-18"
                   "capabilities"    (jobj "tools" (jobj))
                   "serverInfo"      (jobj "name" "autolith" "version" "1")))
            ((equal method "tools/list")
             (jobj "tools" tools))
            ((equal method "tools/call")
             ;; --max-turns 1 ends the process after this; the next request
             ;; rewinds past it and supplies Autolith's real result.
             (jobj "content" (vector (jobj "type" "text"
                                           "text" *claude-code-placeholder*))))
            (t (jobj))))))

(defun claude-code--answer-control (stdin line tools)
  "Answer one control_request LINE from the CLI."
  (let ((request (gethash "request" line)))
    (claude-code--send
     stdin
     (jobj "type" "control_response"
           "response"
           (jobj "subtype"    "success"
                 "request_id" (gethash "request_id" line)
                 "response"
                 (if (equal (gethash "subtype" request) "mcp_message")
                     (jobj "mcp_response"
                           (claude-code--mcp-reply (gethash "message" request) tools))
                     (jobj)))))))


;;;; -- SSE Pump --

(defun claude-code--pipe ()
  "Return a character input stream and output stream joined by an OS pipe."
  (multiple-value-bind (read-fd write-fd) (sb-posix:pipe)
    (values (sb-sys:make-fd-stream read-fd :input t :external-format :utf-8
                                           :buffering :full :auto-close t)
            (sb-sys:make-fd-stream write-fd :output t :external-format :utf-8
                                            :buffering :full :auto-close t))))

(defun claude-code--sse (stream type data)
  (format stream "event: ~A~%data: ~A~%~%" type (argo:json-encode data))
  (finish-output stream))

(defun claude-code--unprefix-tool (event)
  "Remove the MCP prefix from a tool_use block start EVENT."
  (let ((block (gethash "content_block" event)))
    (when (and (hash-table-p block) (equal (gethash "type" block) "tool_use"))
      (let ((name (gethash "name" block)) (prefix (claude-code--tool-prefix)))
        (when (and (stringp name) (uiop:string-prefix-p prefix name))
          (setf (gethash "name" block) (subseq name (length prefix))))))))

(defvar *claude-code-rate-limit* nil
  "The rate_limit_info object of the CLI's latest rate_limit_event.")

(defun claude-code--format-epoch (seconds)
  "Return Unix time SECONDS as local YYYY-MM-DD HH:MM."
  (multiple-value-bind (second minute hour day month year)
      (decode-universal-time (+ (round seconds) 2208988800))
    (declare (ignore second))
    (format nil "~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D" year month day hour minute)))

(defun claude-code--limit-text (info)
  "Describe a used-up plan window from rate_limit_info INFO, or return NIL."
  (when (and (hash-table-p info) (equal (gethash "status" info) "rejected"))
    (let ((reset (gethash "resetsAt" info)))
      (format nil "Claude plan limit reached (~A window)~@[; it resets at ~A~]."
              (or (gethash "rateLimitType" info) "usage")
              (and (realp reset) (claude-code--format-epoch reset))))))

(defun claude-code--failure-text (result &optional rate-limit)
  (let ((limit (claude-code--limit-text rate-limit)))
    (if (hash-table-p result)
        (let ((text   (gethash "result" result))
              (errors (gethash "errors" result)))
          (format nil "~@[~A ~]~A" limit
                  (cond
                    ((and (stringp text) (plusp (length text))) text)
                    ((claude-code--json-vector-p errors) (format nil "~{~A~^; ~}" (coerce errors 'list)))
                    (t (format nil "Claude Code ended with ~A." (gethash "subtype" result))))))
        (or limit "Claude Code exited without a response."))))

(defparameter *claude-code-error-patterns*
  '(("authentication_error"      "not logged in" "please run /login")
    ("billing_error"             "draw from your extra usage")
    ("overloaded_error"          "overloaded" "API Error: 529")
    ("rate_limit_error"          "API Error: 429" "rate_limit_error")
    ("service_unavailable_error" "Connection error" "ECONNRESET" "ECONNREFUSED" "ETIMEDOUT"
                                 "ENOTFOUND" "EAI_AGAIN" "ENETUNREACH" "EHOSTUNREACH"
                                 "socket hang up" "fetch failed" "API Error: 502"
                                 "API Error: 503" "API Error: 504"))
  "Anthropic error types for CLI failure texts containing any of the strings,
first match first. Autolith retries overloaded, rate limit and unavailable errors
with backoff; the others end the turn.")

(defun claude-code--error-type (text rate-limit)
  "The Anthropic error type for a failed run with failure TEXT and the run's
latest rate_limit_info RATE-LIMIT. A used-up plan window is plan_limit_reached,
which no retry within minutes fixes."
  (cond ((claude-code--limit-text rate-limit) "plan_limit_reached")
        ((loop for (type . needles) in *claude-code-error-patterns*
               when (some (lambda (needle) (search needle text :test #'char-equal)) needles)
                 return type))
        (t "api_error")))

(defun claude-code--error-message (type text)
  "TEXT, with what to do about it for error TYPE."
  (cond
    ((equal type "authentication_error")
     "Claude Code is signed out. Run `claude auth login` in the session that starts Autolith.")
    ((equal type "billing_error")
     (format nil "Claude refused this request and would bill it to extra usage, which this ~
                  account cannot draw now. Check the plan and extra-usage settings at ~
                  https://claude.ai/settings/usage. ~A" text))
    (t text)))

(defvar *claude-code-extra-usage* :notify
  "What to do when the CLI reports the account drawing paid extra usage
(isUsingOverage) because a plan window is used up: :allow runs on, :notify warns
once per window, :stop refuses requests until the window resets.")

(defvar *claude-code-extra-usage-notified* nil
  "The resetsAt of the window *CLAUDE-CODE-EXTRA-USAGE* last warned about.")

(defvar *claude-code-rate-limit-time* 0
  "Universal time *CLAUDE-CODE-RATE-LIMIT* was received.")

(defun claude-code--extra-usage-until (info)
  "Unix time until which rate_limit_info INFO shows extra usage being drawn, or
NIL. Without a reset time, five minutes from the report."
  (when (and (hash-table-p info) (eq (gethash "isUsingOverage" info) t))
    (let ((reset (gethash "resetsAt" info)))
      (if (realp reset)
          reset
          (+ (- *claude-code-rate-limit-time* 2208988800) 300)))))

(defun claude-code--observe-extra-usage (info)
  "Warn once per window under :NOTIFY when INFO shows extra usage being drawn."
  (let ((until (claude-code--extra-usage-until info)))
    (when (and until
               (eq *claude-code-extra-usage* :notify)
               (not (eql until *claude-code-extra-usage-notified*)))
      (setf *claude-code-extra-usage-notified* until)
      (warn "Claude subscription is drawing paid extra usage until ~A. Set ~S to :stop ~
             to refuse requests until then."
            (claude-code--format-epoch until) '*claude-code-extra-usage*))))

(defun claude-code--admit-extra-usage ()
  "Refuse a request under :STOP while the latest report shows extra usage."
  (let ((until (claude-code--extra-usage-until *claude-code-rate-limit*)))
    (when (and until
               (eq *claude-code-extra-usage* :stop)
               (> until (- (get-universal-time) 2208988800)))
      (error "Claude subscription is drawing paid extra usage until ~A, and ~S is :stop. ~
              Set it to :allow to continue on extra usage."
             (claude-code--format-epoch until) '*claude-code-extra-usage*))))

(defun claude-code--pump (session process tools writer digests)
  "Relay the CLI's top-level stream events to WRITER as SSE and answer its
control requests. Record SESSION's resume point when the reply completed."
  (let ((stdin     (sb-ext:process-input process))
        (stdout    (sb-ext:process-output process))
        (open-p    t)
        (stopped-p nil)
        (last-uuid nil)
        (message-id nil)
        (pending-id nil)
        (held       '())
        (visible-p  nil)
        (result    nil)
        (rate-limit nil)
        (timer     (sb-ext:make-timer (lambda () (ignore-errors (sb-ext:process-kill process 9)))
                                      :name "claude-code timeout" :thread t)))
    (labels ((emit (type data)
               (when open-p
                 (handler-case (claude-code--sse writer type data)
                   (error () (setf open-p nil)))))
             (close-writer ()
               (when open-p
                 (setf open-p nil)
                 (ignore-errors (close writer)))))
      (sb-ext:schedule-timer timer *claude-code-timeout*)
      (unwind-protect
           (loop for raw = (read-line stdout nil)
                 while raw
                 do (let ((line (ignore-errors (argo:json-decode raw))))
                      (when (hash-table-p line)
                        (let ((type      (gethash "type" line))
                              (top-level (not (stringp (gethash "parent_tool_use_id" line)))))
                          (cond
                            ((equal type "control_request")
                             (claude-code--answer-control stdin line tools))
                            ((and (equal type "stream_event") top-level (not stopped-p))
                             ;; A reply holding only thinking is retried by the CLI
                             ;; within the same run. Its events are held back until a
                             ;; visible block starts and dropped if none does, so
                             ;; Autolith receives the retried reply instead.
                             (let* ((event      (gethash "event" line))
                                    (event-type (gethash "type" event)))
                               (when (equal event-type "message_start")
                                 (setf held '() visible-p nil
                                       pending-id (gethash "id" (gethash "message" event))))
                               (when (and (equal event-type "content_block_start")
                                          (not visible-p)
                                          (not (member (gethash "type" (gethash "content_block" event))
                                                       '("thinking" "redacted_thinking")
                                                       :test #'equal)))
                                 (setf visible-p  t
                                       message-id pending-id)
                                 (dolist (held-event (reverse held))
                                   (emit (car held-event) (cdr held-event)))
                                 (setf held '()))
                               (when (equal event-type "content_block_start")
                                 (claude-code--unprefix-tool event))
                               (if visible-p
                                   (emit event-type event)
                                   (push (cons event-type event) held))
                               (when (equal event-type "message_stop")
                                 (if visible-p
                                     (progn (setf stopped-p t)
                                            (close-writer))
                                     (setf held '())))))
                            ((and (equal type "assistant") top-level
                                  (equal (gethash "id" (gethash "message" line)) message-id))
                             ;; The final entry of the relayed reply is where the next
                             ;; request resumes. Later messages from an in-run retry
                             ;; never reached Autolith.
                             (setf last-uuid (gethash "uuid" line)))
                            ((equal type "rate_limit_event")
                             (setf rate-limit                    (gethash "rate_limit_info" line)
                                   *claude-code-rate-limit*      rate-limit
                                   *claude-code-rate-limit-time* (get-universal-time))
                             (claude-code--observe-extra-usage rate-limit))
                            ((equal type "result")
                             (setf result line)
                             (return)))))))
        (sb-ext:unschedule-timer timer)
        (unless stopped-p
          (let* ((text      (claude-code--failure-text result rate-limit))
                 (type      (claude-code--error-type text rate-limit)))
            (emit "error" (jobj "type" "error"
                                "error" (jobj "type" type
                                              "message" (claude-code--error-message type text))))))
        (close-writer)
        (ignore-errors (close stdin))
        (unwind-protect (sb-ext:process-wait process)
          (claude-code--release-process-slot))
        (ignore-errors (claude-code--drop-placeholders (claude-code-session-id session)))
        (ignore-errors (close stdout))
        (when (and stopped-p last-uuid result
                   (member (gethash "subtype" result) '("success" "error_max_turns")
                           :test #'equal))
          (setf (claude-code-session-resume-uuid session) last-uuid
                (claude-code-session-digests session)     digests)
          (handler-case (claude-code--record-announcements session)
            (error (condition)
              (warn "claude-code: announcements not recorded: ~A" condition))))))))


;;;; -- Pruning --
;;;;
;;;; Every Autolith conversation and inference frame gets its own CLI session,
;;;; so transcripts, system prompt files and announcement records pile up.
;;;; Their prompt cache lives one hour; after a few days they only cost disk.

(defvar *claude-code-retention-days* 3
  "Days an untouched CLI transcript, system prompt or announcement record is kept.")

(defvar *claude-code-last-prune* 0
  "Universal time of the last pruning pass.")

(defun claude-code-prune (&key (days *claude-code-retention-days*))
  "Delete CLI state untouched for DAYS days, except files of live sessions.
Return the number of files deleted."
  (let ((cutoff (- (get-universal-time) (* days 86400)))
        (live   (make-hash-table :test 'equal))
        (count  0))
    (maphash (lambda (conversation session)
               (setf (gethash (claude-code-session-id session) live) t
                     (gethash conversation live) t))
             *claude-code-sessions*)
    (dolist (pattern (list (merge-pathnames "*.jsonl" (claude-code--project-directory
                                                       *claude-code-directory*))
                           (merge-pathnames "*.system.txt" *claude-code-directory*)
                           (merge-pathnames "announcements/*.json" *claude-code-directory*))
             count)
      (dolist (path (directory pattern))
        (let ((key (pathname-name path)))
          ;; "ID.system.txt" parses as name "ID.system".
          (when (uiop:string-suffix-p key ".system")
            (setf key (subseq key 0 (- (length key) 7))))
          (when (and (not (gethash key live))
                     (< (or (file-write-date path) cutoff) cutoff))
            (when (ignore-errors (delete-file path))
              (incf count))))))))

(defun claude-code--maybe-prune ()
  "Prune in the background at most every six hours."
  (when (> (- (get-universal-time) *claude-code-last-prune*) (* 6 3600))
    (setf *claude-code-last-prune* (get-universal-time))
    (sb-thread:make-thread (lambda () (ignore-errors (claude-code-prune)))
                           :name "claude-code prune")))


;;;; -- Request --

(defun claude-code--log-rejected-request (request conversation-id)
  "Append the shape of REQUEST and the calling backtrace to the rejection log."
  (let ((path (merge-pathnames "rejected-requests.log" *claude-code-directory*)))
    (ensure-directories-exist path)
    (with-open-file (out path :direction :output :if-exists :append
                              :if-does-not-exist :create :external-format :utf-8)
      (let ((*print-length* 40) (*print-level* 4))
        (format out "~&=== ~A conversation ~A model ~A suffix ~A~%roles (last 6): ~S~%"
                (get-universal-time) conversation-id (gethash "model" request)
                (gethash *claude-code-suffix-key* request)
                (let ((roles (map 'list (lambda (m) (gethash "role" m))
                                  (gethash "messages" request))))
                  (last roles 6)))
        (sb-debug:print-backtrace :stream out :count 60)
        (terpri out)))))

(defparameter *claude-code-foreign-model-prefixes*
  '("gpt" "chatgpt" "gemini" "grok" "llama" "mistral" "qwen" "deepseek" "kimi" "glm")
  "Model id prefixes of other vendors, refused before a CLI process starts.")

(defun claude-code--foreign-model-p (model)
  "True when MODEL is clearly another vendor's id (gpt-5.1, o3, vendor/name).
The CLI would send it upstream on the subscription login and get a 404 on every
retry. Ids containing claude, aliases and unknown names pass."
  (and (stringp model)
       (not (search "claude" model :test #'char-equal))
       (let ((id (string-downcase model)))
         (or (find #\/ id)
             (some (lambda (prefix) (uiop:string-prefix-p prefix id))
                   *claude-code-foreign-model-prefixes*)
             (and (> (length id) 1)
                  (char= (char id 0) #\o)
                  (digit-char-p (char id 1)))))))

(defun claude-code-open-stream (request conversation-id &key effort short-lived-p)
  "Run REQUEST through the CLI and return an SSE character stream."
  (let* ((messages (gethash "messages" request))
         (count    (length messages)))
    (unless (and (plusp count)
                 (equal (gethash "role" (aref messages (1- count))) "user"))
      (ignore-errors (claude-code--log-rejected-request request conversation-id))
      (error "Claude Code requests must end with a user message (logged in ~A)."
             (merge-pathnames "rejected-requests.log" *claude-code-directory*)))
    (when (claude-code--foreign-model-p (gethash "model" request))
      (error "~A is not a Claude model; the claude-code provider serves only Claude."
             (gethash "model" request)))
    (claude-code--admit-extra-usage)
    (let ((previous (gethash conversation-id *claude-code-sessions*)))
      (when previous
        (claude-code--await previous))
      (let* ((model    (gethash "model" request))
             (digests  (claude-code--digests
                        messages (or (gethash *claude-code-suffix-key* request) 0)))
             (live     (claude-code--continuation previous messages digests))
             (session  (if live previous (make-claude-code-session :conversation conversation-id)))
             (resume   (claude-code-session-resume-uuid session))
             (launch   (cond (live :resume) ((> count 1) :replay) (t :new)))
             (id       (claude-code-session-id session))
             (system   (claude-code--system-text request))
             (system-file
               (when (plusp (length system))
                 (merge-pathnames (format nil "~A.system.txt" id) *claude-code-directory*))))
        (ensure-directories-exist *claude-code-directory*)
        (unless live
          (claude-code--maybe-prune))
        (when system-file
          (with-open-file (out system-file :direction :output :if-exists :supersede
                                           :external-format :utf-8)
            (write-string system out)))
        (when (eq launch :replay)
          ;; Resuming at the transcript's last entry keeps the CLI from
          ;; answering a final tool_use with an "interrupted" result before
          ;; Autolith's real results arrive.
          (setf resume (nth-value 1 (claude-code--write-transcript
                                     id model (subseq messages 0 (1- count))
                                     (claude-code--stored-announcements
                                      conversation-id digests (1- count))))))
        (setf (claude-code-session-resume-uuid session) nil
              (gethash conversation-id *claude-code-sessions*) session)
        (claude-code--reap-refresh-lock)
        (claude-code--check-version)
        (claude-code--acquire-process-slot)
        (let ((process nil) (started nil))
          (unwind-protect
               (let ((tools (claude-code--mcp-tools request)))
                 (setf process (sb-ext:run-program
                                *claude-executable*
                                (claude-code--arguments :model model :effort effort
                                                        :session-id id :launch launch
                                                        :resume-uuid resume
                                                        :system-file system-file)
                                :wait nil :input :stream :output :stream :error nil
                                :external-format :utf-8
                                :directory (namestring *claude-code-directory*)
                                :environment (claude-code--environment
                                              :model model :short-lived-p short-lived-p)))
                 (let ((stdin (sb-ext:process-input process)))
                   (claude-code--send stdin
                                      (jobj "type" "control_request"
                                            "request_id" (format nil "init-~A" (uuid4))
                                            "request" (jobj "subtype" "initialize"
                                                            "hooks" (jobj)
                                                            "sdkMcpServers"
                                                            (vector *claude-code-tool-server*))))
                   (claude-code--send stdin
                                      (jobj "type" "user"
                                            "message" (jobj "role" "user"
                                                            "content" (claude-code--copy
                                                                       (gethash "content"
                                                                                (aref messages (1- count)))))
                                            "parent_tool_use_id" :null)))
                 (multiple-value-bind (reader writer) (claude-code--pipe)
                   (setf (claude-code-session-thread session)
                         (sb-thread:make-thread
                          (lambda () (claude-code--pump session process tools writer digests))
                          :name (format nil "claude-code ~A" conversation-id))
                         started t)
                   reader))
            ;; The pump releases the slot; before it runs, release it here.
            (unless started
              (when process
                (ignore-errors (sb-ext:process-kill process 9)))
              (claude-code--release-process-slot))))))))


;;;; -- Provider --

(defclass claude-code-credential-source (rfc:credential-source)
  ()
  (:documentation "A placeholder credential: the CLI holds the Claude login."))

(defmethod rfc:credential-source-label ((source claude-code-credential-source))
  "Claude Code")

(defmethod rfc:credential-source-pathname ((source claude-code-credential-source))
  (merge-pathnames ".claude/" (user-homedir-pathname)))

(defmethod rfc:credential-source-load ((source claude-code-credential-source))
  ;; Autolith redacts credential values from tool traffic, so both must be
  ;; strings that never occur in ordinary text.
  (make-instance 'rfc:oauth-credentials
                 :access-token  "x-claude-code-local-5d81b0c4"
                 :refresh-token nil
                 :id-token      nil
                 :account-id    "x-claude-code-account-5d81b0c4"
                 :expires-at    nil
                 :source-path   (rfc:credential-source-pathname source)))

(defmethod rfc:credential-source-save ((source claude-code-credential-source) credentials)
  (declare (ignore credentials))
  nil)

(defclass claude-code-credential-manager (al::credential-manager rfc:static-credential-manager)
  ()
  (:documentation "A never-refreshing placeholder credential manager."))

(defmethod al::credential-manager-provider-label ((manager claude-code-credential-manager))
  "Claude Code")

(defclass claude-code-provider (al::anthropic-api-key-provider)
  ()
  (:documentation "Claude Messages through the Claude Code CLI on a Claude subscription."))

(defmethod llm:provider-account-label ((provider claude-code-provider))
  "Claude subscription (Claude Code)")

(defmethod al::provider-model-price ((provider claude-code-provider) configuration &key usage)
  "Subscription usage has no per-token price."
  (declare (ignore configuration usage))
  (llm:make-model-price :input 0 :cache-read 0 :cache-write 0 :output 0
                        :source "Claude subscription via Claude Code"))

(defmethod al::provider-prompt-cache-lifetime ((provider claude-code-provider))
  "Claude Code writes its prompt cache with a one-hour lifetime."
  3600)

(defmethod llm::provider-request-object :around
    ((provider claude-code-provider) (projection llm:wire-request) (tools vector)
     &rest arguments &key &allow-other-keys)
  "Append per-request context as final text blocks and count them, so session
continuity can ignore context that the next request omits."
  (let ((texts (remove-if-not (lambda (text) (and (stringp text) (plusp (length text))))
                              (llm:wire-request-suffix projection))))
    (if (null texts)
        (call-next-method)
        (multiple-value-bind (request volatile)
            (apply #'call-next-method provider (meridian--without-suffix projection)
                   tools arguments)
          (let* ((messages (gethash "messages" request))
                 (final    (and (plusp (length messages))
                                (aref messages (1- (length messages))))))
            (if (and final (equal (gethash "role" final) "user"))
                (progn
                  (setf (gethash "content" final)
                        (concatenate 'vector
                                     (claude-code--blocks (gethash "content" final))
                                     (map 'vector (lambda (text) (jobj "type" "text" "text" text))
                                          texts))
                        (gethash *claude-code-suffix-key* request) (length texts))
                  (values request (max volatile 1)))
                (call-next-method)))))))

(defun claude-code--short-lived-p (conversation configuration)
  "True for a child agent's conversation or an inference frame's trace."
  (or (al::conversation-parent-identifier conversation)
      (let ((path (al::conversation-pathname conversation)))
        (and path
             (uiop:subpathp path (al::configuration-inference-root configuration))
             t))))

(defmethod al::provider-open-response-stream
    ((provider claude-code-provider) (request hash-table) &key credentials conversation)
  "Run REQUEST through the Claude Code CLI and return its SSE stream."
  (declare (ignore credentials))
  (let* ((configuration (llm:provider-configuration provider))
         (effort        (setinka:config :reasoning-effort configuration)))
    (values (claude-code-open-stream
             request (al::conversation-identifier conversation)
             :effort        (and (stringp effort) effort)
             :short-lived-p (ignore-errors (claude-code--short-lived-p conversation configuration)))
            200
            (make-hash-table :test 'equal))))

(defun claude-code-provider-create (configuration &key reasoning-summaries-p)
  "Registration factory: create a Claude Code provider for CONFIGURATION."
  (declare (ignore reasoning-summaries-p))
  (let ((source (make-instance 'claude-code-credential-source)))
    (make-instance 'claude-code-provider
                   :configuration      configuration
                   :credential-manager (make-instance 'claude-code-credential-manager
                                                      :primary-source   source
                                                      :bootstrap-source source)
                   :session-id         (al::make-identifier))))

(defun claude-code-authenticate (provider &key stream open-browser-p)
  "Check the CLI login in the request environment without printing account data."
  (declare (ignore provider open-browser-p))
  (multiple-value-bind (output stderr status)
      (claude-code--probe "--setting-sources=" "auth" "status" "--json")
    (declare (ignore stderr))
    ;; The status JSON can include email and organization identifiers.
    (let ((info (ignore-errors (argo:json-decode output))))
      (unless (and (zerop status) (hash-table-p info)
                   (eq (gethash "loggedIn" info) t))
        (error 'al::authentication-error
               :message (if (and (hash-table-p info)
                                 (argo:json-false-p (gethash "loggedIn" info)))
                            (claude-code--error-message "authentication_error" "")
                            "Could not verify Claude Code login. Check `claude auth status`."))))
    (format (or stream *standard-output*) "~&Claude Code is signed in.~%")
    "claude-code"))

(defparameter *claude-code-fallback-models*
  (let ((efforts '("low" "medium" "high" "xhigh" "max")))
    (loop for (name window model-efforts)
            in '(("claude-opus-5-6"   1000000) ("claude-opus-5-5"   1000000)
                 ("claude-opus-5"     1000000) ("claude-opus-4-8"   1000000)
                 ("claude-opus-4-7"   1000000)
                 ("claude-opus-4-6"   1000000 ("low" "medium" "high" "max"))
                 ("claude-sonnet-5-6" 1000000) ("claude-sonnet-5-5" 1000000)
                 ("claude-sonnet-5"   1000000)
                 ("claude-fable-5-2"  1000000) ("claude-fable-5-1"  1000000)
                 ("claude-fable-5"    1000000)
                 ("claude-haiku-5-5"  1000000) ("claude-haiku-4-5"  200000))
          collect (list :name name :context-window window
                        :reasoning-efforts (or model-efforts efforts))))
  "Models offered when the CLI cannot be asked, from the initialize response of
CLI 2.1.358 on 2026-12-26.")

(defparameter *claude-code-context-windows* '(("claude-haiku-4-5" . 200000))
  "Context windows of models below 1M tokens. The initialize response names no
windows.")

(defparameter *claude-code-model-families* '("opus" "sonnet" "fable" "haiku")
  "Picker order of model families; other families follow.")

(defparameter *claude-code-discovery-unset*
  '("CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC" "DISABLE_TELEMETRY")
  "Entries of *CLAUDE-CODE-ENVIRONMENT* left out of the model probe. With either
set, the CLI lists only its five aliases instead of the account's models.")

(defun claude-code--initialize-response (&key (timeout 20))
  "Ask the CLI for its initialize control response, which lists the account's
models without any inference. Return the decoded response, or NIL after
TIMEOUT seconds."
  (ensure-directories-exist *claude-code-directory*)
  (let* ((process (sb-ext:run-program
                   *claude-executable*
                   '("-p" "--input-format" "stream-json" "--output-format" "stream-json"
                     "--verbose" "--setting-sources=")
                   :directory   (namestring *claude-code-directory*)
                   :environment (remove-if (lambda (entry)
                                             (member (subseq entry 0 (or (position #\= entry)
                                                                         (length entry)))
                                                     *claude-code-discovery-unset*
                                                     :test #'string=))
                                           (claude-code--environment))
                   :input :stream :output :stream :error nil :wait nil))
         (output  (sb-ext:process-output process))
         (reader  (sb-thread:make-thread
                   (lambda ()
                     (loop for line = (read-line output nil)
                           while line
                           do (let ((message (ignore-errors (argo:json-decode line))))
                                (when (and (hash-table-p message)
                                           (equal (gethash "type" message) "control_response"))
                                  (return (gethash "response" (gethash "response" message)))))))
                   :name "claude-code initialize")))
    (unwind-protect
         (let ((input (sb-ext:process-input process)))
           (write-line (argo:json-encode
                        (jobj "type" "control_request" "request_id" "models"
                              "request" (jobj "subtype" "initialize")))
                       input)
           (finish-output input)
           (sb-thread:join-thread reader :timeout timeout :default nil))
      ;; Ending the process also ends a reader still waiting for output.
      (ignore-errors (sb-ext:process-kill process 15))
      (ignore-errors (sb-ext:process-wait process))
      (ignore-errors (sb-ext:process-close process)))))

(defun claude-code--model-entry (model)
  "Model metadata for one entry of the initialize response's model list, or NIL
for the default entry and entries naming no Claude model. Aliases such as opus
give their resolved model, and a date suffix is dropped."
  (let ((name (gethash "resolvedModel" model)))
    (when (and (stringp name) (uiop:string-prefix-p "claude-" name)
               (not (equal (gethash "value" model) "default")))
      (let* ((dated   (let ((start (- (length name) 9)))
                        (and (plusp start)
                             (char= (char name start) #\-)
                             (every #'digit-char-p (subseq name (1+ start)))
                             start)))
             (name    (if dated (subseq name 0 dated) name))
             ;; Models without effort levels (Haiku 4.5) still take the usual
             ;; choices; the CLI ignores them there.
             (efforts (or (and (eq (gethash "supportsEffort" model) t)
                               (coerce (gethash "supportedEffortLevels" model) 'list))
                          *claude-code-efforts*)))
        (list :name              name
              :description       (gethash "displayName" model)
              :context-window    (or (cdr (assoc name *claude-code-context-windows*
                                                 :test #'string=))
                                     1000000)
              :reasoning-efforts efforts)))))

(defun claude-code--model< (a b)
  "Picker order: by family, then newest version first."
  (flet ((rank (name)
           (or (position-if (lambda (family) (search (format nil "-~A-" family) name))
                            *claude-code-model-families*)
               (length *claude-code-model-families*))))
    (let ((a (getf a :name)) (b (getf b :name)))
      (if (= (rank a) (rank b))
          (string> a b)
          (< (rank a) (rank b))))))

(defun claude-code-discover-models ()
  "The models the CLI offers this login, including models granted per
organization such as Mythos, or NIL when the CLI cannot be asked."
  (let ((response (ignore-errors (claude-code--initialize-response))))
    (when (hash-table-p response)
      (sort (remove-duplicates
             (remove nil (map 'list #'claude-code--model-entry
                              (or (gethash "models" response) #())))
             :key (lambda (entry) (getf entry :name)) :test #'string= :from-end t)
            #'claude-code--model<))))

(defparameter *claude-code-models*
  (or (claude-code-discover-models) *claude-code-fallback-models*)
  "Models registered for claude-code: the CLI's list when the system loads,
otherwise *CLAUDE-CODE-FALLBACK-MODELS*.")

(al::register-provider
 "claude-code"
 :description   "Claude subscription through the Claude Code CLI"
 :family        :anthropic
 :protocol      :messages
 :endpoint      (concatenate 'string "file://" *claude-executable*)
 :models        *claude-code-models*
 :factory       #'claude-code-provider-create
 :authenticator #'claude-code-authenticate)
