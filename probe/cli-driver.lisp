;;;; Exploratory driver for the claude CLI stream-json control protocol.
;;;; Not part of the system; load by hand while designing path B.

(in-package #:cl-user)

(defun jo (&rest kv)
  (apply #'cl-llm-provider-api::json-object kv))

(defparameter *claude* "/home/user/.local/bin/claude")

(defun claude-environment ()
  (remove-if (lambda (s)
               (or (uiop:string-prefix-p "ANTHROPIC_" s)
                   (uiop:string-prefix-p "CLAUDECODE" s)))
             (sb-ext:posix-environ)))

(defun mcp-reply (message tools on-tool-call)
  "Answer one JSON-RPC MESSAGE for the in-process MCP server."
  (let ((method (argo:json-get message "method"))
        (id     (argo:json-get message "id")))
    (jo "jsonrpc" "2.0"
        "id" (or id 0)
        "result"
        (cond
          ((equal method "initialize")
           (jo "protocolVersion" "2025-06-18"
               "capabilities" (jo "tools" (jo))
               "serverInfo" (jo "name" "al" "version" "0.1")))
          ((equal method "tools/list")
           (jo "tools" (coerce tools 'vector)))
          ((equal method "tools/call")
           (funcall on-tool-call (argo:json-get message "params")))
          (t (jo))))))

(defun claude-session (args messages &key (timeout 120) tools on-tool-call
                                          (hooks (jo)) on-hook)
  "Run claude with stream-json IO, answer control requests, return decoded lines."
  (let* ((process (sb-ext:run-program *claude* args
                                      :wait nil :input :stream :output :stream
                                      :error nil :directory "/tmp/"
                                      :environment (claude-environment)))
         (in       (sb-ext:process-input process))
         (out      (sb-ext:process-output process))
         (lines    '())
         (deadline (+ (get-universal-time) timeout)))
    (labels ((send (object)
               (write-string (argo:json-encode object) in)
               (terpri in)
               (finish-output in))
             (reply (id response)
               (send (jo "type" "control_response"
                         "response" (jo "subtype" "success"
                                        "request_id" id
                                        "response" response))))
             (handle (line)
               (let ((request (argo:json-get line "request"))
                     (id      (argo:json-get line "request_id")))
                 (let ((subtype (argo:json-get request "subtype")))
                   (cond
                     ((equal subtype "mcp_message")
                      (reply id (jo "mcp_response"
                                    (mcp-reply (argo:json-get request "message")
                                               tools on-tool-call))))
                     ((and (equal subtype "hook_callback") on-hook)
                      (reply id (funcall on-hook request)))
                     (t (reply id (jo))))))))
      (send (jo "type" "control_request"
                "request_id" "init-1"
                "request" (jo "subtype" "initialize"
                              "hooks" hooks
                              "sdkMcpServers" (if tools (vector "al") (vector)))))
      (dolist (message messages)
        (send message))
      (unwind-protect
           (loop for raw = (read-line out nil)
                 while raw
                 do (let ((line (or (ignore-errors (argo:json-decode raw)) raw)))
                      (push line lines)
                      (when (hash-table-p line)
                        (let ((type (argo:json-get line "type")))
                          (cond
                            ((equal type "control_request") (handle line))
                            ((equal type "result") (return))))))
                 until (> (get-universal-time) deadline))
        (ignore-errors (close in))
        (ignore-errors (sb-ext:process-kill process 15))
        (sb-ext:process-wait process))
      (nreverse lines))))

(defun summarize (lines)
  "Compact view of decoded stream-json LINES."
  (loop for line in lines
        when (hash-table-p line)
          collect
          (let ((type (gethash "type" line)))
            (cond
              ((equal type "stream_event")
               (let* ((event (gethash "event" line))
                      (block (gethash "content_block" event))
                      (delta (gethash "delta" event)))
                 (list :event (gethash "type" event)
                       (and block (list (gethash "type" block) (gethash "name" block)))
                       (and delta (or (gethash "text" delta)
                                      (gethash "partial_json" delta)
                                      (gethash "stop_reason" delta))))))
              ((member type '("assistant" "user") :test #'equal)
               (list type (gethash "uuid" line)
                     (argo:json-encode (gethash "content" (gethash "message" line)))))
              ((equal type "result")
               (list :result (gethash "subtype" line) (gethash "session_id" line)
                     (gethash "num_turns" line) (argo:json-encode (gethash "usage" line))))
              ((equal type "control_request")
               (let ((request (gethash "request" line)))
                 (list :control (gethash "subtype" request)
                       (let ((m (gethash "message" request)))
                         (and m (gethash "method" m))))))
              (t (list type (gethash "subtype" line)))))))

(defparameter *read-tool*
  (jo "name" "read_file"
      "description" "Read a file"
      "inputSchema" (jo "type" "object"
                        "properties" (jo "path" (jo "type" "string"))
                        "required" (vector "path"))))

(defun base-args (model &rest more)
  (append (list "-p" "--output-format" "stream-json" "--verbose"
                "--input-format" "stream-json" "--include-partial-messages"
                "--model" model "--tools" "" "--setting-sources="
                "--strict-mcp-config"
                "--mcp-config" "{\"mcpServers\":{\"al\":{\"type\":\"sdk\",\"name\":\"al\"}}}"
                "--permission-mode" "bypassPermissions")
          more))

(defun user-message (content)
  (jo "type" "user"
      "message" (jo "role" "user" "content" content)
      "parent_tool_use_id" :null))

(defun uuid4 ()
  "Return a random RFC 4122 version 4 UUID string."
  (let ((bytes (make-array 16 :element-type '(unsigned-byte 8))))
    (with-open-file (random "/dev/urandom" :element-type '(unsigned-byte 8))
      (read-sequence bytes random))
    (setf (aref bytes 6) (logior #x40 (logand (aref bytes 6) #x0f))
          (aref bytes 8) (logior #x80 (logand (aref bytes 8) #x3f)))
    (format nil "~(~{~2,'0x~}-~{~2,'0x~}-~{~2,'0x~}-~{~2,'0x~}-~{~2,'0x~}~)"
            (coerce (subseq bytes 0 4) 'list) (coerce (subseq bytes 4 6) 'list)
            (coerce (subseq bytes 6 8) 'list) (coerce (subseq bytes 8 10) 'list)
            (coerce (subseq bytes 10 16) 'list))))
