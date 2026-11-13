;;;; Local token estimates for Claude subscription providers.
;;;;
;;;; Autolith estimates text it has no measured usage for at four characters
;;;; per token. The Claude 5.5 tokenizer packs fewer characters per token, so
;;;; for these providers the character counts are scaled by 4 divided by
;;;; *CLAUDE-CHARACTERS-PER-TOKEN*.

(in-package #:autolith-claude)

(defparameter *claude-characters-per-token* 2.8
  "Measured on claude-opus-5-5, 2026-11-13: this conversation's prompt at 2.5
and later 3.2, Lisp source at 3.1, generated prose at 2.4. Erring low makes
Autolith compact early instead of sending an oversized request.")

(defparameter *claude-provider-names* '("claude-code" "meridian"))

(defvar *scale-characters-p* nil
  "True while estimating for a Claude subscription provider.")

(defvar *counting-p* nil
  "True inside a scaled count, so recursive counter calls stay unscaled.")

(defun claude-provider-p (provider)
  (typep provider '(or claude-code-provider meridian-provider)))

(defun claude-configuration-p ()
  (let ((application al::*active-application*))
    (and application
         (member (al::config :model-provider (al::application-configuration application))
                 *claude-provider-names* :test #'equal))))

(defun scaled-count (counter &rest arguments)
  "Call COUNTER, scaling its character count at the outermost scaled call."
  (if (or *counting-p* (not *scale-characters-p*))
      (apply counter arguments)
      (let ((*counting-p* t))
        (multiple-value-bind (characters flag) (apply counter arguments)
          (values (ceiling (* characters 4) *claude-characters-per-token*) flag)))))

(defun estimate-for-provider (estimator &rest arguments)
  "Run the known-tokens ESTIMATOR, scaling when it estimates for a Claude provider."
  (let ((provider (getf (cddr arguments) :provider)))
    (let ((*scale-characters-p* (if provider
                                    (claude-provider-p provider)
                                    (claude-configuration-p))))
      (apply estimator arguments))))

(defmethod al::provider-request-input-token-estimate :around
    ((provider claude-code-provider) request)
  (declare (ignore request))
  (let ((*scale-characters-p* t)) (call-next-method)))

(defmethod al::provider-request-input-token-estimate :around
    ((provider meridian-provider) request)
  (declare (ignore request))
  (let ((*scale-characters-p* t)) (call-next-method)))

(defun install-token-estimate ()
  "Encapsulate Autolith's character counters; warn when a name has changed."
  (loop for (name function) in '((al::provider-context--request-characters scaled-count)
                                 (al::context--known-value-character-count scaled-count)
                                 (al::context-estimate-known-tokens estimate-for-provider))
        do (cond ((not (fboundp name))
                  (warn "autolith-claude: ~S is gone; token estimates are unscaled." name))
                 ((not (sb-int:encapsulated-p name 'claude-tokens))
                  (sb-int:encapsulate name 'claude-tokens (symbol-function function))))))

(install-token-estimate)
