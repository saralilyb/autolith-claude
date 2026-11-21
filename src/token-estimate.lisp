;;;; Local token estimates for Claude subscription providers.
;;;;
;;;; Autolith estimates text it has no measured usage for at four characters
;;;; per token. The Claude 5.5 tokenizer packs fewer characters per token, so
;;;; for these providers the character counts are scaled by 4 divided by
;;;; *CLAUDE-CHARACTERS-PER-TOKEN*.
;;;;
;;;; Every count goes through AL::PROVIDER-CONTEXT--REQUEST-CHARACTERS with
;;;; the provider it is for, or NIL before one is chosen. Estimates, the
;;;; encoded request size and the measured sample's temporary characters are
;;;; therefore all scaled alike.

(in-package #:autolith-claude)

(defparameter *claude-characters-per-token* 2.8
  "Measured on claude-opus-5-5, 2026-11-13: this conversation's prompt at 2.5
and later 3.2, Lisp source at 3.1, generated prose at 2.4. Erring low makes
Autolith compact early instead of sending an oversized request.")

(defparameter *claude-provider-names* '("claude-code" "meridian"))

(defun claude-provider-p (provider)
  (typep provider '(or claude-code-provider meridian-provider)))

(defun claude-configuration-p ()
  (let ((application al::*active-application*))
    (and application
         (member (al::config :model-provider (al::application-configuration application))
                 *claude-provider-names* :test #'equal))))

(defun scaled-request-characters (counter provider value)
  "Call COUNTER, scaling its character count when PROVIDER is a Claude provider,
or when PROVIDER is NIL and the active configuration selects one."
  (multiple-value-bind (characters flag) (funcall counter provider value)
    (if (if provider (claude-provider-p provider) (claude-configuration-p))
        (values (ceiling (* characters 4) *claude-characters-per-token*) flag)
        (values characters flag))))

(defparameter *token-estimate-hooks*
  '((al::provider-context--request-characters scaled-request-characters))
  "Autolith functions encapsulated as CLAUDE-TOKENS, with their wrappers.")

(defun install-token-estimate ()
  "Encapsulate Autolith's character counter; warn when its name has changed.
Reinstalls on reload, and removes wrappers left by earlier versions."
  (dolist (name '(al::context-estimate-known-tokens
                  al::provider-context--request-characters))
    (when (and (fboundp name) (sb-int:encapsulated-p name 'claude-tokens))
      (sb-int:unencapsulate name 'claude-tokens)))
  (loop for (name wrapper) in *token-estimate-hooks*
        do (if (fboundp name)
               (sb-int:encapsulate name 'claude-tokens
                                   (lambda (counter &rest arguments)
                                     (apply wrapper counter arguments)))
               (warn "autolith-claude: ~S is gone; token estimates are unscaled." name))))

(install-token-estimate)
