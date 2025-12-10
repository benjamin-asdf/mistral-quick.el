;;; mistral-quick.el --- Make a Mistral chat api call with your current buffer  -*- lexical-binding: t; -*-

;; Author: Benjamin Janos Schwerdter
;; Version: 0.1.0
;; Keywords: comm, processes, tools

;;; Commentary:

;; Take the current buffer and put it into a Mistral API call.
;; Streams the response into a new buffer.

;;; Code:

(require 'json)
(require 'subr-x)

(defcustom mistral-quick-api-key (lambda () (getenv "MISTRAL_API_KEY"))
  "Function to get API key for Mistral, called without arguments.
Returns the API key string."
  :type 'function
  :group 'mistral-quick)

(defcustom mistral-quick-model
  "ministral-3b-2512"
  ;; "mistral-large-latest"
  "Default model for Mistral chat."
  :type 'string
  :group 'mistral-quick)

;; Buffer local variable to store the partial JSON chunk from the stream
(defvar-local mistral-quick--partial-chunk "")

(defun mistral-quick--process-filter (proc string)
  "Process filter for Mistral API response.
PROC is the process, STRING is the output."
  (when (buffer-live-p (process-buffer proc))
    (with-current-buffer (process-buffer proc)
      (let ((moving (= (point) (process-mark proc)))
            (lines (split-string string "\n")))
        (save-excursion
          (goto-char (process-mark proc))
          (dolist (line lines)
            (unless (string-empty-p (string-trim line))
              (let ((text-to-process (concat mistral-quick--partial-chunk line)))
                (setq mistral-quick--partial-chunk "")
                (if (string-prefix-p "data: " text-to-process)
                    (let ((data-str (string-trim (substring text-to-process 6))))
                      (unless (string= data-str "[DONE]")
                        (condition-case nil
                            (let* ((json (json-read-from-string data-str))
                                   (choices (alist-get 'choices json))
                                   (delta (alist-get 'delta (aref choices 0)))
                                   (content (alist-get 'content delta)))
                              (when content
                                (goto-char (point-max))
                                (insert content)))
                          (error
                           ;; If JSON parsing fails, it might be incomplete.
                           ;; Store it for the next chunk?
                           ;; For now, simplistic approach: if it fails, maybe it was a partial line.
                           ;; But we are splitting by newline, so usually 'data: ...' is a full line.
                           ;; If we have fragmented lines, we need better logic.
                           ;; Re-assign to partial if it really looked like it wasn't done?
                           ;; Actually, curl output buffering might split lines.
                           ;; Let's assume for now split-string handles most clean breaks.
                           ;; If we were splitting in the middle of a line, 'line' wouldn't start with data:
                           ;; or it would be the continuation.
                           ;; Since we clear partial-chunk at start, let's just update `mistral-quick--partial-chunk` if we didn't process it.
                           (if (string-prefix-p "data: " text-to-process)
                               ;; if it started with data: but failed, maybe incomplete end
                               (setq mistral-quick--partial-chunk text-to-process)
                             ;; otherwise it is some fragment
                             (setq mistral-quick--partial-chunk (concat mistral-quick--partial-chunk line)))))))
                  ;; Line doesn't start with data:, maybe it is a continuation or raw garbage?
                  ;; In SSE, lines starting with 'data: ' are the ones we care about.
                  ;; If we have a partial chunk that was a "data: " line, we should append.
                  (if (not (string-empty-p mistral-quick--partial-chunk))
                      (setq mistral-quick--partial-chunk (concat mistral-quick--partial-chunk line))
                    ;; Pass through or ignore?
                    ;; Usually we just ignore non-data lines in SSE for this API.
                    nil))))))
        (set-marker (process-mark proc) (point))
        (if moving (goto-char (process-mark proc)))))))

(defun mistral-quick-chat (arg)
  "Send buffer content to Mistral and stream response in '*mistral-output*'.

With a prefix argument ARG, prompts for a question/instruction to append to the content."
  (interactive "P")
  (let* ((source-text (if (use-region-p)
                          (buffer-substring-no-properties (region-beginning) (region-end))
                        (buffer-substring-no-properties (point-min) (point-max))))
         (prompt (if arg (read-string "Prompt: ") nil))
         (full-content (if prompt
                           (format "Context:\n%s\n\nTask: %s" source-text prompt)
                         source-text))
         (api-key (funcall mistral-quick-api-key))
         (buf-name (format "*mistral-%s*" (format-time-string "%s")))
         (output-buffer (get-buffer-create buf-name))
         (url "https://api.mistral.ai/v1/chat/completions")
         (json-payload (json-encode
                        `((model . ,mistral-quick-model)
                          (messages . [((role . "user")
                                        (content . ,full-content))])
                          (stream . t)))))
    
    (unless api-key
      (error "Mistral API key not found. Set 'MISTRAL_API_KEY' env var or customize 'mistral-quick-api-key'"))

    (with-current-buffer output-buffer
      (erase-buffer)
      (mistral-quick-chat-mode)
      (insert "Request sent...\n\n")
      (setq mistral-quick--partial-chunk ""))

    (display-buffer output-buffer)

    (make-process
     :name "mistral-curl"
     :buffer output-buffer
     :command (list "curl" "-s" "-N"
                    "-X" "POST"
                    "-H" (concat "Authorization: Bearer " api-key)
                    "-H" "Content-Type: application/json"
                    "-d" json-payload
                    url)
     :filter #'mistral-quick--process-filter
     :sentinel (lambda (proc _event)
                 (when (memq (process-status proc) '(exit signal))
                   (with-current-buffer (process-buffer proc)
                     (goto-char (point-max))
                     (insert "\n[Done]")))))))

(define-derived-mode mistral-quick-chat-mode text-mode "Mistral Chat"
  "Major mode for Mistral chat output."
  (setq buffer-read-only nil))

(provide 'mistral-quick)
;;; mistral-quick.el ends here
