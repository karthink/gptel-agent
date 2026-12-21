;;; gptel-agent-task.el --- subagent task tool for gptel-agent    -*- lexical-binding: t -*-

;; Copyright (C) 2025 Karthik Chikmagalur

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;; This file is NOT part of GNU Emacs.

;;; Commentary:

;; Adds "Agent" gptel tool that runs tasks in a dedicated gptel buffer
;; the user can interact with like any other gptel buffer.

;;; Code:

(require 'gptel)
(require 'gptel-agent-tools)
(eval-when-compile (require 'cl-lib))

(defvar gptel-agent--agents)

;;; Customizable variables
(defcustom gptel-agent-preset nil
  "gptel preset to apply when calling sub-agents.

If you want sub-agent calls to use a different backend or (typically
smaller or cheaper) model from the main LLM in use, you can specify it
here, along with any other gptel settings.

It can specified as the name (a symbol) of a preset defined with
`gptel-make-preset', or as a plist with preset keys like :backend and
:model.  See this function for recognized keys and types.

Note that you can also specify these parameters per-agent in the agent
files, in the Markdown frontmatter or Org properties.  Agent-specific
parameters take precedence over this value."
  :type '(choice (symbol :tag "Name of preset")
                 (plist  :tag "Preset plist spec"))
  :group 'gptel-agent)

(defcustom gptel-agent-task-buffer-function #'gptel-agent--task-buffer
  "Function used to create a subagent task buffer.
Called with the parent buffer as its sole argument.  It must return a
live buffer suitable for a gptel conversation.  The task runner applies
the agent preset and inserts the task prompt into the returned buffer."
  :type 'function
  :group 'gptel-agent)

(defcustom gptel-agent-task-complete-hook nil
  "Hook run once whenever a subagent returns a result to its parent.
This includes successful completion, errors, and aborted tasks, but not
intermediate tool turns or later conversations in the subagent buffer.
Functions are called without arguments in the subagent buffer, with
point at the response end, or at the request position if no response
was inserted.  Point is restored afterward.

Runs after `gptel-post-response-functions' and before the parent callback.
Hook errors are reported without preventing delivery to the parent."
  :type 'hook
  :group 'gptel-agent)

;;; Task tool (sub-agent)

(defvar gptel-agent--task-buffer-pool-size 10
  "Target number of live task buffers retained per parent buffer.
`gptel-agent--task-buffer' removes the oldest completed task buffers
to make room for a new one.  Active tasks and buffers whose kill is
refused are retained, so this target may be exceeded.
Cleanup runs only when creating a new task buffer.")

(defvar-local gptel-agent--task-buffer-count 1
  "Counter used to number task buffers created from this parent buffer.
`gptel-agent--task-buffer' increments this before generating each name,
independently of how many task buffers remain alive.")

(defun gptel-agent--task-buffer (parent-buffer)
  "Create and return a new gptel buffer for a task from PARENT-BUFFER.
Name it using the parent buffer's name and the next subagent number,
with an additional suffix if needed to keep the name unique.

First remove dead entries from the parent's task buffer list, then
kill the oldest completed task buffers to make room within
`gptel-agent--task-buffer-pool-size'.  Active tasks and buffers whose
kill is refused are retained even if the target is exceeded.
The caller is responsible for adding the new buffer to the list.

This is the default for `gptel-agent-task-buffer-function'."
  (with-current-buffer parent-buffer
    ;; First clean buffers already killed.
    (setq gptel-agent--task-buffers (seq-filter #'buffer-live-p gptel-agent--task-buffers))
    ;; The new buffers are pushed to `gptel-agent--task-buffers'.
    ;; Hence, removing the buffer in the end of the list.
    (cl-loop for buf in (reverse gptel-agent--task-buffers)
             while (>= (length gptel-agent--task-buffers) gptel-agent--task-buffer-pool-size)
             when (and (not (buffer-local-value 'gptel-agent--task-context buf))
                       (kill-buffer buf))
             do (setq gptel-agent--task-buffers
                      (delq buf gptel-agent--task-buffers))))

  ;; Make sure killing parent buffer kills subagents.
  (with-current-buffer parent-buffer
    (add-hook 'kill-buffer-hook
              (lambda ()
                (dolist (buffer gptel-agent--task-buffers)
                  (when (buffer-live-p buffer)
                    (with-current-buffer buffer
                      ;; The parent conversation doesn't need to be
                      ;; informed of anything.
                      (setq gptel-agent--task-context nil))
                    (kill-buffer buffer))))
              nil t))

  ;; Subagent buffer getting killed should terminate the task if one exists.
  (let ((task-buffer
         (gptel
          (generate-new-buffer-name
           (format "*%s-subagent-%s*"
                   (string-trim (buffer-name parent-buffer) "*" "*")
                   (incf (buffer-local-value
                          'gptel-agent--task-buffer-count
                          parent-buffer)))))))
    (with-current-buffer task-buffer
      (add-hook 'kill-buffer-hook
                (lambda ()
                  (when-let* (gptel-agent--task-context
                              (cb (plist-get gptel-agent--task-context :main-cb)))
                    ;; FIXME: `gptel-agent--task-clear-confirmations'
                    ;; and how its called can be simplified! The
                    ;; finish function be called here instead of
                    ;; duplicating its functionalities.
                    (when gptel--fsm-last
                      (gptel-agent--task-clear-confirmations gptel--fsm-last)
                      (when-let* ((ov (plist-get gptel-agent--task-context :ov))) (delete-overlay ov))
                      (condition-case err
                          (save-excursion
                            (let ((info (gptel-fsm-info gptel--fsm-last)))
                              (goto-char
                               (or (plist-get info :tracking-marker)
                                   (plist-get info :position))))
                            (run-hooks 'gptel-agent-task-complete-hook))
                        (error
                         (display-warning 'gptel-agent
                                          (format "Task completion hook failed: %s"
                                                  (error-message-string err))))))
                    (funcall cb "Error: subagent task was interrupted")))))
    task-buffer))

(defun gptel-agent--task-preview-setup (arg-values _info)
  "Preview setup for Agent.
INFO is the tool call info plist.
ARG-VALUES is a list: (type description prompt)"
  (pcase-let ((from (point))
              (`(,type ,desc ,prompt) arg-values))
    (insert "("
            (propertize "Agent " 'font-lock-face 'font-lock-keyword-face)
            (propertize (prin1-to-string type)
                        'font-lock-face 'font-lock-escape-face)
            " " (propertize (prin1-to-string desc)
                            'font-lock-face
                            '(:inherit font-lock-constant-face :inherit bold))
            "\n" (propertize (prin1-to-string prompt)
                             'line-prefix "  "
                             'wrap-prefix "  "
                             'font-lock-face 'font-lock-constant-face)
            ")\n\n")
    (gptel-agent--confirm-overlay from (point) t)))

(defun gptel-agent--indicate-wait (fsm)
  "Display waiting indicator for agent task FSM."
  (when-let* ((info (gptel-fsm-info fsm))
              (info-ov (plist-get
                        (buffer-local-value 'gptel-agent--task-context
                                            (plist-get info :buffer))
                        :ov))
              (count (overlay-get info-ov 'count)))
    (run-at-time
     1.5 nil
     (lambda (ov count)
       (when (and (overlay-buffer ov)
                  (eql (overlay-get ov 'count) count))
         (let* ((task-msg (overlay-get ov 'msg))
                (new-info-msg
                 (concat task-msg
                         (concat
                          (propertize "Waiting... " 'face 'warning) "\n"
                          (propertize "\n" 'face
                                      '(:inherit shadow :underline t :extend t))))))
           (overlay-put ov 'after-string new-info-msg))))
     info-ov count)))

(defun gptel-agent--indicate-tool-call (fsm)
  "Display tool call indicator for agent task FSM."
  (when-let* ((info (gptel-fsm-info fsm))
              (tool-use (plist-get info :tool-use))
              (ov (plist-get
                        (buffer-local-value 'gptel-agent--task-context
                                            (plist-get info :buffer))
                        :ov)))
    ;; Update overlay with tool calls
    (when (overlay-buffer ov)
      (let* ((task-msg (overlay-get ov 'msg))
             (info-count (overlay-get ov 'count))
             (new-info-msg))
        (setq new-info-msg
              (concat task-msg
                      (concat
                       (propertize "Calling Tools... " 'face 'mode-line-emphasis)
                       (if (= info-count 0) "\n" (format "(+%d)\n" info-count))
                       (mapconcat (lambda (call)
                                    (gptel--format-tool-call
                                     (plist-get call :name)
                                     (map-values (plist-get call :args))))
                                  tool-use)
                       "\n" gptel-agent--hrule)))
        (overlay-put ov 'count (+ info-count (length tool-use)))
        (overlay-put ov 'after-string new-info-msg)))))

(defun gptel-agent--task-overlay (where &optional agent-type description buffer-name)
  "Create overlay for agent task at WHERE with AGENT-TYPE, DESCRIPTION and BUFFER-NAME."
  (let* ((bounds                  ;where to place the overlay, handle edge cases
          (save-excursion
            (goto-char where)
            (when (bobp) (insert "\n"))
            (if (and (bolp) (eolp))
                (cons (1- (point)) (point))
              (cons (line-beginning-position) (line-end-position)))))
         (ov (make-overlay (car bounds) (cdr bounds) nil t))
         (model
          (propertize (concat (gptel--model-name gptel-model))
                      'face 'font-lock-comment-face))
         (msg (concat
               (unless (eq (char-after (car bounds)) 10) "\n")
               "\n" gptel-agent--hrule
               (propertize (concat (capitalize agent-type) " Task: ")
                           'face 'font-lock-escape-face)
               (propertize (or description "(no description)") 'face 'font-lock-doc-face)
               " "
               (propertize (or (and buffer-name
                                    (concat "(in: " buffer-name ")"))
                               "(no buffer)")
                           'face 'font-lock-bracket-face)
               (propertize
                " " 'display
                (if (and (display-graphic-p) (fboundp 'string-pixel-width))
                    `(space :align-to (- right (,(string-pixel-width model))))
                  `(space :align-to (- right ,(+ 5 (string-width model))))))
               model "\n")))
    (prog1 ov
      (overlay-put ov 'gptel-agent t)
      (overlay-put ov 'count 0)
      (overlay-put ov 'msg msg)
      (overlay-put ov 'line-prefix "")
      (overlay-put
       ov 'after-string
       (concat msg (propertize "Waiting..." 'face 'warning) "\n"
               gptel-agent--hrule)))))

(defvar-local gptel-agent--task-buffers nil
  "Task buffers created from this parent buffer, newest first.
`gptel-agent--task' pushes each new buffer onto this list.
`gptel-agent--task-buffer' removes dead entries and prunes completed
task buffers.")

(defvar-local gptel-agent--task-context nil
  "Context plist for this subagent's task while its parent awaits a result.
Contains the parent callback, buffer and positions, task overlay,
confirmation overlays, and accumulated output with its prefix.
Cleared when the task returns a result, after which this buffer can
be used as a regular gptel conversation.")

;; The subagent specific handlers (i.e., `gptel-agent--*' handlers
;; below) will not do anything after the subagent has completed its
;; task.
(defvar gptel-agent-send--handlers
  (let ((handlers (copy-tree gptel-send--handlers)))
    (prog1 handlers
      ;; Extra handlers for tool call overlay tracking and setting up callback
      (push #'gptel-agent--indicate-wait (alist-get 'WAIT handlers))
      (push #'gptel-agent--update-info (alist-get 'WAIT handlers))
      (push #'gptel-agent--indicate-tool-call (alist-get 'TOOL handlers))
      (push #'gptel-agent--task-clear-confirmations (alist-get 'TRET handlers))
      ;; Handler for sending the final response back
      (dolist (state '(DONE ERRS ABRT))
        (nconc (alist-get state handlers)
               (list #'gptel-agent--task-finish)))))
  "Send handlers with parent task indicators and subagent completion.")

(defun gptel-agent--update-info (fsm)
  "Update the FSM's info callback to use when applicable.

The callback will be set to `gptel-agent--task-response-handler' when
the parent is still expecting a result.

When `gptel-agent--task-context' in the subagent's buffer is nil, the
agent interactions are completed.  After which the buffer will be
treated as a regular gptel buffer."
  (let ((info (gptel-fsm-info fsm)))
    (with-current-buffer (plist-get info :buffer)
      (when gptel-agent--task-context
        (plist-put info :callback #'gptel-agent--task-response-handler)))))

(defun gptel-agent--task-clear-confirmations (fsm &optional core-overlay info)
  "Remove the confirmation displays belonging to FSM.
If FSM is nil use INFO to collect context.  When called as a preview
teardown, CORE-OVERLAY is being cleaned up by core and must not have
its preview handlers run a second time."
  (let* ((context (buffer-local-value
                   'gptel-agent--task-context
                   (plist-get (or (and fsm (gptel-fsm-info fsm))
                                  info)
                              :buffer)))
         (confirmations (plist-get context :confirmations)))
    ;; Detach first: steering can reach TRET before core runs teardown.
    (when context (plist-put context :confirmations nil))
    (dolist (ov confirmations)
      (unless (eq ov core-overlay)
        (when (and (overlayp ov) (overlay-buffer ov))
          (with-current-buffer (overlay-buffer ov)
            (when-let* ((preview-handles (overlay-get ov 'previews)))
              (dolist (func-to-handle preview-handles)
                (when (car func-to-handle) (apply func-to-handle))))
            (dolist (prompt-ov (overlay-get ov 'prompt))
              (when-let* (((overlay-buffer prompt-ov))
                          (inhibit-read-only t))
                (delete-region (overlay-start prompt-ov)
                               (overlay-end prompt-ov)))))
          (delete-overlay ov))))))

(defun gptel-agent--task-confirmation-action (action)
  "Forward parent confirmation ACTION to the authoritative child."
  (let* ((info (get-char-property (point) 'info))
         (child (car
                 (plist-get
                  (buffer-local-value 'gptel-agent--task-context
                                      (plist-get info :buffer))
                  :confirmations))))
    (when (and child (overlay-buffer child))
      (let ((calls (overlay-get child 'gptel-tool)))
        (with-current-buffer (plist-get info :buffer)
          (pcase action
            ('accept (gptel--accept-tool-calls calls child))
            ('cancel (gptel--reject-tool-calls calls child))
            ('steer (gptel--steer-tool-calls calls child info))
            ('inspect (gptel--inspect-tool-calls calls info child))))))))

(defvar gptel-agent--task-confirmation-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map gptel-tool-call-actions-map)
    (dolist (binding '((gptel--accept-tool-calls . accept)
                       (gptel--reject-tool-calls . cancel)
                       (gptel--steer-tool-calls . steer)
                       (gptel--inspect-tool-calls . inspect)))
      (let ((action (cdr binding)))
        (define-key map (vector 'remap (car binding))
          (lambda () (interactive)
            (gptel-agent--task-confirmation-action action)))))
    map)
  "Parent overlay commands forwarding to the child confirmation.")

(defun gptel-agent--task-finish (fsm)
  "Return the result of terminal FSM to the parent exactly once."
  (let* ((info (gptel-fsm-info fsm)))
    (with-current-buffer (plist-get info :buffer)
      (when (plist-get gptel-agent--task-context :main-cb)
        ;; cleanup overlays
        (gptel-agent--task-clear-confirmations fsm)
        (when-let* ((ov (plist-get gptel-agent--task-context :ov))) (delete-overlay ov))
        ;; Send message and buffer cleanup so the buffer will function
        ;; as regular gptel buffer
        (let* ((callback (plist-get gptel-agent--task-context :main-cb))
               (tracking-marker (plist-get info :tracking-marker))
               ;; errors or aborted
               (precomputed-output (plist-get gptel-agent--task-context :output))
               (return-message
                (if precomputed-output
                    precomputed-output
                  (concat
                   (plist-get gptel-agent--task-context :output-prefix)
                   ;; KLUDGE: tracking marker is set only when text
                   ;; responses are inserted. No text response
                   ;; inserted is treated as no response from
                   ;; subagent.
                   (if tracking-marker
                       (buffer-substring-no-properties
                        tracking-marker
                        (save-excursion
                          (goto-char tracking-marker)
                          (text-property-search-backward 'gptel 'response t)
                          (point)))
                     "Empty response.")))))
          (setq gptel-agent--task-context nil)
          (condition-case err
              (save-excursion
                (goto-char (or tracking-marker
                               (plist-get info :position)))
                (run-hooks 'gptel-agent-task-complete-hook))
            (error
             (display-warning 'gptel-agent
                              (format "Task completion hook failed: %s"
                                      (error-message-string err)))))
          (funcall callback return-message))))))

(defun gptel-agent--task-response-handler (resp info &rest rest)
  "The response handler for `gptel-agent--task'.
See `gptel-request' for the values for RESP INFO.

REST is passed to `gptel-curl--stream-insert-response' or
`gptel--insert-response' when the response is not nil (error
condition), `abort' or a tool call i.e., `(tool-call . <tool-calls>)."
  (with-current-buffer (plist-get info :buffer)
    (let* ((parent-buffer (plist-get gptel-agent--task-context :parent-buffer)))
      (pcase resp
        (`(tool-call . ,tool-calls)
         (let* ((child-prompt (gptel--display-tool-calls (cdr resp) info))
                (child-ov
                 (and (overlayp child-prompt)
                      (car (cl-remove-if-not
                            (lambda (ov) (memq child-prompt (overlay-get ov 'prompt)))
                            (overlays-at (overlay-start child-prompt)))))))
           (when (and child-ov (buffer-live-p parent-buffer))
             (let ((display-info (copy-sequence info)))
               ;; Setup the info for the parent to create the overlay
               ;; in the correct place.
               (plist-put display-info :buffer parent-buffer)
               (plist-put display-info :position (plist-get gptel-agent--task-context :parent-position))
               (plist-put display-info :tracking-marker (plist-get gptel-agent--task-context :parent-tracking-marker))
               (plist-put gptel-agent--task-context :confirmations (list child-ov))
               ;; Core actions, including inspection, tear down the mirror.
               (overlay-put child-ov 'previews
                            (nconc (overlay-get child-ov 'previews)
                                   (list (list #'gptel-agent--task-clear-confirmations
                                               nil child-ov info))))
               ;; TODO: Handle to simultanious agents requesting tool confirmations.
               (let* ((parent-prompt (gptel--display-tool-calls (cdr resp) display-info))
                      (parent-ov
                       (and (overlayp parent-prompt)
                            (with-current-buffer parent-buffer
                              (car (cl-remove-if-not
                                    (lambda (ov)
                                      (memq parent-prompt (overlay-get ov 'prompt)))
                                    (overlays-at (overlay-start parent-prompt))))))))
                 (when parent-ov
                   ;; Actions must update the child request, not its display copy.
                   (overlay-put parent-ov 'info info)
                   (overlay-put parent-ov 'keymap gptel-agent--task-confirmation-map)
                   (plist-put gptel-agent--task-context :confirmations (list child-ov parent-ov))))))))
        ('nil
         (plist-put gptel-agent--task-context :output
                    (format "Error: Task failed: %S"
                            (plist-get info :error))))
        ('abort
         (plist-put gptel-agent--task-context :output
                    "Error: Task was aborted by the user."))
        (_ (apply (if (plist-get info :stream)
                      #'gptel-curl--stream-insert-response
                    #'gptel--insert-response)
                  resp info rest))))))

(defun gptel-agent--task (main-cb agent-type description prompt)
  "Run PROMPT as AGENT-TYPE in a chat buffer and return it through MAIN-CB.
DESCRIPTION labels the task in the parent buffer."
  (let* ((info (gptel-fsm-info gptel--fsm-last))
         (parent-position (plist-get info :position))
         (parent-tracking-marker (plist-get info :tracking-marker))
         (parent-buffer (plist-get info :buffer))
         (directory default-directory)
         (sub-agent-buffer (funcall gptel-agent-task-buffer-function parent-buffer))
         (task-overlay nil))
    (with-current-buffer parent-buffer
      (push sub-agent-buffer gptel-agent--task-buffers)
      (gptel--update-status " Calling Agent..." 'font-lock-escape-face))
    ;; Setup subagent buffer and send request
    ;; Setting up to use `gptel-send' so the subagent buffer can be
    ;; used like a regular gptel buffer if request failed.
    (with-current-buffer sub-agent-buffer
      (setq default-directory directory)
      (gptel--apply-preset (append (list :include-reasoning nil :use-tools t :context nil)
                                   (and gptel-agent-preset
                                        (cl-etypecase gptel-agent-preset
                                          (symbol (gptel-get-preset gptel-agent-preset))
                                          (plist gptel-agent-preset)))
                                   (cdr (assoc agent-type gptel-agent--agents)))
                           (lambda (symbol value) (set (make-local-variable symbol) value)))
      (let ((model gptel-model))
        (setq task-overlay
              (with-current-buffer parent-buffer
                (let ((gptel-model model))
                  (gptel-agent--task-overlay
                   (or parent-tracking-marker parent-position) agent-type description (buffer-name sub-agent-buffer))))))
      (goto-char (point-max))
      (insert prompt)
      (setq-local gptel-send--handlers (copy-tree gptel-agent-send--handlers)
                  gptel-agent--task-context
                  (list :ov task-overlay
                        :main-cb main-cb
                        :parent-buffer parent-buffer
                        :parent-position parent-position
                        :parent-tracking-marker parent-tracking-marker
                        :output nil
                        :output-prefix
                        (format "%s result for task: %s\n\n" (capitalize agent-type) description)))
      ;; context and callback get set in `gptel-agent--update-info'
      (gptel-send nil))))

;;; Register tool call preview function
(setf (alist-get "Agent" gptel--tool-preview-alist
                 nil nil #'equal)
      #'gptel-agent--task-preview-setup)

;;; All tool declarations

(gptel-make-tool
 :name "Agent"
 :description "Launch a specialized agent to handle complex, multi-step tasks autonomously.  \
Agents run independently and return results in one message.  \
Use for open-ended searches, complex research, or when uncertain about finding results in first few tries."
 :function #'gptel-agent--task
 :args '(( :name "subagent_type"
           :type string
           :enum ["researcher" "introspector"]
           :description "The type of specialized agent to use for this task")
         ( :name "description"
           :type string
           :description "A short (3-5 word) description of the task")
         ( :name "prompt"
           :type "string"
           :description "The detailed task for the agent to perform autonomously.  \
Should include exactly what information the agent should return."))
 :category "gptel-agent"
 :async t
 :confirm t
 :include t)

(provide 'gptel-agent-task)

;;; gptel-agent-task.el ends here
