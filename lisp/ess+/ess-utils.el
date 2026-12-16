;; -*- lexical-binding: t -*-

(defun dp-ess-eval-word ()
  "Evaluate the word at point in the inferior R process."
  (interactive)
  (ess-eval-linewise (dp-selected-text-or-word)))

(defun dp-ess-str-word ()
  "Get the `str' of the word at point in the inferior R process."
  (interactive)
  (let* ((section (dp-selected-text-or-word))
         (str-call (concat "str(" section ")")))
    (ess-eval-linewise str-call)))

(defun dp-ess-word-at-point-to-string ()
  "Find the word at point and return it as a string."
  (save-excursion
    (skip-chars-forward " \t\n")
    (buffer-substring-no-properties
     (+ (point) (skip-chars-backward "a-zA-Z0-9._"))
     (+ (point) (skip-chars-forward "a-zA-Z0-9._")))))

(defun dp-selected-text-or-word ()
  (if (use-region-p)
      (buffer-substring-no-properties (region-beginning) (region-end))
    (dp-ess-word-at-point-to-string)))

(defun dp-ess-project-process-name ()
  "Return the name of the running ESS process for this buffer's project, or nil.
A process belongs to the project when it has this buffer's dialect and its
buffer carries the name that `ess-gen-proc-buffer-name-function' would
generate for it from the current buffer.  ESS names a process buffer by
calling that function from the buffer that starts the process, so asking
it again is preferable to parsing buffer names: the two can't drift apart,
whichever naming scheme is configured.  Return nil when several processes
qualify, since there is then no single right answer."
  (update-ess-process-name-list)
  (let ((matches
         (seq-filter
          (lambda (pname)
            (when-let* ((proc (get-process pname))
                        (buf (process-buffer proc)))
              (and ess-dialect
                   (equal ess-dialect (buffer-local-value 'ess-dialect buf))
                   (equal (buffer-name buf)
                          (funcall ess-gen-proc-buffer-name-function pname)))))
          (mapcar #'car ess-process-name-list))))
    (when (length= matches 1)
      (car matches))))

(defun dp-ess-request-a-process--prefer-project (orig message &optional noswitch ask-if-1)
  "Attach a process-less buffer to its project's process, else always ask.
Around advice for `ess-request-a-process', taking ORIG and its MESSAGE,
NOSWITCH and ASK-IF-1 arguments.  Unadvised, a buffer with no process is
silently attached to the only running process even when that belongs to
another project, which sends code to the wrong R session.  Here the
process found by `dp-ess-project-process-name' is used when there is one,
and failing that the choice is always put to the user.

Advising this function is preferable to wrapping individual commands
because every ESS command that needs a process (evaluation, switching to
the process buffer, help, the debugger) obtains it here.  Buffers that
already have a live process, and callers that ask for a prompt with
ASK-IF-1, are passed through untouched."
  (cond ((or ask-if-1 (ess-get-current-process))
         (funcall orig message noswitch ask-if-1))
        ((when-let* ((pname (dp-ess-project-process-name)))
           (message "Using process `%s'" (buffer-name (ess-get-process-buffer pname)))
           (unless noswitch
             (pop-to-buffer (ess-get-process-buffer pname)))
           pname))
        (t (funcall orig message noswitch t))))
