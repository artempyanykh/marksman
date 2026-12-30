;;; emacs.el --- Drives marksman through Eglot for EditorTests.fs  -*- lexical-binding: t -*-

;; EditorTests.fs describes the operations and how they are passed. Run as:
;;   emacs --batch -Q -l emacs.el

(require 'eglot)
(require 'xref)

(defconst driver-timeout-seconds 30)

(defconst driver-request
  (split-string (getenv "MARKSMAN_E2E_OPERATION") "\n"))

(defun driver-wait-for (what condition)
  "Let Emacs process server output until CONDITION holds; fail naming WHAT otherwise."
  (let ((deadline (+ (float-time) driver-timeout-seconds)))
    (while (not (funcall condition))
      (when (> (float-time) deadline)
        (error "Timed out waiting for %s" what))
      (accept-process-output nil 0.02))))

(defun driver-write-output (lines)
  (with-temp-file (getenv "MARKSMAN_E2E_OUTPUT")
    (dolist (line lines)
      (insert line "\n"))))

(defun driver-move-point (line character)
  "Go to the zero-based LINE and CHARACTER; the sample notes are ASCII."
  (goto-char (point-min))
  (forward-line (string-to-number line))
  (forward-char (string-to-number character)))

(defun driver-open-note (file)
  ;; Emacs has no built-in Markdown mode before version 31, so the note is plain text
  ;; that Eglot is told to treat as Markdown.
  (setq eglot-server-programs
        `(((text-mode :language-id "markdown")
           . (,(getenv "MARKSMAN_E2E_BINARY") "server"))))
  ;; Without a project the workspace is the directory of the note
  (setq project-find-functions nil)
  (setq eglot-sync-connect t)
  (setq make-backup-files nil)
  (find-file file)
  (text-mode)
  (call-interactively #'eglot))

(defun driver-diagnostics ()
  (flymake-mode 1)
  (driver-wait-for "diagnostics" (lambda () (flymake-diagnostics)))
  (driver-write-output (mapcar #'flymake-diagnostic-text (flymake-diagnostics))))

(defun driver-definition (line character)
  (driver-move-point line character)
  (xref-find-definitions (xref-backend-identifier-at-point (xref-find-backend)))
  (driver-write-output
   (list (format "%s:%d"
                 (file-name-nondirectory (buffer-file-name))
                 (1- (line-number-at-pos))))))

(defun driver-rename (line character new-name)
  (driver-move-point line character)
  ;; Apply the edits without asking for confirmation
  (setq eglot-confirm-server-edits nil)
  (eglot-rename new-name)
  (save-some-buffers t))

(defun driver-complete (typed)
  (goto-char (point-max))
  (unless (bolp) (insert "\n"))
  (insert typed)
  (completion-at-point)
  (save-buffer))

(condition-case failure
    (pcase driver-request
      (`(,operation ,file . ,arguments)
       (driver-open-note file)
       (apply (pcase operation
                ("diagnostics" #'driver-diagnostics)
                ("definition" #'driver-definition)
                ("rename" #'driver-rename)
                ("complete" #'driver-complete)
                (_ (error "Unknown operation: %s" operation)))
              arguments)))
  (error
   (message "%s" (error-message-string failure))
   (kill-emacs 1)))

;;; emacs.el ends here
