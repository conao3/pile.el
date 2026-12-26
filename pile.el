;;; pile.el --- Show command output in sections  -*- lexical-binding: t; -*-

;; Copyright (C) 2020  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Version: 0.0.1
;; Keywords: convenience
;; Package-Requires: ((emacs "28.1") (magit-section "4.3.6") (async-await "1.1"))
;; URL: https://github.com/conao3/pile.el

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Use M-x pile-buffer to open the display.  Pass a list containing a
;; program and its arguments to `pile-make-process' to start a command.


;;; Code:

(require 'subr-x)
(require 'seq)
(require 'ansi-color)
(require 'comint)
(require 'magit-section)
(require 'async-await)

(defgroup pile nil
  "Pile information using magit-section."
  :prefix "pile-"
  :group 'tools
  :link '(url-link :tag "Github" "https://github.com/conao3/pile.el"))

(defface pile-section-heading
  `((t (:inherit magit-section-heading)))
  "Face for section headings."
  :group 'pile)

(defface pile-process-ok
  `((t (:inherit success)))
  "Face for a successful process."
  :group 'pile)

(defface pile-process-ng
  `((t (:inherit error)))
  "Face for a failed or running process."
  :group 'pile)


;;; functions

(defvar-local pile-root-section nil
  "Root magit-section in the current buffer.")

(defun pile-buffer (&optional nodisplay)
  "Return the pile buffer and display it unless NODISPLAY is non-nil."
  (interactive)
  (with-current-buffer (get-buffer-create "*pile*")
    (unless pile-root-section
      (pile-section-mode)
      (let ((inhibit-read-only t))
        (widen)
        (erase-buffer)
        (setq pile-root-section
              (magit-insert-section (pilebuf)))
        (when (markerp (oref pile-root-section start))
          (set-marker-insertion-type (oref pile-root-section start) nil))))
    (unless nodisplay
      (switch-to-buffer-other-window (current-buffer)))
    (current-buffer)))

(defun pile--heading-argument (argument)
  "Quote ARGUMENT for a single-line section heading."
  (replace-regexp-in-string
   "[\n\r]" (lambda (match) (if (equal match "\n") "\\n" "\\r"))
   (shell-quote-argument argument) t t))

(defun pile--insert-section (command directory)
  "Insert a section for COMMAND from DIRECTORY in the pile buffer."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-max))
      (let* ((inhibit-read-only t)
             (magit-insert-section--parent pile-root-section)
             (section
              (magit-insert-section (process (cons command directory))
                (magit-insert-heading
                 (propertize "run " 'font-lock-face 'pile-process-ng)
                 (propertize
                  (mapconcat #'pile--heading-argument
                             (cons (file-name-nondirectory (car command))
                                   (cdr command))
                             " ")
                  'font-lock-face 'pile-section-heading))
                (insert "\n\n\n"))))
        (set-marker (oref pile-root-section end) (point))
        section))))

(defvar pile-process nil
  "Most recently started pile process.")

(defun pile--output-filter (proc string)
  "Append STRING to the output section for PROC."
  (process-put proc 'pile-output
               (cons string (process-get proc 'pile-output)))
  (let ((output-end (process-mark proc)))
    (when-let* ((buf (marker-buffer output-end)))
      (with-current-buffer buf
        (let* ((section (process-get proc 'pile-section))
               (ansi-color-context (process-get proc 'pile-ansi-context))
               (output (ansi-color-apply string)))
          (process-put proc 'pile-ansi-context ansi-color-context)
          (unless (string-empty-p output)
            (let ((inhibit-read-only t)
                  (followers
                   (unless (magit-section-hidden section)
                     (seq-filter
                      (lambda (window)
                        (= (window-point window) output-end))
                      (get-buffer-window-list buf nil t)))))
              (save-excursion
                (save-restriction
                  (widen)
                  (goto-char output-end)
                  (let ((start (point)))
                    (insert (propertize output 'magit-section section))
                    (set-marker output-end (point))
                    ;; A preceding chunk ending in CR leaves this property.
                    (when (or (string-match-p "[\b\r]" output)
                              (get-text-property (1- start)
                                                 'comint-must-overwrite))
                      (comint-carriage-motion start output-end)))))
              (dolist (window followers)
                (set-window-point window output-end)))))))))

(defun pile--set-status (section status face &optional output-end)
  "Display STATUS with FACE in SECTION and trim space at OUTPUT-END."
  (save-excursion
    (save-restriction
      (widen)
      (let ((inhibit-read-only t)
            (start (marker-position (oref section start))))
        (when (and output-end (eq (char-before output-end) ?\n))
          (goto-char (oref section end))
          (delete-char -1))
        (goto-char (+ start 4))
        (let ((properties (text-properties-at start)))
          (insert (apply #'propertize (format "%3s " status) properties))
          (put-text-property (+ start 4) (point) 'font-lock-face face))
        (delete-region start (+ start 4))))))

(defun pile--process-sentinel (proc event)
  "Finalize the section and settle the promise for PROC on EVENT."
  (when (memq (process-status proc) '(exit signal failed closed))
    (let* ((output-end (process-mark proc))
           (success (and (eq (process-status proc) 'exit)
                         (zerop (process-exit-status proc))))
           (stdout (apply #'concat (nreverse (process-get proc 'pile-output))))
           (settle (process-get proc (if success 'pile-resolve 'pile-reject))))
      (process-put proc 'pile-output nil)
      (process-put proc 'pile-resolve nil)
      (process-put proc 'pile-reject nil)
      (process-put proc 'pile-ansi-context nil)
      (when settle
        (unwind-protect
            (when-let* ((buf (marker-buffer output-end)))
              (with-current-buffer buf
                (pile--set-status (process-get proc 'pile-section)
                                  (process-exit-status proc)
                                  (if success 'pile-process-ok 'pile-process-ng)
                                  output-end)))
          (set-marker output-end nil)
          (funcall settle (if success (list stdout nil)
                            (list event stdout nil))))))))

(defun pile--section-at-point ()
  "Return a command section at point, or signal a user error."
  (let ((section (magit-current-section)))
    (unless (and section pile-root-section
                 (eq (oref section parent) pile-root-section))
      (user-error "No command at point"))
    section))

(defun pile--invocation (section)
  "Return the original (COMMAND . DIRECTORY) for SECTION."
  (let ((value (oref section value)))
    (if (processp value)
        (or (process-get value 'pile-invocation)
            (cons (process-command value) (process-get value 'pile-directory)))
      value)))

(defun pile-rerun ()
  "Run the command at point again in its original directory."
  (interactive)
  (let* ((section (pile--section-at-point))
         (value (oref section value))
         (invocation (pile--invocation section)))
    (when (and (processp value) (process-live-p value))
      (user-error "Process is still running"))
    (let ((default-directory (cdr invocation)))
      (pile-make-process (car invocation)))
    (let* ((new-section (car (last (oref pile-root-section children))))
           (start (oref new-section start)))
      (when (<= (point-min) start (point-max))
        (goto-char start)))))

(defun pile-interrupt ()
  "Interrupt the running process at point."
  (interactive)
  (let ((proc (oref (pile--section-at-point) value)))
    (unless (processp proc)
      (user-error "No process at point"))
    (unless (process-live-p proc)
      (user-error "Process is no longer running"))
    (interrupt-process proc)))

(defun pile-copy-command ()
  "Copy the command at point as shell-quoted text to the kill ring."
  (interactive)
  (let ((command (car (pile--invocation (pile--section-at-point)))))
    (kill-new (mapconcat #'shell-quote-argument command " "))
    (when (called-interactively-p 'interactive)
      (message "Copied command"))))

(defun pile-clear-finished ()
  "Remove finished commands from the pile buffer and return their count.
Keep commands whose process output or status may still be updated."
  (interactive)
  (unless pile-root-section
    (user-error "Not in the pile buffer"))
  (let ((inhibit-read-only t)
        (removed 0)
        remaining)
    (save-restriction
      (widen)
      (dolist (section (oref pile-root-section children))
        (let ((value (oref section value)))
          (if (and (processp value) (marker-buffer (process-mark value)))
              (push section remaining)
            (delete-region (oref section start) (oref section end))
            (dolist (marker (list (oref section start)
                                  (oref section content)
                                  (oref section end)))
              (when (markerp marker)
                (set-marker marker nil)))
            (setq removed (1+ removed)))))
      (oset pile-root-section children (nreverse remaining)))
    (when (called-interactively-p 'interactive)
      (message "Cleared %d finished command%s" removed
               (if (= removed 1) "" "s")))
    removed))

(defun pile--delete-processes ()
  "Delete running pile processes when leaving the buffer."
  (dolist (proc (process-list))
    (when (and (eq (process-buffer proc) (current-buffer))
               (process-get proc 'pile-section))
      (delete-process proc))))

(defun pile--valid-command-p (command)
  "Return non-nil when COMMAND is a valid program and argument list."
  (and (consp command)
       (proper-list-p command)
       (stringp (car command))
       (not (string-empty-p (car command)))
       (seq-every-p (lambda (arg)
                     (and (stringp arg) (not (string-search "\0" arg))))
                   command)))

(defun pile--start-process (command directory resolve reject)
  "Start COMMAND from DIRECTORY, then RESOLVE or REJECT its promise."
  (let* ((buf (pile-buffer t))
         (default-directory directory)
         (section (with-current-buffer buf (pile--insert-section command directory))))
    (condition-case err
        (let ((proc (make-process
                     :name (car command)
                     :buffer buf
                     :command command
                     :noquery t
                     :filter #'pile--output-filter
                     :sentinel #'pile--process-sentinel)))
          (set-marker (process-mark proc) (- (oref section end) 2) buf)
          (process-put proc 'pile-invocation (oref section value))
          (oset section value proc)
          (setq pile-process proc)
          (process-put proc 'pile-section section)
          (process-put proc 'pile-directory directory)
          (process-put proc 'pile-resolve resolve)
          (process-put proc 'pile-reject reject))
      (error
       (with-current-buffer buf
         (pile--set-status section "err" 'pile-process-ng)
         (save-excursion
           (save-restriction
             (widen)
             (let ((inhibit-read-only t))
               (goto-char (- (oref section end) 2))
               (insert (propertize (error-message-string err)
                                   'magit-section section))))))
       (funcall reject err)))))

(defun pile-make-process (command)
  "Run COMMAND asynchronously and show its output in the pile buffer.
COMMAND is a list of a program and its arguments.  Return a promise
that resolves to (OUTPUT nil) on success.
On failure, reject with (EVENT OUTPUT nil).  Merge standard error into
OUTPUT.  Reject with error data if COMMAND is invalid or cannot start.
An invalid COMMAND does not create a section."
  (let ((directory default-directory))
    (promise-new
     (lambda (resolve reject)
       (if (pile--valid-command-p command)
           (pile--start-process (mapcar #'substring-no-properties command)
                                directory resolve reject)
         (funcall reject
                  (list 'wrong-type-argument 'pile--valid-command-p command)))))))

(defvar pile-section-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "g") #'pile-rerun)
    (define-key map (kbd "k") #'pile-interrupt)
    (define-key map (kbd "w") #'pile-copy-command)
    (define-key map (kbd "C-c C-l") #'pile-clear-finished)
    map)
  "Keymap for the pile buffer.")

(define-derived-mode pile-section-mode magit-section-mode "Pile"
  "Major mode for the pile buffer."
  :group 'pile
  (add-hook 'kill-buffer-hook #'pile--delete-processes nil t)
  (add-hook 'change-major-mode-hook #'pile--delete-processes nil t))

(provide 'pile)

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; pile.el ends here
