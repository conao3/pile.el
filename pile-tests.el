;;; pile-tests.el --- Test definitions for pile  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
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

;; Test definitions for `pile'.


;;; Code:

(require 'cort)
(require 'pile)


(defun pile-tests--run (&rest commands)
  "Run COMMANDS at the same time and return a list of sections.
Each section is a list of exit code, face of the exit code, and
list of (OUTPUT-LINE . COLORED)."
  (pile-tests--run-steps commands nil))

(defun pile-tests--run-steps (commands steps)
  "Run COMMANDS, feed them STEPS, and return sections as `pile-tests--run'.
Each step is (INDEX . LINE), which sends LINE to the command at INDEX
and waits for its output, or (INDEX), which sends EOF and waits for exit.
Signal an error if a command is still running at the deadline."
  (unwind-protect
      (let ((deadline (+ (float-time) 10))
            (process-connection-type (and (not steps) process-connection-type)))
        (dolist (command commands)
          (pile-make-process command))
        (with-current-buffer "*pile*"
          (let ((sections (oref pile-root-section children)))
            (dolist (step steps)
              (let* ((section (nth (car step) sections))
                     (proc (oref section value))
                     (count (length (pile-tests--output section))))
                (if (cdr step)
                    (process-send-string proc (concat (cdr step) "\n"))
                  (process-send-eof proc))
                (pile-tests--wait
                 (lambda ()
                   (if (cdr step)
                       (> (length (pile-tests--output section)) count)
                     (not (marker-buffer (process-mark proc)))))
                 deadline)))
            (pile-tests--wait
             (lambda ()
               (not (seq-some (lambda (section)
                                (string= "run" (pile-tests--code section)))
                              sections)))
             deadline)
            (mapcar (lambda (section)
                      (list (pile-tests--code section)
                            (get-text-property (+ (oref section start) 2)
                                               'font-lock-face)
                            (pile-tests--output section)))
                    sections))))
    (when (get-buffer "*pile*")
      (kill-buffer "*pile*"))))

(defun pile-tests--code (section)
  "Return the exit code column of SECTION."
  (string-trim (buffer-substring-no-properties
                (oref section start) (+ (oref section start) 4))))

(defun pile-tests--output (section)
  "Return list of (OUTPUT-LINE . COLORED) of SECTION."
  (save-excursion
    (let (lines)
      (goto-char (oref section content))
      (while (< (point) (oref section end))
        (unless (eolp)
          (push (cons (buffer-substring-no-properties
                       (line-beginning-position) (line-end-position))
                      (and (or (get-text-property (point) 'font-lock-face)
                               (get-text-property (point) 'face)
                               (seq-some (lambda (ov) (overlay-get ov 'face))
                                         (overlays-at (point))))
                           t))
                lines))
        (forward-line))
      (nreverse lines))))

(defun pile-tests--outputs (&rest commands)
  "Run COMMANDS at the same time and return output lines of each section."
  (mapcar (lambda (section) (mapcar #'car (nth 2 section)))
          (apply #'pile-tests--run commands)))

(cort-deftest pile/exit-code
  '((:equal
     (pile-tests--run '("sh" "-c" "exit 0"))
     '(("0" pile-process-ok nil)))
    (:equal
     (pile-tests--run '("sh" "-c" "exit 2"))
     '(("2" pile-process-ng nil)))
    (:equal
     (and (facep 'pile-process-ok) t)
     t)
    (:equal
     (and (facep 'pile-process-ng) t)
     t)))

(cort-deftest pile/output
  '((:equal
     (pile-tests--outputs '("sh" "-c" "echo a1; echo a2"))
     '(("a1" "a2")))
    (:equal
     (pile-tests--outputs '("echo" "a") '("echo" "b"))
     '(("a") ("b")))
    (:equal
     (pile-tests--run-steps
      '(("cat") ("cat") ("sh" "-c" "cat; exit 1"))
      '((0 . "a1") (2 . "c1") (1 . "b1") (2 . "c2") (2)
        (0 . "a2") (1 . "b2") (1) (0 . "a3") (0)))
     '(("0" pile-process-ok (("a1" . nil) ("a2" . nil) ("a3" . nil)))
       ("0" pile-process-ok (("b1" . nil) ("b2" . nil)))
       ("1" pile-process-ng (("c1" . nil) ("c2" . nil)))))
    (:equal
     (pile-tests--run-steps
      '(("cat") ("cat"))
      '((0 . "\e[31ma1") (1 . "b1") (1) (0)))
     '(("0" pile-process-ok (("a1" . t)))
       ("0" pile-process-ok (("b1" . nil)))))
    (:equal
     (pile-tests--run-steps
      '(("cat"))
      '((0 . "\e[31ma1") (0 . "a2\e[0m") (0 . "a3") (0)))
     '(("0" pile-process-ok (("a1" . t) ("a2" . t) ("a3" . nil)))))
    (:equal
     (pile-tests--run-steps
      '(("cat") ("cat"))
      '((0 . "\e[31ma1") (1 . "b1") (0 . "a2") (1 . "b2") (1)
        (0 . "\e[0ma3") (0)))
     '(("0" pile-process-ok (("a1" . t) ("a2" . t) ("a3" . nil)))
       ("0" pile-process-ok (("b1" . nil) ("b2" . nil)))))))

(defun pile-tests--wait (predicate &optional deadline)
  "Wait for PREDICATE or signal a timeout at DEADLINE.
DEADLINE defaults to ten seconds from now."
  (let ((deadline (or deadline (+ (float-time) 10))))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (unless (funcall predicate)
      (error "Timed out waiting for pile process"))))

(defun pile-tests--lifecycle ()
  "Exercise startup failure, rerun, interrupt, and buffer cleanup."
  (let ((buf (pile-buffer t))
        (directory (make-temp-file "pile-tests-" t))
        (exec-path exec-path)
        (missing-name "pile-tests-missing-executable")
        rejection proc interrupted)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buf)
          (promise-then (pile-make-process (list missing-name)) nil
                        (lambda (reason) (setq rejection reason)))
          (pile-tests--wait (lambda () rejection))
          (let ((failed (car (oref pile-root-section children))))
            (goto-char (oref failed start))
            (unless (equal (pile-tests--code failed) "err")
              (error "Failed command still appears to be running"))
            (unless (string-match-p missing-name
                                    (buffer-substring-no-properties
                                     (oref failed content) (oref failed end)))
              (error "Startup error is missing from the section"))
            (with-temp-file (expand-file-name missing-name directory)
              (insert "#!/bin/sh\nprintf 'Recovered\\n'\n"))
            (set-file-modes (expand-file-name missing-name directory) #o755)
            (push directory exec-path)
            (call-interactively (key-binding (kbd "g")))
            (let ((retried pile-process))
              (pile-tests--wait (lambda () (not (marker-buffer (process-mark retried)))))
              (unless (equal '(("Recovered" . nil))
                             (pile-tests--output (process-get retried 'pile-section)))
                (error "Failed command could not be retried"))))
          (let ((default-directory (file-name-as-directory directory)))
            (pile-make-process
             '("sh" "-c" "printf '%s\\n' \"$PWD\"; exec sleep 30")))
          (setq proc pile-process)
          (let ((section (process-get proc 'pile-section)))
            (pile-tests--wait (lambda () (pile-tests--output section)))
            (unless (equal (caar (pile-tests--output section)) directory)
              (error "Process ran outside the caller's directory"))
            (goto-char (oref section start))
            (call-interactively (key-binding (kbd "k")))
            (pile-tests--wait (lambda () (not (marker-buffer (process-mark proc)))))
            (setq interrupted (process-status proc))
            (call-interactively (key-binding (kbd "g")))
            (let ((retried (process-get pile-process 'pile-section)))
              (pile-tests--wait (lambda () (pile-tests--output retried)))
              (prog1
                  (list (car rejection) interrupted
                        (equal (pile-tests--output section) (pile-tests--output retried)))
                (kill-buffer buf)
                (when (or (process-live-p pile-process)
                          (marker-buffer (process-mark pile-process)))
                  (error "Killing the pile buffer left an active process"))))))
      (when (buffer-live-p buf)
        (kill-buffer buf))
      (delete-directory directory t))))

(defun pile-tests--chunk-boundaries ()
  "Check ANSI fragments in concurrent sections and preserve window point."
  (let ((buf (pile-buffer t)))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buf)
          (pile-make-process '("cat"))
          (let* ((first pile-process)
                 (first-section (process-get first 'pile-section)))
            (pile-make-process '("cat"))
            (let* ((second pile-process)
                   (mark (process-mark first)))
              (goto-char (oref first-section start))
              (pile--output-filter first "\e[3")
              (pile--output-filter second "independent\n10%\r")
              (pile--output-filter second "done\b!\r\n")
              (pile--output-filter second "old\r")
              (pile--output-filter second "new\n")
              (pile--output-filter first "1mred\n")
              (unless (= (point) (oref first-section start))
                (error "Output moved the point of a reader"))
              (goto-char mark)
              (pile--output-filter first "continued\e[0")
              (unless (= (point) mark)
                (error "Point at the output end did not follow"))
              (goto-char (oref first-section start))
              (magit-section-hide first-section)
              (narrow-to-region (point) (oref first-section content))
              (pile--output-filter first "m plain\n")
              (widen)
              (goto-char (oref first-section content))
              (forward-line)
              (list (and (invisible-p (point)) t)
                    (and (get-text-property (point) 'font-lock-face) t)
                    (progn (forward-line) (get-text-property (+ (point) 10) 'font-lock-face))
                    (pile-tests--output (process-get second 'pile-section))))))
      (kill-buffer buf))))

(defun pile-tests--promise-output ()
  "Return the settled values of successful and unsuccessful commands."
  (let ((buf (pile-buffer t))
        success failure)
    (unwind-protect
        (progn
          (promise-then (pile-make-process '("sh" "-c" "printf 'ok'"))
                        (lambda (value) (setq success value)))
          (promise-then (pile-make-process '("sh" "-c" "printf 'diagnostic' >&2; exit 7"))
                        nil (lambda (reason) (setq failure reason)))
          (pile-tests--wait (lambda () (and success failure)))
          (list success (and (string-match-p "7" (car failure)) t) (cdr failure)))
      (kill-buffer buf))))

(cort-deftest pile/process-lifecycle
  '((:equal (pile-tests--lifecycle) '(file-missing signal t))
    (:equal (pile-tests--chunk-boundaries) '(t t nil (("independent" . nil) ("don!" . nil) ("new" . nil))))
    (:equal (pile-tests--promise-output) '(("ok" nil) t ("diagnostic" nil)))))


(defun pile-tests--invalid-commands ()
  "Return rejection types for malformed commands without creating a buffer."
  (let* ((circular (list "echo"))
         (commands (list nil "" '("" "arg") '("echo" . "arg")
                         '("echo" 42) '("echo" "contains\0nul") circular))
         (old-process pile-process)
         reasons)
    (setcdr circular circular)
    (dolist (command commands)
      (promise-then (pile-make-process command) nil
                    (lambda (reason) (push (car reason) reasons))))
    (pile-tests--wait (lambda () (= (length reasons) (length commands))))
    (list reasons (get-buffer "*pile*") (eq pile-process old-process))))

(defun pile-tests--copy-command ()
  "Check a one-line heading and copy an exact command from its section."
  (let ((buf (pile-buffer t))
        (command (list (executable-find "printf") "%s|%s|%s"
                       "line\nbreak" "" "a '$b'"))
        (kill-ring nil)
        (interprogram-cut-function nil)
        (interprogram-paste-function nil)
        result)
    (unwind-protect
        (progn
          (promise-then (pile-make-process command)
                        (lambda (value) (setq result value)))
          (pile-tests--wait (lambda () result))
          (with-current-buffer buf
            (let ((section (car (oref pile-root-section children))))
              (goto-char (oref section start))
              (call-interactively (key-binding (kbd "w")))
              (let ((copied (current-kill 0))
                    (heading (buffer-substring-no-properties
                              (point) (oref section content))))
                (list (count-lines (point) (oref section content))
                      (and (string-search "\\n" heading) t)
                      (string-prefix-p (shell-quote-argument (car command)) copied)
                      (equal (shell-command-to-string copied) (car result))
                      result)))))
      (kill-buffer buf))))

(defun pile-tests--clear-finished ()
  "Check that clearing finished sections keeps live output and permits reuse."
  (let ((buf (pile-buffer t))
        (process-connection-type nil)
        first second prev tail rejected)
    (unwind-protect
        (with-current-buffer buf
          (pile-make-process '("sh" "-c" "printf 'discard first\n'"))
          (setq prev pile-process)
          (pile-make-process '("cat"))
          (setq first pile-process)
          (promise-then (pile-make-process '("pile-tests-nonexistent"))
                        nil (lambda (reason) (setq rejected reason)))
          (pile-make-process '("cat"))
          (setq second pile-process)
          (pile-make-process '("sh" "-c" "printf 'discard last\n'; exit 7"))
          (setq tail pile-process)
          (pile-tests--wait
           (lambda ()
             (and rejected
                  (not (marker-buffer (process-mark prev)))
                  (not (marker-buffer (process-mark tail))))))
          (let* ((before (oref pile-root-section children))
                 (first-section (process-get first 'pile-section))
                 (second-section (process-get second 'pile-section)))
            (goto-char (oref (car before) start))
            (magit-section-hide (car before))
            (call-interactively (key-binding (kbd "C-c C-l")))
            (unless (and (equal (oref pile-root-section children)
                                (list first-section second-section))
                         (eq (magit-section-at (oref first-section start))
                             first-section)
                         (eq (magit-section-at (oref second-section start))
                             second-section)
                         (not (string-search "discard" (buffer-string)))
                         (not (string-search "nonexistent" (buffer-string))))
              (error "Cleanup corrupted or left a finished section"))
            (process-send-string first "first active\n")
            (process-send-string second "second active\n")
            (process-send-eof first)
            (process-send-eof second)
            (pile-tests--wait
             (lambda ()
               (and (not (marker-buffer (process-mark first)))
                    (not (marker-buffer (process-mark second))))))
            (let ((outputs (mapcar #'pile-tests--output
                                   (oref pile-root-section children)))
                  (removed (pile-clear-finished)))
              (unless (and (eq (point-min) (point-max))
                           (null (oref pile-root-section children)))
                (error "The pile buffer was not empty after cleanup"))
              (pile-make-process '("sh" "-c" "printf 'reused\n'"))
              (pile-tests--wait
               (lambda () (not (marker-buffer (process-mark pile-process)))))
              (list outputs removed
                    (pile-tests--output (car (oref pile-root-section children)))))))
      (kill-buffer buf))))

(cort-deftest pile/invalid-command
  '((:equal (pile-tests--invalid-commands)
     '((wrong-type-argument wrong-type-argument wrong-type-argument
        wrong-type-argument wrong-type-argument wrong-type-argument
        wrong-type-argument)
       nil t))))

(defun pile-tests--buffer-state ()
  "Check root section bounds, marker cleanup, and reinitialization."
  (let ((buf (pile-buffer t)))
    (unwind-protect
        (with-current-buffer buf
          (pile-make-process '("sh" "-c" "printf 'first\\n'"))
          (pile-tests--wait
           (lambda () (not (marker-buffer (process-mark pile-process)))))
          (let* ((first (car (oref pile-root-section children)))
                 (bounds-before
                  (list (= (oref pile-root-section start) (point-min))
                        (= (oref pile-root-section end) (point-max))))
                 (up-point
                  (progn
                    (goto-char (point-min))
                    (magit-section-up)
                    (= (point) (point-min))))
                 (detached
                  (progn
                    (pile-clear-finished)
                    (list (marker-buffer (oref first start))
                          (marker-buffer (oref first content))
                          (marker-buffer (oref first end))))))
            (pile-make-process '("sh" "-c" "printf 'stale\\n'"))
            (pile-tests--wait
             (lambda () (not (marker-buffer (process-mark pile-process)))))
            (let ((bounds-reused
                   (= (oref pile-root-section start) (point-min))))
              (fundamental-mode)
              (goto-char 5)
              (narrow-to-region 1 5)
              (pile-make-process '("sh" "-c" "printf 'fresh\\n'"))
              (pile-tests--wait
               (lambda () (not (marker-buffer (process-mark pile-process)))))
              (let ((reinit-ok
                     (and (not (string-search "stale" (buffer-string)))
                          (= (length (oref pile-root-section children)) 1)
                          (= (oref pile-root-section start) (point-min))
                          (= (pile-clear-finished) 1)
                          (= (point-min) (point-max)))))
                (list bounds-before up-point detached bounds-reused reinit-ok)))))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(cort-deftest pile/section-actions
  '((:equal (pile-tests--copy-command)
     '(1 t t t ("line\nbreak||a '$b'" nil)))
    (:equal (pile-tests--clear-finished)
     '(((("first active" . nil)) (("second active" . nil)))
       2 (("reused" . nil))))
    (:equal (pile-tests--buffer-state)
     '((t t) t (nil nil nil) t t))))

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; pile-tests.el ends here
