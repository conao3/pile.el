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
  (unwind-protect
      (let ((deadline (+ (float-time) 10)))
        (dolist (command commands)
          (pile-make-process command))
        (with-current-buffer "*pile*"
          (let ((sections (oref pile-root-section children)))
            (while (and (seq-some (lambda (section)
                                    (string= "run" (pile-tests--code section)))
                                  sections)
                        (< (float-time) deadline))
              (accept-process-output nil 0.05))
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
     (pile-tests--outputs
      '("sh" "-c" "echo a1; sleep 0.3; echo a2; sleep 0.3; echo a3")
      '("sh" "-c" "sleep 0.15; echo b1; sleep 0.3; echo b2")
      '("sh" "-c" "echo c1; sleep 0.2; echo c2; exit 1"))
     '(("a1" "a2" "a3") ("b1" "b2") ("c1" "c2")))
    (:equal
     (pile-tests--run
      '("sh" "-c" "printf '\\033[31ma1\\n'; sleep 0.4")
      '("sh" "-c" "sleep 0.2; echo b1"))
     '(("0" pile-process-ok (("a1" . t)))
       ("0" pile-process-ok (("b1" . nil)))))
    (:equal
     (pile-tests--run
      '("sh" "-c" "printf '\\033[31ma1\\n'; sleep 0.3; printf 'a2\\033[0m\\n'; sleep 0.3; echo a3"))
     '(("0" pile-process-ok (("a1" . t) ("a2" . t) ("a3" . nil)))))
    (:equal
     (pile-tests--run
      '("sh" "-c" "printf '\\033[31ma1\\n'; sleep 0.3; printf 'a2\\n'; sleep 0.3; printf '\\033[0ma3\\n'")
      '("sh" "-c" "sleep 0.15; echo b1; sleep 0.3; echo b2"))
     '(("0" pile-process-ok (("a1" . t) ("a2" . t) ("a3" . nil)))
       ("0" pile-process-ok (("b1" . nil) ("b2" . nil)))))))

(defun pile-tests--wait (predicate)
  "Wait for PREDICATE or signal a timeout."
  (let ((deadline (+ (float-time) 10)))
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
    (:equal (pile-tests--chunk-boundaries) '(t t nil (("independent" . nil) ("don!" . nil))))
    (:equal (pile-tests--promise-output) '(("ok" nil) t ("diagnostic" nil)))))


;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; pile-tests.el ends here
