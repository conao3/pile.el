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


;; (provide 'pile-tests)

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; pile-tests.el ends here
