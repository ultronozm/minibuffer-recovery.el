;;; minibuffer-recovery-test.el --- Recovery tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Paul D. Nelson

;; Author: Paul D. Nelson <ultrono@gmail.com>
;; Assisted-by: Codex:gpt-6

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

;;; Commentary:

;; Tests for minibuffer recording and recovery.  Interactive minibuffer
;; tests require a terminal Emacs; see README.org for the test commands.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'minibuffer-recovery)

(defmacro minibuffer-recovery-test--isolated (&rest body)
  "Run BODY with empty history and recording enabled."
  (declare (indent 0) (debug t))
  `(let ((minibuffer-recovery-history nil)
         (minibuffer-recovery-history-length 100)
         (minibuffer-exit-hook nil)
         (minibuffer-setup-hook nil)
         (minibuffer-recovery-mode nil))
     (unwind-protect
         (progn (minibuffer-recovery-mode 1) ,@body)
       (minibuffer-recovery-mode -1))))

(defun minibuffer-recovery-test--read (text &optional cancel history)
  "Read TEXT interactively, optionally CANCEL or specify HISTORY."
  (condition-case nil
      (minibuffer-with-setup-hook
          (lambda ()
            (insert text)
            (setq unread-command-events (list (if cancel 7 13))))
        (read-string "Input: " nil history))
    (quit nil)))

(ert-deftest minibuffer-recovery-prefix ()
  (let (seen)
    (cl-letf (((symbol-function 'next-history-element)
               (lambda (n) (push n seen)))
              ((symbol-function 'minibuffer-recovery-restore)
               (lambda () (push 'recover seen))))
      (dolist (arg '(nil (4) 4 -2 - (16)))
        (minibuffer-recovery-next-history arg)))
    (should (equal seen '(16 -1 -2 4 recover 1)))))

(ert-deftest minibuffer-recovery-mode-lifecycle ()
  (minibuffer-recovery-test--isolated
    (let ((binding (lookup-key minibuffer-local-map (kbd "M-n"))))
      (minibuffer-recovery-mode 1)
      (setq minibuffer-recovery-history '(("Prompt: " . "text")))
      (minibuffer-recovery-mode -1)
      (should minibuffer-recovery-history)
      (should (eq binding (lookup-key minibuffer-local-map (kbd "M-n"))))
      (minibuffer-recovery-clear)
      (should-not minibuffer-recovery-history))))

(ert-deftest minibuffer-recovery-recording ()
  (skip-unless (not noninteractive))
  (minibuffer-recovery-test--isolated
    (minibuffer-recovery-test--read "abandoned\nanswer" t)
    (should (equal minibuffer-recovery-history
                   '(("Input: " . "abandoned\nanswer"))))
    (minibuffer-recovery-test--read "accepted")
    (let ((before (copy-tree minibuffer-recovery-history)))
      (minibuffer-recovery-test--read "")
      (minibuffer-recovery-test--read "private" nil t)
      (let ((history-add-new-input nil))
        (minibuffer-recovery-test--read "unrecorded" t))
      (let ((read-hide-char ?*))
        (minibuffer-recovery-test--read "password" t))
      (let ((minibuffer-recovery-history-length 0))
        (minibuffer-recovery-test--read "disabled"))
      (should (equal before minibuffer-recovery-history)))
    (let ((minibuffer-recovery-history-length 2))
      (minibuffer-recovery-test--read "abandoned\nanswer" t)
      (minibuffer-recovery-test--read "newest")
      (should (equal minibuffer-recovery-history
                     '(("Input: " . "newest")
                       ("Input: " . "abandoned\nanswer")))))
    (let ((minibuffer-recovery-history-length 1))
      (minibuffer-recovery-test--read "newest")
      (should (equal minibuffer-recovery-history '(("Input: " . "newest")))))
    (minibuffer-recovery-mode -1)
    (minibuffer-recovery-test--read "not recorded" t)
    (should (equal minibuffer-recovery-history '(("Input: " . "newest"))))))

(ert-deftest minibuffer-recovery-restore-and-cancel ()
  (skip-unless (not noninteractive))
  (minibuffer-recovery-test--isolated
    (dolist (action '(restore cancel undo))
      (setq minibuffer-recovery-history '(("Old: " . "saved\ntext")))
      (let* ((map (copy-keymap minibuffer-local-map))
             (before (copy-tree minibuffer-recovery-history))
             ;; A command, so the recursive read begins inside the command loop.
             (recover
              (lambda ()
                (interactive)
                (minibuffer-with-setup-hook
                    (lambda ()
                      (setq unread-command-events
                            (list (if (eq action 'cancel) 7 13))))
                  (condition-case nil
                      (minibuffer-recovery-restore)
                    (quit nil)))
                (should (equal minibuffer-recovery-history before))
                (when (eq action 'undo) (undo 1))
                (setq unread-command-events (list 13)))))
        (define-key map (kbd "C-c r") recover)
        (should
         (equal
          (minibuffer-with-setup-hook
              (lambda ()
                (insert "current")
                (setq unread-command-events (listify-key-sequence (kbd "C-c r"))))
            (read-from-minibuffer "Destination: " nil map))
          (if (eq action 'restore) "saved\ntext" "current")))))))

;;; minibuffer-recovery-test.el ends here
