;;; minibuffer-recovery.el --- Recover unfinished minibuffer input  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Paul D. Nelson

;; Author: Paul D. Nelson <ultrono@gmail.com>
;; Maintainer: Paul D. Nelson <ultrono@gmail.com>
;; Version: 0.1.0
;; URL: https://github.com/ultronozm/minibuffer-recovery.el
;; Package-Requires: ((emacs "29.1"))
;; Keywords: convenience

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

;; Preserve minibuffer input, including answers cancelled with C-g.
;; Enable `minibuffer-recovery-mode', then use `minibuffer-recovery-restore'
;; from a minibuffer to choose and restore a saved answer.  Ordinary text
;; prompts work as well as completion prompts.  No keys are bound by default.
;;
;; Optional binding: plain C-u M-n restores input; other prefixes retain
;; their normal numeric meaning:
;; (keymap-set minibuffer-local-map "M-n" #'minibuffer-recovery-next-history)
;;
;; History stays in memory unless you explicitly arrange persistence.
;; Password prompts and prompts which disable history are excluded.

;;; Code:

(defgroup minibuffer-recovery nil
  "Recover unfinished minibuffer input."
  :group 'minibuffer
  :prefix "minibuffer-recovery-")

(defcustom minibuffer-recovery-history-length 100
  "Maximum number of inputs to retain.
Zero disables recording.  The limit is applied when saving input."
  :type 'natnum)

(defvar minibuffer-recovery-history nil
  "Saved (PROMPT . TEXT) pairs, newest first.
Both accepted and cancelled input are saved.  Identical pairs are moved
to the front.  This variable is not registered with Savehist.")

(defun minibuffer-recovery--save ()
  "Save minibuffer input before it is erased, even on quit."
  (when (and (> minibuffer-recovery-history-length 0)
             (not (eq minibuffer-history-variable t))
             history-add-new-input
             (not (bound-and-true-p read-hide-char))
             (not (bound-and-true-p read-passwd-mode)))
    (let ((text (minibuffer-contents-no-properties)))
      (unless (equal text "")
        (let ((history-delete-duplicates t))
          (add-to-history
           'minibuffer-recovery-history
           (cons (substring-no-properties (minibuffer-prompt)) text)
           minibuffer-recovery-history-length t))))))

;;;###autoload
(defun minibuffer-recovery-restore ()
  "Choose saved input and replace the active minibuffer contents with it.
Choices show the original prompt and text, newest first.  Text can be
restored into a different prompt.  Cancelling the chooser leaves the
current input alone.  Replacement can be undone normally."
  (interactive)
  (let ((window (active-minibuffer-window)))
    (unless (and window (eq (current-buffer) (window-buffer window)))
      (user-error "Use this command in an active minibuffer")))
  (unless minibuffer-recovery-history
    (user-error "No saved minibuffer input"))
  (let* ((index 0)
         (choices
          (mapcar (lambda (entry)
                    (cons (format "%d. %s %S" (setq index (1+ index))
                                  (car entry) (cdr entry))
                          (cdr entry)))
                  minibuffer-recovery-history))
         (enable-recursive-minibuffers t)
         (choice
          (completing-read
           "Recover input: "
           (lambda (string predicate action)
             (if (eq action 'metadata)
                 '(metadata (display-sort-function . identity)
                            (cycle-sort-function . identity))
               (complete-with-action action choices string predicate)))
           nil t nil t (caar choices))))
    (undo-boundary)
    (atomic-change-group
      (delete-minibuffer-contents)
      (insert (cdr (assoc choice choices))))
    (undo-boundary)))

;;;###autoload
(defun minibuffer-recovery-next-history (arg)
  "Recover input with a plain universal prefix; otherwise move through history.
ARG retains its usual numeric meaning for all other prefix arguments.
This is an optional replacement for `next-history-element'."
  (interactive "P")
  (if (equal arg '(4))
      (minibuffer-recovery-restore)
    (next-history-element (prefix-numeric-value arg))))

;;;###autoload
(defun minibuffer-recovery-clear ()
  "Forget all saved minibuffer input."
  (interactive)
  (setq minibuffer-recovery-history nil))

;;;###autoload
(define-minor-mode minibuffer-recovery-mode
  "Save minibuffer input for recovery, including cancelled input.
This global mode installs no key bindings.  Use
`minibuffer-recovery-restore' in a minibuffer to retrieve saved input.
Disabling the mode stops recording but keeps existing history; use
`minibuffer-recovery-clear' to forget it."
  :global t
  :group 'minibuffer-recovery
  (if minibuffer-recovery-mode
      (add-hook 'minibuffer-exit-hook #'minibuffer-recovery--save)
    (remove-hook 'minibuffer-exit-hook #'minibuffer-recovery--save)))

(provide 'minibuffer-recovery)
;;; minibuffer-recovery.el ends here
