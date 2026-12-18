;;; ielm-plus.el --- Ehanced navigation for ielm and elisp buffers.  -*- lexical-binding: t; -*-

;;; Commentary:
;;  Functions and variables to make navigating between elisp and ielm buffers nicer.

;; Copyright (©) 2026 Mark W. Naylor

;; Author: Mark W. Naylor <mark.naylor.1701@gmail.com>
;; Version: 0.5
;; Package-Requires: ((emacs "30.0"))
;; Keywords: ielm
;; URL: http://example.com/jrhacker/superfrobnicate
;; File:  ielm-plus.el
;; Date:  2026-Feb-27



;; TODO: Add code (modify data structure) so that jump from repl goes to the
;; window issuing the jump from. Currently jumps to the window (if any) of the
;; first one found that matches the buffer.



;;; Code:

;; Needed because of key binding to inferior-emacs-lisp-mode-map will cause an
;; error if this require doesn't pull in its definition.0
(require 'ielm)


;; Values

(defcustom ns--split-vertical-flag
  t
  "Controls whether window splits are done top/bottom or left/right. A non-nil
  will split vertically; a nil value will split horizontally."
  :type 'boolean)

(defvar ns--elisp-buffers-windows
  ()
  "Track the buffers and associated  to return to from the ielm repl.")


;; Functions
;; Public

(defun ns-toggle-split-vertical ()
  "Change the orientation of window splitting."
  (interactive)
  (setq ns--split-vertical-flag (not ns--split-vertical-flag)))

(defun ns-jump-to-ielm ()
  "This function activates an ielm window.

Creates the window if it does not exist. Will create the *ielm* buffer
if necessary."
  (interactive)
  (setq ns--elisp-buffers-windows (ns--cons (ns--current-buffer-window) ns--elisp-buffers-windows))
  (let* ((buffer (get-buffer-create "*ielm*"))
         (mode   (progn (set-buffer buffer) major-mode)))
    (unless (equal mode 'inferior-emacs-lisp-mode)
      (ielm buffer))
    (push (list buffer (get-buffer-window buffer t)) ns--elisp-buffers-windows)
    (ns--activate-buffer-window)))

(defun ns-jump-to-elisp ()
  "This function activates a elisp window, maybe.

If an elisp buffer, that was a source of a jump to the ielm window,
still exists, jump to that buffer, creating a new window if necessary."
  (interactive)
  ;; Ensure that all the buffers on the stack are still live.
  (setq ns--elisp-buffers-windows (seq-filter #'ns--buffer-live-p ns--elisp-buffers-windows))
  (when-let* ((buffer-window (pop ns--elisp-buffers-windows))) ; The first live buffer.
    ;; Currently gets what ever window happens to be firs.
    (ns--activate-buffer-window (first buffer-window))))

(define-key emacs-lisp-mode-map (kbd "C-c C-z")            #'ns-jump-to-ielm)
(define-key lisp-interaction-mode-map (kbd "C-c C-z")      #'ns-jump-to-ielm)
(define-key inferior-emacs-lisp-mode-map (kbd "C-c C-z")   #'ns-jump-to-elisp)


;; Private

(defun ns--activate-buffer-window (buffer-or-name)
  "If the buffer is live, activate its window, if any. Create a new
window (possibly a new frame) if necessary."
  (when-let* ((buffer (get-buffer buffer-or-name)))
    (let (window)
      (cond
       ((setq window (get-buffer-window buffer))
        (select-window window))

       ((setq window (get-buffer-window buffer 0))
        (progn
          (select-window window)
          (select-frame-set-input-focus (window-frame window))
          window))

       ((condition-case nil
            (setq window (split-window))
          (error nil))
        (prog1
            (select-window window)
          (switch-to-buffer buffer)))

       (t
        (let ((frame (make-frame)))
          (select-frame-set-input-focus frame)
          (switch-to-buffer buffer)
          (selected-window)))))))

(defun ns--activate-buffer-window ()
  "If the buffer is live, activate its window, if any. Create a new
window (possibly a new frame) if necessary."
  (if-let* ((bw (cl-first ns--elisp-buffers-windows))
            (b  (cl-first bw))
            (w  (cl-second bw)))
    (cond
     ((window-live-p w)
      (progn (select-window w)
             (select-frame-set-input-focus (window-frame w))
             w))
     ;;(condition-2 body-2)
     (t nil))
    )
)

;; (defun ns--window-buffer-name (&optional obj)
;;   "If OBJ is a window, return the name of its buffer."
;;   (when (or (null obj)
;;             (windowp obj))
;;     (buffer-name (window-buffer obj))))

(defun ns--split-window-before (&optional win)
  "This function will create a new window. Splits WIN if supplied.

Depending upon ielm-plus--split-vertical-flag, the new window will
either be above or to the left of the current window."
  (split-window
   win
   nil
   (if ns--split-vertical-flag 'above 'left)))

(defun ns--split-window-after (&optional win)
  "This function will create a new window. It splits WIN, if supplied.

Depending upon the ielm-plus--split-vertical-flag, the new window will
either be below or to the right of the current window."
  (if ns--split-vertical-flag
      (split-window-vertically nil win)
    (split-window-horizontally nil win)))

(defun ns--cons (newelt place)
  "If NEWELT is not the first item of PLACE, push it onto the stack."
  (if (not (equal newelt (cl-first place)))
    (cons newelt place)
    place))

;;TODO: Schedule for delete.
;; (defun ns--buffer-in-window (obj)
;;   "Return OBJ if it is a buffer and belongs to an active window?"
;;   (when (bufferp obj)
;;     (cl-first (member obj (mapcar #'window-buffer (window-list))))))

(defun ns--buffer-match-p (obj buffer-or-name)
  "Does OBJ contain the buffer identified by BUFFER-OR-NAME?"
  (let ((bfr (get-buffer buffer-or-name)))
    (eq bfr (cl-first obj))))

(defun ns--matching-buffers-windows (buffer-or-name)
  "From the buffer-window structures, retrieve the ones matching
BUFFER-OR-NAME."
  (let* ((filter (lambda (x) (ns--buffer-match-p x buffer-or-name))))
   (seq-filter filter ns--elisp-buffers-windows)))

(defun ns--current-buffer-window ()
  "Create structure that captures a buffer and the window it is displayed in."
  (list (current-buffer) (selected-window)))

(defun ns--buffer-live-p (pair)
  "Does the buffer-window PAIR refer to a live buffer?"
  (buffer-live-p (first pair)))



;; ------------------------------------------------------------------------------
;; BSD 3-Clause License

;; Copyright © 2026, Mark W. Naylor
;; All rights reserved.

;; Redistribution and use in source and binary forms, with or without
;; modification, are permitted provided that the following conditions are met:

;; 1. Redistributions of source code must retain the above copyright notice, this
;;    list of conditions and the following disclaimer.

;; 2. Redistributions in binary form must reproduce the above copyright notice,
;;    this list of conditions and the following disclaimer in the documentation
;;    and/or other materials provided with the distribution.

;; 3. Neither the name of the copyright holder nor the names of its
;;    contributors may be used to endorse or promote products derived from
;;    this software without specific prior written permission.

;; THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"
;; AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
;; IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
;; DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE
;; FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL
;; DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR
;; SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
;; CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY,
;; OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
;; OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.

;; https://opensource.org/licenses/BSD-3-Clause

(provide 'ielm-plus)

;; Local Variables:
;; read-symbol-shorthands: (("ns-" . "ielm-plus-"))
;; End:

;;; ielm-plus.el ends here
