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


;;; Code:

;; Needed because of key binding to inferior-emacs-lisp-mode-map will cause an
;; error if this require doesn't pull in its definition.
(require 'ielm)

(require 'mwn-macros)


;;; TODO: Manage the widdow splitting control values in via closure.


;; Values

(defvar ns--elisp-buffers
  ()
  "Track the buffer(s) to return to from the ielm repl.")

(defvar ns--directions
  '(vertical horizontal longest)
  "Structure controlling splitting options.")


;; Functions
;; Public

(defmacro push-unless-first (newelt place)
  "Push NEWELT onto PLACE unless it is already at the head."
  (let ((this-elt (gensym)))
    `(let ((,this-elt ,newelt))
       (if-not (equal ,this-elt (cl-first ,place))
               (push ,this-elt ,place)
               ,place))))

(defmacro pop-but-last (place)
  "If there are more than one item in the list, pop and return the head. If
only one item, preserve the stack and return the item."
  `(if (cdr ,place)
       (pop ,place)
     (cl-first ,place)))

(defun ns-rotate-directions ()
  "Change the prefered splitting method for `'split-window-sensibly' and
`pop-to-buffer'. Regenerate the splitter and popper functions."
  (interactive)
  (setq
   split-window-preferred-direction
   (cl-first
    (setq ns--directions
          (append (cdr ns--directions)
                  (list (cl-first ns--directions))))))
  (ns--gen-functions)
  ns--directions)

(defun ns-jump-to-ielm ()
  "This function activates an ielm window.

Creates the window if it does not exist. Will create the *ielm* buffer
if necessary."
  (interactive)
  (push-unless-first (current-buffer) ns--elisp-buffers)
  (let* ((buffer (get-buffer-create "*ielm*"))
         (mode   (progn (set-buffer buffer) major-mode)))
    (unless (equal mode 'inferior-emacs-lisp-mode)
      (ielm buffer))
    (pop-to-buffer buffer)))

(defun ns-jump-to-elisp ()
  "This function activates a elisp window.

If an elisp buffer, that was a source of a jump to the ielm window,
still exists, pop to that buffer."
  (interactive)
  ;; Ensure that all the buffers on the stack are still live.
  (setq ns--elisp-buffers (seq-filter #'buffer-live-p ns--elisp-buffers))
  (when-let* ((buffer (pop-but-last ns--elisp-buffers))) ; The first live buffer.
    (pop-to-buffer buffer)))

(define-key emacs-lisp-mode-map (kbd "C-c C-z")            #'ns-jump-to-ielm)
(define-key lisp-interaction-mode-map (kbd "C-c C-z")      #'ns-jump-to-ielm)
(define-key inferior-emacs-lisp-mode-map (kbd "C-c C-z")   #'ns-jump-to-elisp)


;; Private

;; Values

(defvar ns--preferred-width 31 "Minimum width for splitting.")

(defvar ns--preferred-height 10 "Minimum height for splitting.")

;; Functions/macros

(defun ns--buffer-in-window (obj)
  "Return OBJ if it is a buffer and belongs to an active window?"
  (when (bufferp obj)
    (cl-first (member obj (mapcar #'window-buffer (window-list))))))

(defun ns--split-window-wrapper (fnc &optional direction width height)
  "Create a splitting function that temporarily rebinds the dynamic variables
that control behavior."
  (lambda (&rest args)
    (let ((old-direction split-window-preferred-direction)
          (old-width     split-width-threshold)
          (old-height    split-height-threshold))
      (setf split-window-preferred-direction (or direction old-direction)
            split-width-threshold            (or width     old-width)
            split-height-threshold           (or height    old-height))
      (condition-case nil
        (apply fnc args)
        (t
         (setf split-window-preferred-direction old-direction
               split-width-threshold            old-width
               split-height-threshold           old-height))))))

(defun ns--builder (sym fnc)
  "Given a symbol and a function, create a window splitter function on that symbol."
  (defalias
    sym
    (ns--split-window-wrapper
     fnc
     (cl-first ns--directions)
     ns--preferred-width
     ns--preferred-height)))

(defun ns--splitter ()
  "Create the splitter function."
  (ns--builder
   'ns--split-window-sensibly+
   #'split-window-sensibly))

(defun ns--popper ()
  "Create the popper function."
  (ns--builder
   'ns--pop-to-buffer+
   #'pop-to-buffer))

(defun ns--gen-functions ()
  "Create the splitter and popper functions."
  (ns--splitter)
  (ns--popper))

;; Initialize the dynamically generated functions.
(ns--gen-functions)

;; ------------------------------------------------------------------------------
;; scratch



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
