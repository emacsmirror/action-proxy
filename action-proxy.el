;;; action-proxy.el --- A proxy to homogenize actions in modes -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Erica Lina Qi (Zenie) <EricaLinaQi@posteo.com>

;; Author: Erica Lina Qi (Zenie) <EricaLinaQi@posteo.com> <erica@Abeille>
;; Package-Requires: ((emacs "29.1"))
;; Keywords: convenience
;; URL: https://codeberg.org/ZeniesQis/
;; Version: 0.5
;; SPDX-License-Identifier: GPL-3.0-or-later
;; separator: -
;;

;; This program is free software; you can redistribute it and/or
;; modify it under the terms of the GNU General Public License as
;; published by the Free Software Foundation, either version 3 of
;; the License, or (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.
;; If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Action proxy provides a way to map a single keybind to similar
;; actions defined by different modes. The initial use was to
;; create a single key to do folding actions no matter which folding
;; minor mode you might be using. These modes are not used simultanously,
;; but individually, in accordance with the type of file being edited.
;;
;; Action proxy maps actions to functions by modes. It generates functions
;; and keymaps based on the action keywords.  These functions are simply
;; a look up into the action list.

;; These functions first look for modes in the current buffer for which
;; the provided action-list has actions. It then searches for actions
;; within that narrowed mode list. If more than one action is found
;; there will be a message, but in any case the function for the first
;; action found will will be called interactively.
;;
;; An comprehensive example of using Action-proxy is the package
;; Paravent which creates a unified keymap interface to multiple folding
;; minor modes. https://codeberg.org/ZeniesQis/paravent.git.

;;; Code:

(defvar action-proxy-actions
  '()
  "This is the list of actions organized by mode.

This list is here for testing and development only.
A package using `Action-proxy' should provide their
own list when calling `action-proxy-build'.

This list will be used when one of the action functions
is called. The bound action functions simply search this
list of modes and actions to find the appropriate action
for the current buffer.

A mode entry should look something like this.
Action keywords can be anything, and the function should
be interactive and defined in the mode.

(hs-minor-mode
     ((:open-all . hs-show-all)
      (:close-all . hs-hide-all)
      (:toggle . hs-toggle-hiding)
      (:open . hs-show-block)
      (:close . hs-hide-block)
      (:cycle . hs-cycle)))

It is not necessary to define actions which have no
function to be found in a mode.")

(defvar action-proxy-action-keybinds
  '()
  "A master list of actions to generate a keymap.

This list is here for testing and development only.

A package using `Action-proxy' should provide their
own list when calling `action-proxy-build'.

Each entry should be an action keyword followed by
the keybinding to put in the generated keymap.

Here is an example list.

'((:open-all-folds . \"O\")
    (:close-all-folds . \"C\")
    (:toggle-fold . \"t\")
    (:open-fold . \"o\")
    (:cycle-fold . \"c\")
    (:open-fold-recursively . \"r\")
    (:close-fold . \"c\"))

If an action is missing from this list, the function will
still be created but will not be a part of the generated
map.

The intention is to build a reasonable keymap that
can then be assigned a prefix for use in the system.")

(require 'subr-x)
(require 'map)

(defun action-proxy-action-keywords (actions)
  "Gives a unique list of all action keywords in ACTIONS."
  (thread-last
    (map-values actions)
    (apply 'append)
    (mapcar 'map-keys)
    flatten-list
    seq-uniq))

(defun action-proxy-action-modes (action-list)
  "Give a unique list of modes in ACTION-LIST which have actions."
  (map-keys action-list))

(defun action-proxy-actions-in-mode (mode action-list)
  "Give the list of actions in ACTION-LIST for a given MODE."
  (car (alist-get mode action-list)))

(defun action-proxy-find-mode-action (mode action action-list)
  "Search a MODE's actions in ACTION-LIST for ACTION and return the function."
  (alist-get action
             (action-proxy-actions-in-mode mode action-list)))

(defun action-proxy-has-mode (modename buffer-modes)
  "Returns the MODE if MODENAME is in the BUFFER-MODES list."
  (cl-some (lambda (mode)
             (when (eq mode modename)
               mode))
           buffer-modes))

(defun action-proxy-matching-modes (action-list)
  "Find all `action-proxy' modes ACTION-LIST for the current buffer."
  (let ((buffer-modes (append (list major-mode)
                              local-minor-modes)))
    (thread-last
      (action-proxy-action-modes action-list)
      (mapcar (lambda (mode)
                (action-proxy-has-mode mode buffer-modes)))
      (remove nil))))

(defun action-proxy-find-action (action action-list)
  "Find an ACTION in ACTION-LIST for a matching mode in the current buffer."
  (let* ((modes (action-proxy-matching-modes action-list))
         (actions
          (mapcar (lambda (mode)
                    (action-proxy-find-mode-action mode action action-list))
                  modes)))
    (when (< 1 (length actions))
      (message
       "Action-proxy: Warning: more than one action found for %s in %s"
       action modes))
    ;; first action wins. Hopefully there is only one.
    (car actions)))

;; Testing with Paravent-actions.
;;
;; (defun action-proxy-test-find-action (&optional action)
;;   "Find an ACTION interactively for testing."
;;   (interactive)
;;   (let ((action (or action
;;                     (intern
;;                      (completing-read
;;                       "Action: "
;;                       (action-proxy-action-keywords action-list))))))
;;     (message "Action found: %s" (action-proxy-find-action action paravent-actions))))

;; (defun action-proxy-test-matching-modes ()
;;   "Test matching modes interactively."
;;   (interactive)
;;   (message "Matching modes %s" (action-proxy-matching-modes paravent-actions)))


(defun action-proxy-make-keyword-functions (prefix action-list)
  "Creates an action function using PREFIX for each keyword known.
Searches ACTION-LIST to create a unique list of keywords.

These are the functions which can be bound to keys and
used as normal. These same function names will be used
when generating the keymap.

Each function will simply ask for an action function which
matches one of the current buffers modes.

If a function for that action and a current mode that function
will be called."

  (mapc (lambda (action-keyword)
          (action-proxy-make-action-function prefix action-keyword action-list))
        (action-proxy-action-keywords action-list)))

(defun action-proxy-make-function-name (prefix action-keyword)
  "Format PREFIX and ACTION-KEYWORD into a function name.

Removes the `:' from the keyword and puts a hyphen between
them."
  (intern
   (format "%s-%s" prefix
           (substring (symbol-name action-keyword) 1))))

(defun action-proxy-make-action-function (prefix action-keyword action-list)
  "Create an action function for the Action-keyword.
PREFIX is the name to use as the function name prefix.
This should be the name of your package.
ACTION-KEYWORD is the keyword to create the function for.
ACTION-LIST is the variable that your action-list is kept in."
  (let* ((function-name (action-proxy-make-function-name prefix action-keyword))
         (doc-string (format "A %s function to do action %s"
                             prefix action-keyword)))
    (message "making function %s" function-name)
    (defalias function-name
      #'(lambda ()
          (interactive)
          (action-proxy-doit action-keyword action-list))
      doc-string) ))

(defun action-proxy-doit (action action-list)
  "Call the first ACTION function which matches a mode in the current buffer.

Searches for any action in the ACTION-LIST which matches a mode
in the current buffer's modes. Will call the first function if more than
one action is found. All functions must be interactive."

  (let* ((function (action-proxy-find-action action action-list)))
    (when function
      (call-interactively function))))

(defun action-proxy-make-keymap (prefix action-keybind-list sparse-keymap)
  "Fill SPARSE-KEYMAP with entries from ACTION-KEYBIND-LIST.

Each action keyword has a generated function named
with PREFIX and action keyword.
This function generates a keymap to those functions."

  (thread-last
    action-keybind-list
    (mapcar
     (lambda (action-keybind)
       (list (cdr action-keybind)
             (action-proxy-make-function-name prefix
                                  (car action-keybind)))))
    flatten-list
    (apply 'define-keymap :keymap sparse-keymap)))

(defun action-proxy-build (prefix action-list keymap-actions sparse-keymap)
  "Make the functions and fill the SPARSE-KEYMAP.
Action functions will created with names starting with PREFIX.
Using a unique list of keywords from ACTION-LIST.
The keymap will be built and returned using the
actions and keybindings listed in KEYMAP-ACTIONS."

  (action-proxy-make-keyword-functions prefix action-list)
  (action-proxy-make-keymap prefix keymap-actions sparse-keymap))

(provide 'action-proxy)
;;; action-proxy.el ends here
