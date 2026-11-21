;;; action-proxy.el --- A proxy to homogenize actions in modes -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

(defvar action-proxy-actions
  '((treesit-fold-mode
     ((:open-all-folds . treesit-fold-open-all)
      (:close-all-folds . treesit-fold-close-all)
      (:toggle-fold . treesit-fold-toggle)
      (:open-fold . treesit-fold-open)
      (:open-fold-recursively . treesit-fold-open-recursively)
      (:close-fold . treesit-fold-close)))
    (hs-minor-mode
     ((:open-all-folds . hs-show-all)
      (:close-all-folds . hs-hide-all)
      (:toggle-fold . hs-toggle-hiding)
      (:open-fold . hs-show-block)
      (:close-fold . hs-hide-block)
      (:cycle-fold . hs-cycle)))
    (ts-fold-mode
     ((:open-all-fold . ts-fold-open-all)
      (:close-all-fold . ts-fold-close-all)
      (:toggle-fold . ts-fold-toggle)
      (:open-fold . ts-fold-open)
      (:open-fold-recursively . ts-fold-open-recursively)
      (:close-fold . ts-fold-close)))
    (vimish-fold-mode
     ((:open-all-fold . vimish-fold-unfold-all)
      (:close-all-fold . vimish-fold-refold-all)
      (:toggle-fold . vimish-fold-toggle)
      (:open-fold . vimish-fold-unfold)
      (:open-fold-recursively . vimish-fold-unfold)
      (:close-fold . vimish-fold-refold)))
    (profiler-report-mode
     ((:toggle-fold . profiler-report-toggle-entry)
      (:open-fold . profiler-report-expand-entry)
      (:close-fold . profiler-report-collapse-entry)))
    (outline-minor-mode
     ((:open-all-folds . outline-open-all)
      (:close-all-folds . outline-close-all)
      (:toggle-fold . outline-toggle-children)
      (:open-fold . outline-open)
      (:cycle-fold . outline-cycle)
      (:open-fold-recursively . outline-show-subtree)
      (:close-fold . outline-close)))
    (org-mode
     ((:open-all-folds . org-fold-show-all)
      (:close-all-folds . org-hide-sublevels)
      (:toggle-fold . org-fold-hide-block-toggle)
      (:open-fold . org-show-entry)
      (:cycle-fold . org-cycle)
      (:open-fold-recursively .  org-hide-sublevels)
      (:close-fold . org-hide-entry))))
  "This is the list of actions organized by mode.

This list will be used when one of the action functions
is called. The bound action functions simply search this
list of modes and actions to find the appropriate action
for the current buffer.

It is not necessary to define actions which have no
function to be found in a mode.")

(defvar action-proxy-action-keybinds
  '((:open-all-folds . "O")
    (:close-all-folds . "C")
    (:toggle-fold . "t")
    (:open-fold . "o")
    (:cycle-fold . "c")
    (:open-fold-recursively ."r")
    (:close-fold . "c"))
  "A master list of actions to generate a keymap.
Each entry should be an action keyword followed by
the keybinding to put in the generated keymap.

If an action is missing from this list, the function will
still be created but will not be a part of the generated
map.

The intention is to build a reasonable keymap that
can then be assigned a prefix for use in the system.")

(defun action-proxy-action-keywords ()
  "Gives a unique list of all action keywords known."
  (thread-last
    (map-values action-proxy-actions)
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

(defun action-proxy-test-find-action (&optional action)
  "Find an ACTION interactively for testing."
  (interactive)
  (let ((action (or action
                    (intern (completing-read "Action: " (action-proxy-action-keywords))))))
    (message "Action found: %s" (action-proxy-find-action action action-proxy-actions))))

(defun action-proxy-test-matching-modes ()
  "Test matching modes interactively."
  (interactive)
  (message "Matching modes %s" (action-proxy-matching-modes action-proxy-actions)))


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
        (action-proxy-action-keywords)))

(defun action-proxy-make-function-name (prefix action-keyword)
  "Format PREFIX and ACTION_KEYWORD into a function name.

Removes the `:' from the keyword and puts a hyphen between
them. "
  (intern
   (format "%s-%s" prefix
           (substring (symbol-name action-keyword) 1))))

(defun action-proxy-make-action-function (prefix action-keyword action-list)
  "create an action function for the Action-keyword.
PREFIX is the name to use as the function name prefix.
This should be the name of your package.
ACTION-KEYWORD is the keyword to create the function for.
ACTION-LIST is the variable that your action-list is kept in."
  (let* ((function-name (action-proxy-make-function-name prefix action-keyword))
         (doc-string (format "A %s function to do action %s"
                             prefix action-keyword)))
    (defalias function-name
      (lambda ()
        (interactive)
        (action-proxy-doit action-keyword action-list-name))
      doc-string) ))

(defun action-proxy-doit (action action-list)
  "Call the first ACTION function which matches a mode in the current buffer.

Searches for any action in the ACTIONS-LIST which matches a mode
in the current buffer's modes. Will call the first function if more than
one action is found."

  (let ((action (action-proxy-find-action action action-list))
        (function (cdar action)))
    (when function
      (funcall function))))

(defun action-proxy-make-keymap (prefix action-keybind-list)
  "Generate a keymap from ACTION-KEYBIND-LIST.

Each action keyword has a generated function.
This function generates a keymap to those functions."

  (thread-last
    action-keybind-list
    (mapcar
     (lambda (action-keybind)
       (list (cdr action-keybind)
             (action-proxy-make-function-name prefix
                                  (car action-keybind)))))
    flatten-list
    (apply 'define-keymap)))

(defun action-proxy-build (prefix action-list keymap-actions)
  "Make the functions and keymap.
Action functions will created with names starting with PREFIX.
Using a unique list of keywords from ACTION-LIST.
The keymap will be built and returned using the
actions and keybindings listed in KEYMAP-ACTIONS."

  (action-proxy-make-keyword-functions prefix action-list)
  (action-proxy-make-keymap prefix keymap-actions))

(provide 'action-proxy)
;;; action-proxy.el ends here
