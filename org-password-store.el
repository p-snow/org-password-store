;;; org-password-store.el --- Manage passwordsManage passwords in Org-mode files with the password-store backend -*- lexical-binding: t -*-

;; Author: p-snow
;; Version: 0.0.1
;; Package-Requires: ((emacs "26.1") (org "9.0") (password-store "1.7.4"))
;; Homepage: https://github.com/p-snow/org-password-store
;; Keywords: convenience, data

;; This file is not part of GNU Emacs

;; This program is free software: you can redistribute it and/or modify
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

;; Manage passwords in Org-mode files with the password-store backend.

;;; Code:

(require 'password-store)

(defcustom org-password-store-property "PASSWORD_STORE"
  "Property used in org-password-store feature to get password-store entry name attached to current org entry.")

(defmacro org-password-store-entry (entry &rest body)
  "Eval BODY that can refer password-store ENTRY."
  (declare (indent defun))
  `(let ((entry (or ,entry
                    (when (derived-mode-p 'org-mode) (org-entry-get (point) org-password-store-property))
                    (password-store--completing-read t))))
     ,@body))

(defmacro org-password-store-entry-field (entry field &rest body)
  "Eval BODY which can refer password-store ENTRY and FIELD..

Plus, OBDY can refer value of FIELD named field-value."
  (declare (indent defun))
  `(let* ((entry (or ,entry
                     (when (derived-mode-p 'org-mode) (org-entry-get (point) org-password-store-property))
                     (password-store--completing-read t)))
          (field (or ,field
                     (password-store-read-field entry)))
          (field-value (password-store-get-field entry
                                                 (or (and (string= field "secret")
                                                          'secret)
                                                     (and (stringp field)
                                                          field)))))
     ,@body))

(defun org-password-store-copy ()
  "Add the secret to system clipboard and the login name to primary `x-selection'.

`password-store-copy' is responsible for managing the kill ring."
  (interactive)
  (org-password-store-entry-field nil "login"
                                  (let ((select-enable-clipboard t)
                                        (select-enable-primary nil))
                                    (gui-select-text (password-store-get entry)))
                                  (let ((select-enable-clipboard nil)
                                        (select-enable-primary t))
                                    (gui-select-text (or (password-store-get-field entry "login")
                                                         (password-store-get-field entry "email")
                                                         (nth 1 (password-store-parse-entry entry)))))
                                  (message "LOGIN NAME => X-SEL, SECRET => CLIPBOARD")))

(defun org-password-store-copy-field ()
  "Add field for entry into the kill ring.

entry and field is determined by appropriate manner."
  (interactive)
  (org-password-store-entry-field nil nil
                                  (password-store-copy-field entry field)))

(defun org-password-store-url (&optional arg)
  "Browse url stored in entry by appropriate manner determined by ARG."
  (interactive "P")
  (org-password-store-entry-field nil "url"
                                  (browse-url field-value)))

(defun org-password-store-show-field ()
  "Show a field value in the minibuffer.

Password-store entry and field used to derive this value are from org property
or selected by user."
  (interactive)
  (org-password-store-entry-field nil nil
                                  (message "%s: %s" field field-value)))

(defun org-password-store-create ()
  (interactive)
  (let* ((input (read-string "Entry-name or URL: "))
         (domain (when (string-match-p browse-url-button-regexp input)
                   (string-trim-right
                    (shell-command-to-string (format "echo %s | awk -F[/:] '{print $4}'"
                                                     (shell-quote-argument input)))))))
    (org-password-store-entry (cond
                               ((> (length domain) 0) domain)
                               (input))
                              (when (derived-mode-p 'org-mode)
                                (org-entry-put (point) org-password-store-property entry))
                              (password-store-edit entry))))

;;;###autoload
(defun org-password-store-edit ()
  (interactive)
  (org-password-store-entry nil
                            (password-store-edit entry)))

;; TODO: make org-password-store-insert as soon after
;;     : password-store--run-insert has been implemented

(defun org-password-store-remove ()
  (interactive)
  (org-password-store-entry nil
                            (password-store-remove entry)
                            (when (derived-mode-p 'org-mode)
                              (org-entry-delete (point) org-password-store-property))))

(defun org-password-store-web-login ()
  "Open url for the entry at point.

Additionally the login name and the secret are saved in X selection and clipboard respectively."
  (interactive)
  (org-password-store-copy)
  (funcall-interactively #'org-password-store-url '(16)))

(advice-add #'password-store-clear :before #'org-password-store-clear)

(defun org-password-store-clear (&optional field)
  "Overwrite clipboard data so that password once saved in clipboard is deleted
 for security risk.

FIELD originally for messaging is ignored in this function."
  (interactive)
  (when password-store-kill-ring-pointer
    (kill-new "")
    (setcar kill-ring-yank-pointer "")))

(provide 'org-password-store)

;;; org-password-store.el ends here
