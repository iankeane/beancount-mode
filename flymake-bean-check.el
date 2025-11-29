;;; flymake-bean-check.el --- A Flymake backend for bean-check -*- lexical-binding: t -*-

;; Copyright (C) 2023 Akira Komamura

;; Author: Akira Komamura <akira.komamura@gmail.com>
;; Version: 0.1
;; Package-Requires: ((emacs "27.1"))
;; Keywords: languages tools
;; URL: https://github.com/akirak/flymake-bean-check

;; This file is not part of GNU Emacs.

;;; License:

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; This library provides a flymake backend for bean-check
;; <https://beancount.github.io/docs/running_beancount_and_generating_reports.html#bean-check>.

;; To use this library, run `flymake-bean-check-enable' in the file buffer of a
;; beancount journal. A recommended way is to add the function to
;; `beancount-mode-hook'.

;;; Code:

(defgroup flymake-bean-check nil
  "A Flymake backend for bean-check."
  :group 'flymake
  :group 'beancount-mode)

(defconst flymake-bean-check-location-regexp
  (rx bol (not (any blank)) (*? anything)
      ":" (group (+ digit)) ":"
      (+ blank)
      (group (+ nonl))))

(defcustom flymake-bean-check-executable "bean-check"
  "Executable file of bean-check."
  :type 'file)

(defcustom flymake-bean-check-main-file nil
  "Main beancount ledger file to check (relative to project root).
When set, flymake will search parent directories for this file and check
it instead of the current file. This allows multi-file projects with
`include` statements to work correctly.

If nil (the default), checks the current file directly, which works for
single-file ledgers but will show errors for undefined accounts/commodities
in included files.

Common values: \"ledger.beancount\", \"main.beancount\", \"journal.beancount\""
  :type '(choice (const :tag "Check current file only" nil)
                 (string :tag "Main ledger filename")))

(defvar-local flymake-bean-check-process nil)

;;;###autoload
(defun flymake-bean-check-enable ()
  "Enable checking via flymake."
  (interactive nil beancount-mode)
  (when (buffer-file-name)
    (flymake-mode t)
    (add-hook 'flymake-diagnostic-functions 'flymake-bean-check--run nil t)))

(defun flymake-bean-check--run (report-fn &rest _ignored)
  "Perform checking.

This function should be added to `flymake-diagnostic-functions'
in the enabled buffer. REPORT-FN is a function."
  (unless (executable-find flymake-bean-check-executable)
    (error "The executable %s doesn't exist. See `flymake-bean-check-executable'"
           flymake-bean-check-executable))

  (when (and flymake-bean-check-process
             (process-live-p flymake-bean-check-process))
    (kill-process flymake-bean-check-process))

  ;; Save current file first so bean-check sees latest changes
  (when (buffer-modified-p)
    (save-buffer))

  (let* ((source (current-buffer))
         (source-file (buffer-file-name))
         (buffer (generate-new-buffer "*flymake-bean-check*"))
         ;; Try to find main ledger file if configured
         (project-root (when flymake-bean-check-main-file
                        (locate-dominating-file source-file flymake-bean-check-main-file)))
         ;; Use main file if found, otherwise use current file
         (file-to-check (if project-root
                           (expand-file-name flymake-bean-check-main-file project-root)
                         source-file))
         (default-directory (if project-root project-root default-directory))
         ;; Create cache filename for the file being checked
         (cache-file (let* ((backup-directory-alist (list (cons ".*" temporary-file-directory)))
                           (name (make-backup-file-name-1 file-to-check)))
                      (concat name ".~flymake-bean-check~"))))
    
    (setq flymake-bean-check-process
          (make-process :buffer buffer
                        :name "flymake-bean-check"
                        :noquery t
                        :connection-type 'pipe
                        :command (list flymake-bean-check-executable
                                       file-to-check
                                       "--cache-filename" cache-file)
                        :sentinel
                        (lambda (proc _event)
                          (when (memq (process-status proc) '(exit signal))
                            (unwind-protect
                                (with-current-buffer buffer
                                  (goto-char (point-min))
                                  (let (result)
                                    (while (re-search-forward flymake-bean-check-location-regexp
                                                              nil t)
                                      (let* ((message (match-string 2))
                                             (line-num (string-to-number (match-string 1)))
                                             ;; Extract the filename from the error message
                                             (error-file (save-excursion
                                                          (goto-char (match-beginning 0))
                                                          (when (looking-at (rx (group (+? nonl)) ":"))
                                                            (match-string 1)))))
                                        ;; Only report errors for the current file
                                        (when (and error-file
                                                  (string= (file-truename error-file)
                                                          (file-truename source-file)))
                                          (pcase-let ((`(,begin . ,end)
                                                      (flymake-diag-region source line-num)))
                                            (push (flymake-make-diagnostic source begin end
                                                                          :error message)
                                                  result)))))
                                    (funcall report-fn (nreverse result))))
                              (kill-buffer buffer))))))))

(provide 'flymake-bean-check)
;;; flymake-bean-check.el ends here
