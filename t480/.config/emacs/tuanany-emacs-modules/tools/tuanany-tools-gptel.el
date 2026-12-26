;;;; tuanany-tools-gptel.el --- Evil Mode -*- lexical-binding: t -*-

;; Copyright (C) 2021-2026 Agung Tuanany

;; Author: Agung Tuanany <agung.tuanany@gmail.com>
;; URL: http://github.com/agungTuanany/dotfile
;; Created: 2025

;; Package-Requires: (emacs "^25.1")
;; Version: 0.1.0
;; Keywords: emacs, vim

;;;; License:
;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify it under
;; the terms of the GNU General Public License as published by the Free Software
;; Foundation, either version 3 or the License, or any later version.

;; This program is distributed in the hope it will be useful, but WITHOUT ANY
;; WARRANTY; without even the implied warranty of MERCHANTABILITY or FITINES FOR
;; A PARTICULAR PURPOSE. See the GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License along with
;; this program.  If not, see <https://www.gnu.org/licenses/>.

;;;; Commentary:
;; Extensible vi layer

;; https://stackoverflow.com/a/10091330/217812
;;
;; In summary,
;; [-] :custom is used for setting variables and faces associated with
;; the package, before package loaded; while
;; [-] :config is used for executing Emacs Lisp code to configure or
;; initialize the package after it is loaded.
;; You can use both keywords together in a use-package declaration to
;; fully customize and configure a package to suit your needs.

;;;; Code:
(use-package gptel
  :ensure t
  :config
  (setq gptel-backend
        (gptel-make-openai "local-rag"
                           :host "127.0.0.1:8765"
                           :endpoint "/v1/chat/completions"
                           :protocol "http"
                           :stream nil
                           :key "local"
                           :models '(Qwen_Qwen3-4B-Q4_K_M)))
  (setq gptel-model 'Qwen_Qwen3-4B-Q4_K_M)
  (setq gptel-system-prompt "")

  (defun my-gptel-log-both (beg end)
    "Log user question and model response with timestamp to chat.log."
    (let* ((timestamp (format-time-string "%Y-%m-%d %H:%M:%S"))
           (response  (buffer-substring-no-properties beg end))
           ;; find the last "User:" line before the response
           (user-start (save-excursion
                         (goto-char beg)
                         (when (re-search-backward "^User: " nil t)
                           (line-beginning-position))))
           (question  (if user-start
                          (buffer-substring-no-properties
                           user-start
                           (save-excursion
                             (goto-char user-start)
                             (line-end-position)))
                        ""))
           (entry (format "\n\nTimestamp: %s\n%s\nAssistant: %s\n"
                          timestamp question response)))
      (with-temp-buffer
        (insert entry)
        (append-to-file (point-min) (point-max)
                        "/home/daunjrk/AI/documents/chat.log"))))

  (add-hook 'gptel-post-response-functions #'my-gptel-log-both)
)


(provide 'tuanany-tools-gptel)
;;; tuanany-tools-gptel.el ends here
