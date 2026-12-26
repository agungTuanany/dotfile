;;; tuanany-tools.el --- Tools modules -*- lexical-binding: t; -*-

;; Copyright (C) 2021-2026 Agung Tuanany

;; Author: Agung Tuanany <agung.tuanany@gmail.com>
;; URL: http://github.com/agungTuanany/dotfile
;; Created: 2025

;; Package-Requires: (emacs "^25.1")
;; Version: 0.1.0
;; Keywords: interface, tools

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
;; interface for tools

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
(require 'tuanany-tools-magit)
(require 'tuanany-tools-org-mode)
(require 'tuanany-tools-proced)
(require 'tuanany-tools-projectile)
(require 'tuanany-tools-shell)
(require 'tuanany-tools-skewer)
(require 'tuanany-tools-tree-sitter)
(require 'tuanany-tools-gptel)
;; (require 'tuanany-tools-browse-url)
;; (require 'tuanany-tools-evil)
;; (require 'tuanany-tools-eww)
;; (require 'tuanany-tools-impatient-mode)
;; (require 'tuanany-tools-prog-mode)

(provide 'tuanany-tools)

;;; tuanany-tools.el ends here
