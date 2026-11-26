;;; oniwaban-gt.el --- Run interactive commands by voice through earwig  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel M. German

;; Author: Daniel M. German <dmg@turingmachine.org>
;; Maintainer: Daniel M. German <dmg@turingmachine.org>
;; Assisted-by: Claude:claude-opus-5-5
;; Keywords: convenience, multimedia
;; URL: https://github.com/dmgerman/oniwaban-gt
;; Version: 0.1
;; Package-Requires: ((emacs "30.1"))

;; SPDX-License-Identifier: GPL-3.0-or-later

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
;;
;; oniwaban-gt runs interactive Emacs commands by voice, through earwig
;; (https://github.com/thndrbrrr/earwig).  Saying "okay run NAME" runs
;; a command from a whitelist, by its name or one of its aliases.
;; Commands ask for confirmation before they run, by voice or with a
;; key, unless the whitelist marks them as safe to run directly.
;;
;; earwig is required but is not listed in Package-Requires, because it
;; is not in a package archive yet.
;;
;; The design is in ai/design.org.

;;; Code:

(require 'earwig)

(defgroup oniwaban-gt nil
  "Run interactive commands by voice through earwig."
  :group 'convenience
  :prefix "oniwaban-gt-")

;;;###autoload
(define-minor-mode oniwaban-gt-mode
  "Run whitelisted interactive commands by voice through earwig."
  :global t
  :group 'oniwaban-gt)

(provide 'oniwaban-gt)
;;; oniwaban-gt.el ends here
