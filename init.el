;;; init.el --- Pure Emacs initialization. -*- lexical-binding: t -*-

;; Copyright (C) 2024 echjansen

;; This file is part of = P U R E - E M A C S =
;;
;; pure-emacs is free software; you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3 of the License, or (at
;; your option) any later version.
;;
;; pure-emacs is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with pure-emacs.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Early decisions
;; - Fast startup time - achieved with byte compiling and use-package.
;; - Emacs build in features - unless inferior or non existing.
;; - Package.el package manager - has all features required (including vc)

;;; Code:

;; Add the `modules' directory to the load path
(add-to-list 'load-path
             (concat (file-name-as-directory user-emacs-directory) "modules"))

;;;; Compiler settings
;; `use-package' is only needed while byte compiling: the macro is expanded
;; into plain elisp and that expansion is what gets loaded at startup.
;; `byte-compile-current-file' is bound while this file is compiled and is
;; nil when it is loaded (either from .elc or from source), so loading this
;; file never pulls in use-package.
(eval-when-compile
  (when (bound-and-true-p byte-compile-current-file)
    (require 'use-package)
    (if init-file-debug
        (progn
          (message "--debug-init active")
          (setq use-package-compute-statistics t)
          (setq use-package-verbose t)
          (setq use-package-minimum-reported-time 0.001))
      (setq use-package-compute-statistics nil))
    (setq use-package-always-ensure t)
    (setq use-package-always-defer t)
    (setq use-package-expand-minimally t)))

;;;; Package Manager
;;;;; = package.el - package installation
;; package.el and use-package are only needed while byte compiling: they let
;; use-package find the installed packages while expanding the `:ensure'
;; forms.  In interactive mode neither is loaded, because the macro
;; expansion from use-package is already baked into the byte-compiled files.
;; Loading package.el at startup would activate all installed packages and
;; their `*-autoloads.el' files (60+ files, >150ms), which is exactly what
;; this configuration tries to avoid.

;; The package directory.  Defined here because it is needed before
;; `pure-common' is loaded (`package-user-dir' lives in package.el, which is
;; deliberately not loaded at startup).  `eval-and-compile' so that it is
;; also available while this file is being byte compiled.
(eval-and-compile
  (defconst pure-dir-elpa (expand-file-name "elpa" user-emacs-directory)
    "Directory holding the installed packages (same as `package-user-dir')."))

(eval-when-compile
  ;; `byte-compile-current-file' is only bound while this file is compiled,
  ;; so all of this runs during `make' and never during startup.
  (when (bound-and-true-p byte-compile-current-file)
    (require 'package)

    ;; Sources for packages (recipes in this case)
    (setq package-archives
          '(("melpa"        . "https://melpa.org/packages/")
            ("melpa-stable" . "https://stable.melpa.org/packages/")
            ("gnu"          . "https://elpa.gnu.org/packages/")
            ("nongnu"       . "https://elpa.nongnu.org/nongnu/")))

    ;; Order of archive priority. The higher the number the higher the priority
    (setq package-archive-priorities
          '(("melpa"         . 4)
            ("gnu"           . 3)
            ("nongnu"        . 2)
            ("melpa-stable"  . 1)))

    ;; use-package configuration during compilation
    (require 'use-package)                    ; When compiling:
    (setq use-package-always-ensure t)        ; Install packages
    (setq use-package-always-defer t)         ; Lazy load when possible
    (setq use-package-compute-statistics nil) ; No statistics in byte-code
    (setq use-package-expand-minimally t)     ; Minimised byte-code

    ;; package configuration during compilation
    (setq package-install-upgrade-built-in nil)

    ;; Activate the packages so that `:ensure' can see them.
    (package-initialize)))

;;;; First run bootstrap
;; A fresh checkout (or `make install', which removes `elpa') has nothing
;; installed.  That is the *only* moment this configuration is allowed to
;; contact the package archives: install everything once, here, instead of
;; letting every `use-package' form check for it on every startup.  Once the
;; packages exist the branch below is skipped and a startup - compiled or
;; from source - never touches the network again.
(defun pure--elpa-empty-p ()
  "Non-nil when `pure-dir-elpa' holds no installed package."
  (or (not (file-directory-p pure-dir-elpa))
      (not (seq-find (lambda (f)
                       ;; `.' and `..' are directories too, and so are the
                       ;; bookkeeping entries - only a real package counts.
                       (and (not (member f '("." ".." "archives" "gnupg")))
                            (file-directory-p (expand-file-name f pure-dir-elpa))))
                     (directory-files pure-dir-elpa)))))

(defun pure--config-sources ()
  "Return the configuration files that declare `use-package' forms."
  (let ((dir (file-name-as-directory user-emacs-directory)))
    (append (list (expand-file-name "init.el" dir))
            (let ((mods (expand-file-name "modules" dir)))
              (when (file-directory-p mods)
                (directory-files mods t "\\.el\\'"))))))

(defun pure--package-specs ()
  "Scan the configuration for `use-package' declarations.
Return a list of (NAME . KIND), where KIND is `vc' for forms using `:vc'
and nil otherwise.  Forms that are `:disabled' or say `:ensure nil' are
left out: those are never installed."
  (let (specs)
    (dolist (file (pure--config-sources) specs)
      (when (file-readable-p file)
        (with-temp-buffer
          (insert-file-contents file)
          (goto-char (point-min))
          (while (re-search-forward "^(use-package \\([[:alnum:]-]+\\)" nil t)
            (let* ((name (match-string 1))
                   (start (match-beginning 0))
                   ;; A top level form ends where the next one starts, i.e.
                   ;; at the next line whose first character is an opening
                   ;; parenthesis at column zero.
                   (end (save-excursion
                          (goto-char (line-beginning-position 2))
                          (if (re-search-forward "^(" nil t)
                              (match-beginning 0)
                            (point-max))))
                   (block (buffer-substring start end)))
              (unless (or (string-match-p ":disabled" block)
                          (string-match-p ":ensure nil" block))
                (push (cons (intern name)
                            (and (string-match-p ":[ \\t]*vc[ \\t\\n]" block) 'vc))
                      specs)))))))))

(defun pure--bootstrap-packages ()
  "Install every package the configuration declares but does not have yet.
Only called when `pure-dir-elpa' is empty, so this is the single place
where the configuration is allowed to talk to the package archives."
  (require 'package)
  (setq package-archives
        '(("melpa"        . "https://melpa.org/packages/")
          ("melpa-stable" . "https://stable.melpa.org/packages/")
          ("gnu"          . "https://elpa.gnu.org/packages/")
          ("nongnu"       . "https://elpa.gnu.org/nongnu/")))
  (setq package-archive-priorities
        '(("melpa"         . 4)
          ("gnu"           . 3)
          ("nongnu"        . 2)
          ("melpa-stable"  . 1)))
  ;; Activating the packages also puts them on `load-path', which matters
  ;; when init.el was byte compiled while `elpa' was still empty: the list
  ;; baked into the .elc is empty then.
  (package-initialize)
  ;; Fetch the archive indexes once, up front.  Without this every
  ;; `package-install' below would test `package-archive-contents' itself
  ;; and could trigger a refresh of its own.
  (message "Pure-Emacs: empty package directory - refreshing archives (first run only)...")
  (package-refresh-contents)
  (let ((installed 0)
        (skipped 0))
    (dolist (spec (pure--package-specs))
      (let ((name (car spec)))
        (cond
         ((or (package-installed-p name)
              (package-built-in-p name))
          nil)
         ((eq (cdr spec) 'vc)
          (when (and (ignore-errors (require 'package-vc) t)
                     (ignore-errors (package-vc-install name) t))
            (setq installed (1+ installed))))
         ((assq name package-archive-contents)
          (when (ignore-errors (package-install name) t)
            (setq installed (1+ installed))))
         (t
          (setq skipped (1+ skipped))))))
    (message "Pure-Emacs: installed %d package(s), skipped %d (built-in or no archive)"
             installed skipped)))

;; Runs at startup for both a .elc and a source init.el - byte compiling
;; skips it, so `make' never touches the network.
(when (and (not (bound-and-true-p byte-compile-current-file))
           (pure--elpa-empty-p))
  (pure--bootstrap-packages))

;; Traverse the installed packages and add their paths to load-path.
;; The list is computed while compiling and embedded in the .elc as a
;; literal, so a compiled init.el adds the paths without any file IO.
;; When init.el is loaded from source (`load-prefer-newer' picks the .el
;; after an edit) we scan the package directory instead of calling
;; `package-initialize', which keeps the fallback path cheap as well.
;; Note: `add-to-list' prepends, hence the reversed collection order.
(dolist (dir (eval-when-compile
              (if (bound-and-true-p byte-compile-current-file)
                  ;; Compiling: keep the activation order of package.el.
                  (let ((prefix (file-truename pure-dir-elpa))
                        dirs)
                    (dolist (path load-path dirs)
                      (when (string-prefix-p prefix path)
                        (push path dirs))))
                ;; Loading from source: plain directory scan, no package.el.
                (let (dirs)
                  (when (file-directory-p pure-dir-elpa)
                    (dolist (path (directory-files pure-dir-elpa t "\\`[^.]"))
                      (when (file-directory-p path)
                        (push path dirs))))
                  dirs))))
  (add-to-list 'load-path dir))

;; Info of packages is managed via autoloads. Since autoloads are not in use
;; this code parses the package folder and adds folders with info to the list
(with-eval-after-load "info"
  (info-initialize)
  (dolist (dir (directory-files pure-dir-elpa))
    (let ((fdir (concat (file-name-as-directory pure-dir-elpa) dir)))
      (unless (or (member dir '("." ".." "archives" "gnupg"))
                  (not (file-directory-p fdir))
                  (not (file-exists-p (concat
                                       (file-name-as-directory fdir) "dir"))))
        (add-to-list 'Info-directory-list fdir)))))

;;;;; = byte-compile - configuration byte-compilation

;; Suppress byte-compilation warnings
(setq byte-compile-warnings nil)
(setq byte-compile-verbose nil)

;;;;; = use-package - package configuration
;; Built in since Emacs version 29 and provides 'easy' package configuration
;; To get statistics on package loading start emacs with emacs --debug-init
;; This will compute the statistics which can be called with
;; use-package-report.
;; Note: only reports on files not byte compiled.
(when init-file-debug
  (require 'use-package)
  (setq use-package-compute-statistics t))

;;;; Pure Emacs Modules
;;;;; Load the pure emacs common configuration.
(require 'pure-common nil t)

;;;;; Load the pure emacs built-in features
(require 'pure-emacs nil t)

;;;;; Load the pure future features
(require 'pure-future nil t)

;;;;; Load the pure coding features
(require 'pure-coding nil t)

;;;;; Load the pure writing features
(require 'pure-writing nil t)

;;;;; Load the pure me features
(require 'pure-me nil t)

(provide 'init)
;;; init.el ends here
