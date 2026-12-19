;;; smoke.el --- Batch smoke test for this configuration -*- lexical-binding: t -*-

;;; Commentary:

;; Run with `make check'.  Exits non-zero if any check fails.

;;; Code:

(defvar dn-smoke-failures 0
  "Number of failed checks.")

(defvar dn-smoke-dir (make-temp-file "dn-smoke-" t)
  "Scratch directory for the files the checks visit, deleted afterwards.")

(defun dn-smoke-check (label expected actual)
  "Report a failure for LABEL unless EXPECTED equals ACTUAL."
  (unless (equal expected actual)
    (setq dn-smoke-failures (1+ dn-smoke-failures))
    (message "FAIL %s: expected %S, got %S" label expected actual)))

(defun dn-smoke-visit (name)
  "Visit a new file NAME in `dn-smoke-dir' and return its buffer."
  (find-file-noselect (expand-file-name name dn-smoke-dir)))

(defvar dn-smoke-lsp-starts 0
  "Number of `lsp-deferred' calls since a check last reset it.")

;; Keep language servers from starting in batch.
(advice-add 'lsp-deferred :override
            (lambda () (setq dn-smoke-lsp-starts (1+ dn-smoke-lsp-starts))))

(dolist (feature '(lsp-mode lsp-ltex-plus copilot yasnippet devdocs dn-timesheet
                   embark vertico-grid org python consult markdown-mode
                   pacfiles-mode ros tramp))
  (dn-smoke-check (format "%s deferred at startup" feature) nil
                  (featurep feature)))
(dolist (fn '(embark-eldoc-first-target vertico-grid-mode hydra-ros-main/body))
  (dn-smoke-check (format "%s autoloaded" fn) t (fboundp fn)))
(dn-smoke-check "which-key is the one Emacs ships" t
                (file-in-directory-p (locate-library "which-key") lisp-directory))
(dn-smoke-check "config-require leaks filename" nil (boundp 'filename))
(dn-smoke-check "dashboard worktrees item registered" 'dn-dashboard-insert-worktrees
                (alist-get 'worktrees dashboard-item-generators))
(dn-smoke-check "worktree porcelain parsing" '("/repo" "/repo-feature")
                (dn-dashboard-worktrees--parse
                 (concat "worktree /repo\nHEAD abc\nbranch refs/heads/main\n\n"
                         "worktree /repo-detached\nHEAD def\ndetached\n\n"
                         "worktree /repo-feature\nHEAD 123\nbranch refs/heads/feature\n")))
(dn-smoke-check "ispell-extra-args overridden" nil
                (equal (default-value 'ispell-extra-args) '("--reverse")))
(dn-smoke-check "ispell args without a spell checker" nil
                (condition-case err
                    (let ((ispell-program-name nil))
                      (dn-flyspell-detect-ispell-args t))
                  (error err)))
(dn-smoke-check "indent-tabs-mode" nil (default-value 'indent-tabs-mode))
(dolist (module dn-modules)
  (dn-smoke-check (format "module %s loaded" module) t (featurep module)))
(dolist (lang dn-disabled-languages)
  (dn-smoke-check (format "disabled language %s loaded" lang) nil
                  (featurep (intern (format "init-prog-%s" lang)))))

(let ((dir (expand-file-name "loader" dn-smoke-dir)))
  (make-directory dir)
  (with-temp-file (expand-file-name "foo.el" dir)
    (insert "(provide 'bar)\n"))
  (dn-smoke-check "dn-load-directory rejects a mismatched provide" t
                  (condition-case nil
                      (progn (dn-load-directory dir "dn-smoke-") nil)
                    (error t))))

(require 'magit)
(dn-smoke-check "magit split-height-threshold" 200
                (with-temp-buffer (magit-mode) split-height-threshold))

(dn-smoke-check "dn-conv-commit-type-prompt affixation" t
                (cl-letf (((symbol-function 'completing-read)
                           (lambda (_prompt collection &rest _)
                             (funcall (plist-get completion-extra-properties
                                                 :affixation-function)
                                      (list (caar collection))))))
                  (condition-case err
                      (let ((triples (dn-conv-commit-type-prompt)))
                        (and (consp triples)
                             (seq-every-p (lambda (x) (= (length x) 3)) triples)))
                    (error err))))

(with-current-buffer (dn-smoke-visit "PKGBUILD")
  (dn-smoke-check "PKGBUILD local srcinfo hook" t
                  (and (memq 'pkgbuild-update-srcinfo before-save-hook) t))
  (dn-smoke-check "global pkgbuild save hook" nil
                  (seq-some (lambda (f)
                              (and (symbolp f)
                                   (string-prefix-p "pkgbuild" (symbol-name f))))
                            (default-value 'before-save-hook))))

(dolist (spec '(("t.py" python-ts-mode ("Python 3" "NumPy" "SciPy")
                 "C-x tk" dn-python-pytest-close-buffer)
                ("t.cpp" c++-ts-mode ("C++" "C") "C-c c" recompile)
                ("CMakeLists.txt" cmake-ts-mode ("CMake")
                 "C-c C-f" cmake-format-buffer)))
  (pcase-let ((`(,file ,mode ,docsets ,key ,command) spec))
    (with-current-buffer (dn-smoke-visit file)
      (dn-smoke-check (concat file " major-mode") mode major-mode)
      (dn-smoke-check (concat file " dash-docs-docsets") docsets
                      (bound-and-true-p dash-docs-docsets))
      (dn-smoke-check (concat file " " key) command (key-binding (kbd key))))))

(with-current-buffer (dn-smoke-visit "t.cpp")
  (dn-smoke-check "t.cpp C-c C-f" 'clang-format-buffer
                  (key-binding (kbd "C-c C-f"))))

(with-current-buffer (dn-smoke-visit "t.py")
  (dn-smoke-check "t.py C-c C-y" 'yapfify-region-or-buffer
                  (key-binding (kbd "C-c C-y")))
  (dn-smoke-check "t.py C-c i"
                  'python-insert-docstring-with-google-style-at-point
                  (key-binding (kbd "C-c i"))))

;; The prefixed name goes first: loading the mode registers its own pattern.
(dolist (spec '(("prod.docker-compose.yml" . docker-compose-mode)
                ("Makefile" . makefile-gmake-mode) ("t.ris" . ris-mode)
                ("compose.yaml" . docker-compose-mode)
                ("docker-compose.dev.yml" . docker-compose-mode)))
  (with-current-buffer (dn-smoke-visit (car spec))
    (dn-smoke-check (concat (car spec) " major-mode") (cdr spec) major-mode)))

(require 'yasnippet)
(with-current-buffer (dn-smoke-visit "CMakeLists.txt")
  (dn-smoke-check "own cmake snippets loaded" t
                  (and (member "damien-mit"
                               (mapcar #'yas--template-name
                                       (yas--all-templates (yas--get-snippet-tables))))
                       t)))

(with-current-buffer (dn-smoke-visit "t.tex")
  (dn-smoke-check "t.tex major-mode" 'LaTeX-mode major-mode)
  (dn-smoke-check "t.tex orgtbl-mode" t (bound-and-true-p orgtbl-mode))
  (dn-smoke-check "t.tex latexmk command" t
                  (and (assoc "latexmk" TeX-command-list) t))
  (dn-smoke-check "TeX-run-Biber is AUCTeX's compiled definition" t
                  (compiled-function-p (symbol-function 'TeX-run-Biber))))

;; Timesheet: the keys are bound without loading the library, and a
;; check-in followed by a check-out records one CLOCK line for the day.
(dn-smoke-check "C-c w i" 'dn-timesheet-check-in (key-binding (kbd "C-c w i")))
(dn-smoke-check "C-c w o" 'dn-timesheet-check-out (key-binding (kbd "C-c w o")))
(require 'dn-timesheet)
(let* ((dn-timesheet-file (expand-file-name "timesheet.org" dn-smoke-dir))
       (today (decode-time))
       (at (lambda (hour)
             (encode-time (list 0 0 hour (nth 3 today) (nth 4 today) (nth 5 today))))))
  (dn-timesheet-check-in (funcall at 9))
  (dn-smoke-check "timesheet check-in clocks in the timesheet" t
                  (and (org-clocking-p)
                       (equal (buffer-file-name (marker-buffer org-clock-marker))
                              dn-timesheet-file)))
  (dn-timesheet-check-in (funcall at 10))
  (dn-smoke-check "timesheet second check-in keeps the first" 9
                  (decoded-time-hour (decode-time org-clock-start-time)))
  (dn-timesheet-check-out (funcall at 18))
  (dn-smoke-check "timesheet check-out stops the clock" nil (org-clocking-p))
  (with-current-buffer (dn-timesheet-buffer)
    (dn-smoke-check "timesheet day heading" t
                    (and (dn-timesheet--find-heading
                          (format-time-string dn-timesheet-day-heading-format) 2)
                         t))
    (dn-smoke-check "timesheet clock line" t
                    (and (string-match-p "^CLOCK: \\[.*\\]--\\[.*\\] =>  9:00$"
                                         (buffer-string))
                         t))
    (dn-smoke-check "timesheet clock tables" (length dn-timesheet-clock-tables)
                    (how-many "^#\\+BEGIN: clocktable" (point-min) (point-max)))
    (dn-smoke-check "timesheet saved" nil (buffer-modified-p))
    ;; A clock left open by a past session, with nothing clocking now.
    (dn-timesheet--find-day (funcall at 9))
    (forward-line)
    (insert "CLOCK: " (format-time-string (org-time-stamp-format t t) (funcall at 19)) "\n")
    (dn-timesheet-check-out (funcall at 20))
    (dn-smoke-check "timesheet check-out closes a stale clock" t
                    (and (string-match-p "^CLOCK: \\[.*\\]--\\[.*\\] =>  1:00$"
                                         (buffer-string))
                         t))
    (kill-buffer)))

;; lsp-mode picks plists or hash tables when byte-compiled; the build
;; must agree with the LSP_USE_PLISTS that early-init.el sets.
(when (memq 'init-lsp dn-modules)
  (require 'lsp-mode)
  (dn-smoke-check "lsp-mode compiled for plists" "x"
                  (condition-case err
                      (lsp:hover-contents (lsp--read-json "{\"contents\":\"x\"}"))
                    (error err)))
  (dolist (file '("once.go" "once.nix" "once.py"))
    (setq dn-smoke-lsp-starts 0)
    (dn-smoke-visit file)
    (dn-smoke-check (concat file " lsp-deferred calls") 1 dn-smoke-lsp-starts)))

(when (eq dn-package-manager 'nix)
  (dn-smoke-check "system-packages-install refused in nix mode" t
                  (and (advice-member-p #'dn--system-packages-refuse
                                        'system-packages-install)
                       t)))

(when config-local-dir
  (dn-smoke-check "init-pre.el read from config-local-dir" t
                  (bound-and-true-p dn-smoke-local-init-pre))
  (dn-smoke-check "custom-file in config-local-dir" t
                  (file-in-directory-p custom-file config-local-dir)))

(dn-smoke-check "use-package warnings" nil
                (when-let* ((buf (get-buffer "*Warnings*")))
                  (with-current-buffer buf
                    (save-excursion
                      (goto-char (point-min))
                      (when (re-search-forward "(use-package)" nil t)
                        (buffer-substring (pos-bol) (pos-eol)))))))

(delete-directory dn-smoke-dir t)
(message "smoke: %d failure(s)" dn-smoke-failures)
(kill-emacs (if (zerop dn-smoke-failures) 0 1))

;;; smoke.el ends here
