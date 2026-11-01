;;; emacs-everywhere-test.el --- AppleScript helper tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'emacs-everywhere)

(defconst emacs-everywhere-test--scripts
  '("app-name" "window-title" "window-geometry"))

(defmacro emacs-everywhere-test--with-directory (&rest body)
  (declare (indent 0))
  `(progn
     (skip-unless (and (eq system-type 'darwin)
                       (executable-find "osacompile")
                       (executable-find "osadecompile")))
     (let* ((directory (make-temp-file "everywhere test " t))
            (emacs-everywhere--dir (file-name-as-directory directory))
            ;; Existence checks must not depend on the caller's directory.
            (default-directory temporary-file-directory))
       (unwind-protect
           (progn ,@body)
         (delete-directory directory t)))))

(defun emacs-everywhere-test--readable-p (script)
  (zerop (call-process "osadecompile" nil nil nil
                       (expand-file-name script emacs-everywhere--dir))))

(ert-deftest emacs-everywhere-compile-fresh-helpers ()
  (emacs-everywhere-test--with-directory
    (emacs-everywhere--ensure-oscascript-compiled)
    (dolist (script emacs-everywhere-test--scripts)
      (should (emacs-everywhere-test--readable-p script)))))

(ert-deftest emacs-everywhere-repair-existing-corrupt-helpers ()
  (emacs-everywhere-test--with-directory
    (dolist (script emacs-everywhere-test--scripts)
      (write-region "invalid compiled script" nil
                    (expand-file-name script emacs-everywhere--dir)))
    (emacs-everywhere--ensure-oscascript-compiled)
    (dolist (script emacs-everywhere-test--scripts)
      (should (emacs-everywhere-test--readable-p script)))))

(ert-deftest emacs-everywhere-repair-legacy-resource-fork-helpers ()
  (emacs-everywhere-test--with-directory
    (dolist (script emacs-everywhere-test--scripts)
      (should (zerop (call-process
                      "osacompile" nil nil nil
                      "-r" "scpt:128" "-t" "osas"
                      "-o" (expand-file-name script emacs-everywhere--dir)
                      "-e" "return 42"))))
    (emacs-everywhere--ensure-oscascript-compiled)
    (dolist (script emacs-everywhere-test--scripts)
      (should (emacs-everywhere-test--readable-p script)))))

(ert-deftest emacs-everywhere-reuse-valid-and-force-rebuild-helpers ()
  (emacs-everywhere-test--with-directory
    (emacs-everywhere--ensure-oscascript-compiled)
    (let ((old-time (encode-time 0 0 0 1 1 2020)))
      (dolist (script emacs-everywhere-test--scripts)
        (set-file-times (expand-file-name script emacs-everywhere--dir) old-time))
      (emacs-everywhere--ensure-oscascript-compiled)
      (dolist (script emacs-everywhere-test--scripts)
        (should (time-equal-p
                 old-time (file-attribute-modification-time
                           (file-attributes
                            (expand-file-name script emacs-everywhere--dir))))))
      (emacs-everywhere--ensure-oscascript-compiled t)
      (dolist (script emacs-everywhere-test--scripts)
        (should-not (time-equal-p
                     old-time (file-attribute-modification-time
                               (file-attributes
                                (expand-file-name script emacs-everywhere--dir)))))))))

(ert-deftest emacs-everywhere-report-compiler-failure-and-preserve-helper ()
  (emacs-everywhere-test--with-directory
    (emacs-everywhere--ensure-oscascript-compiled)
    (let ((original (symbol-function 'call-process))
          (files (directory-files emacs-everywhere--dir)))
      (cl-letf (((symbol-function 'call-process)
                 (lambda (program &rest args)
                   (if (equal program "osacompile")
                       (progn
                         ;; Simulate a compiler leaving a partial output file.
                         (write-region "partial" nil (cadr (member "-o" args)))
                         (insert "compiler diagnostic")
                         1)
                     (apply original program args)))))
        (let ((failure (should-error
                        (emacs-everywhere--ensure-oscascript-compiled t))))
          (should (string-match-p "app-name" (error-message-string failure)))
          (should (string-match-p "compiler diagnostic"
                                  (error-message-string failure)))))
      (should (equal files (directory-files emacs-everywhere--dir)))
      (dolist (script emacs-everywhere-test--scripts)
        (should (emacs-everywhere-test--readable-p script))))))

(ert-deftest emacs-everywhere-report-native-compiler-error ()
  (emacs-everywhere-test--with-directory
    (emacs-everywhere--ensure-oscascript-compiled)
    (let ((default-directory emacs-everywhere--dir))
      (let ((failure (should-error
                      (emacs-everywhere--compile-osascript
                       "app-name" "tell application"))))
        (should (string-match-p "Failed to compile AppleScript helper app-name"
                                (error-message-string failure))))
      (should (emacs-everywhere-test--readable-p "app-name"))
      (should-not (directory-files emacs-everywhere--dir nil
                                   "\\`\\.emacs-everywhere-")))))

(ert-deftest emacs-everywhere-reject-invalid-compiler-output ()
  (emacs-everywhere-test--with-directory
    (let ((original (symbol-function 'call-process)))
      (cl-letf (((symbol-function 'call-process)
                 (lambda (program &rest args)
                   (if (equal program "osacompile")
                       (progn
                         (write-region "not a compiled script" nil
                                       (cadr (member "-o" args)))
                         0)
                     (apply original program args)))))
        (should-error (emacs-everywhere--ensure-oscascript-compiled))))
    (dolist (script emacs-everywhere-test--scripts)
      (should-not (file-exists-p
                   (expand-file-name script emacs-everywhere--dir))))
    (should-not (directory-files emacs-everywhere--dir nil
                                 "\\`\\.emacs-everywhere-"))))

;;; emacs-everywhere-test.el ends here
