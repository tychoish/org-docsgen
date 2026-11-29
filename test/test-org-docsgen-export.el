;;; test-org-docsgen-export.el --- Manual export tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Exercise reusable guide and Info exports without package-specific code.

;;; Code:

(require 'ert)
(require 'org-docsgen-export)
(require 'info)

(defmacro org-docsgen-export-test--with-manual (&rest body)
  "Run BODY with a temporary manual and output directory."
  (declare (indent 0))
  `(let* ((directory (make-temp-file "org-docsgen-export-" t))
          (source (expand-file-name "manual.org" directory)))
     (unwind-protect
         (progn
           (with-temp-file source
             (insert "#+TITLE: Example Manual\n#+TEXINFO_FILENAME: example.info\n"
                     "#+TEXINFO_DIR_CATEGORY: Emacs\n"
                     "#+TEXINFO_DIR_TITLE: example: (example)\n"
                     "#+TEXINFO_DIR_DESC: Example manual\n"
                     "* Concepts\n:PROPERTIES:\n:CUSTOM_ID: concepts\n:END:\n"
                     "The shared concepts.\n"
                     "* Task\n:PROPERTIES:\n:EXPORT_FILE_NAME: guides/task.org\n:END:\n"
                     "See [[#concepts][concepts]], [[*Concepts][the chapter]], "
                     "and [[file:reference.txt][the reference]].\n"
                     "#+begin_src emacs-lisp :exports results\n"
                     "(error \"Babel must not execute\")\n#+end_src\n"))
           ,@body)
       (delete-directory directory t))))

(ert-deftest org-docsgen-export-guides-rebases-links-and-disables-babel ()
  (org-docsgen-export-test--with-manual
    (let* ((output (expand-file-name "guides/task.org" directory))
           (outputs (org-docsgen-export-guides source)))
      (should (equal outputs (list output)))
      (with-temp-buffer
        (insert-file-contents output)
        (should (search-forward "#+title: Task" nil t))
        (should (search-forward "../manual.org::#concepts" nil t))
        (should (search-forward "../manual.org::*Concepts" nil t))
        (should (search-forward "../reference.txt" nil t))))))

(ert-deftest org-docsgen-export-guides-checks-without-overwriting ()
  (org-docsgen-export-test--with-manual
    (should-error (org-docsgen-export-guides source t) :type 'user-error)
    (let ((outputs (org-docsgen-export-guides source)))
      (should (equal outputs (org-docsgen-export-guides source t)))
      (with-temp-file (car outputs) (insert "stale"))
      (should-error (org-docsgen-export-guides source t) :type 'user-error)
      (with-temp-buffer
        (insert-file-contents (car outputs))
        (should (equal (buffer-string) "stale"))))))

(ert-deftest org-docsgen-export-guides-rejects-output-collisions ()
  (org-docsgen-export-test--with-manual
    (write-region "\n* Duplicate\n:PROPERTIES:\n:EXPORT_FILE_NAME: guides/task.org\n:END:\n"
                  nil source t 'silent)
    (should-error (org-docsgen-export-guides source) :type 'user-error)
    (should-not (file-exists-p (expand-file-name "guides/task.org" directory)))))

(ert-deftest org-docsgen-export-guides-rejects-source-overwrite ()
  (org-docsgen-export-test--with-manual
    (write-region "\n* Duplicate\n:PROPERTIES:\n:EXPORT_FILE_NAME: manual.org\n:END:\n"
                  nil source t 'silent)
    (should-error (org-docsgen-export-guides source) :type 'user-error)))

(ert-deftest org-docsgen-export-info-builds-a-navigable-manual ()
  (skip-unless (and (executable-find "makeinfo") (executable-find "install-info")))
  (org-docsgen-export-test--with-manual
    (let* ((output (expand-file-name "dist/" directory))
           (info (org-docsgen-export-info source output)))
      (should (equal info (expand-file-name "example.info" output)))
      (should (file-exists-p (expand-file-name "example.texi" output)))
      (with-temp-buffer
        (insert-file-contents (expand-file-name "dir" output))
        (should (search-forward "* example: (example)" nil t)))
      (with-temp-buffer
        (Info-mode)
        (Info-find-node info "Task")
        (should (equal Info-current-node "Task"))))))

(ert-deftest org-docsgen-export-guides-rejects-symlink-source-overwrite ()
  (org-docsgen-export-test--with-manual
    (make-symbolic-link source (expand-file-name "alias.org" directory))
    (write-region "\n* Alias\n:PROPERTIES:\n:EXPORT_FILE_NAME: alias.org\n:END:\n"
                  nil source t 'silent)
    (should-error (org-docsgen-export-guides source) :type 'user-error)))

(ert-deftest org-docsgen-export-info-resolves-includes-from-source ()
  (skip-unless (and (executable-find "makeinfo") (executable-find "install-info")))
  (org-docsgen-export-test--with-manual
    (with-temp-file (expand-file-name "part.org" directory)
      (insert "** Included Details\nIncluded from beside the manual.\n"))
    (write-region "\n#+INCLUDE: \"part.org\"\n" nil source t 'silent)
    (with-temp-buffer
      (insert-file-contents
       (org-docsgen-export-info source (expand-file-name "dist/" directory)))
      (should (search-forward "Included from beside the manual." nil t)))))

(ert-deftest org-docsgen-export-info-requires-texinfo-tools ()
  (org-docsgen-export-test--with-manual
    (let ((exec-path nil))
      (should-error (org-docsgen-export-info source directory) :type 'user-error))))

(provide 'test-org-docsgen-export)
;;; test-org-docsgen-export.el ends here
