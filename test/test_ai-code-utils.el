;;; test_ai-code-utils.el --- Tests for ai-code-utils -*- lexical-binding: t; -*-

;; Author: Kang Tu <tninja@gmail.com>
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Tests for ai-code-utils.el shared utility functions.

;;; Code:

(require 'ert)
(require 'cl-lib)

(unless (featurep 'magit)
  (defun magit-toplevel (&optional _dir) nil)
  (defun magit-get-current-branch () nil))

(require 'ai-code-utils)

;;; --- Path utilities ---

(ert-deftest test-ai-code-utils-git-root-returns-nil-outside-repo ()
  "git-root should return nil when not in a git repository."
  (cl-letf (((symbol-function 'magit-toplevel)
             (lambda (&optional _dir) nil)))
    (should-not (ai-code--git-root))))

(ert-deftest test-ai-code-utils-git-root-returns-truename ()
  "git-root should apply file-truename to magit-toplevel result."
  (cl-letf (((symbol-function 'magit-toplevel)
             (lambda (&optional _dir) "/tmp/repo/")))
    (should (stringp (ai-code--git-root)))))

(ert-deftest test-ai-code-utils-git-root-handles-errors ()
  "git-root should return nil when magit-toplevel errors."
  (cl-letf (((symbol-function 'magit-toplevel)
             (lambda (&optional _dir) (error "Not a git repo"))))
    (should-not (ai-code--git-root))))

(ert-deftest test-ai-code-utils-project-root-prefers-projectile ()
  "project-root should prefer Projectile when available."
  (cl-letf (((symbol-function 'projectile-project-root)
             (lambda () "/projectile/root/"))
            ((symbol-function 'magit-toplevel)
             (lambda (&optional _dir) "/git/root/")))
    (should (equal (ai-code--project-root) "/projectile/root/"))))

(ert-deftest test-ai-code-utils-project-root-falls-back-to-git ()
  "project-root should fall back to git root when Projectile unavailable."
  (cl-letf (((symbol-function 'projectile-project-root)
             (lambda () (error "No project")))
            ((symbol-function 'magit-toplevel)
             (lambda (&optional _dir) "/git/root/")))
    (should (equal (ai-code--project-root)
                   (file-truename "/git/root/")))))

(ert-deftest test-ai-code-utils-session-project-root-cascade ()
  "session-project-root should cascade: override, Git, project, then default."
  (let ((default-directory "/tmp/fallback/"))
    (cl-letf (((symbol-function 'project-current)
               (lambda (&optional _maybe-prompt _dir) nil))
              ((symbol-function 'magit-toplevel)
               (lambda (&optional _dir) nil)))
      (should (equal (ai-code--session-project-root) "/tmp/fallback/")))))

;;; --- Project root detection ---

(defmacro ai-code-test--with-known-roots (roots &rest body)
  "Run BODY with project.el's registered project list stubbed to ROOTS."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'project-known-project-roots)
              (lambda () ,roots)))
     ,@body))

(defmacro ai-code-test--with-roots (git project &rest body)
  "Run BODY with `magit-toplevel' stubbed to GIT and project.el to PROJECT.
Either may be nil to simulate the corresponding backend finding nothing.
No project is registered; `ai-code-test--with-known-roots' adds those."
  (declare (indent 2))
  `(ai-code-test--with-known-roots nil
     (let ((default-directory "/tmp/fallback/"))
       (cl-letf (((symbol-function 'magit-toplevel)
                  (lambda (&optional _dir) ,git))
                 ((symbol-function 'file-directory-p) (lambda (_dir) t))
                 ((symbol-function 'file-truename) #'identity)
                 ((symbol-function 'project-current)
                  (lambda (&optional _maybe-prompt _dir)
                    (when ,project (list 'vc 'Git ,project))))
                 ((symbol-function 'project-root) (lambda (project) (nth 2 project))))
         ,@body))))

(ert-deftest test-ai-code-utils-detected-root-prefers-nested-project ()
  "A project.el root inside the Git root wins under `innermost'."
  (let ((ai-code-project-root-detection 'innermost))
    (ai-code-test--with-roots "/repo/" "/repo/apps/web/"
      (should (equal (ai-code--detected-project-root) "/repo/apps/web/")))))

(ert-deftest test-ai-code-utils-detected-root-keeps-git-root-when-equal ()
  "Matching roots leave the Git root untouched."
  (let ((ai-code-project-root-detection 'innermost))
    (ai-code-test--with-roots "/repo/" "/repo/"
      (should (equal (ai-code--detected-project-root) "/repo/")))))

(ert-deftest test-ai-code-utils-detected-root-ignores-unrelated-project ()
  "A project.el root outside the Git root never displaces it."
  (let ((ai-code-project-root-detection 'innermost))
    (ai-code-test--with-roots "/repo/" "/elsewhere/"
      (should (equal (ai-code--detected-project-root) "/repo/")))
    (ai-code-test--with-roots "/repo/apps/web/" "/repo/"
      (should (equal (ai-code--detected-project-root) "/repo/apps/web/")))))

(ert-deftest test-ai-code-utils-detected-root-honors-git-setting ()
  "`git' detection keeps the Git root even when project.el is deeper."
  (let ((ai-code-project-root-detection 'git))
    (ai-code-test--with-roots "/repo/" "/repo/apps/web/"
      (should (equal (ai-code--detected-project-root) "/repo/")))))

(ert-deftest test-ai-code-utils-detected-root-honors-project-setting ()
  "`project' detection takes project.el even when it is shallower."
  (let ((ai-code-project-root-detection 'project))
    (ai-code-test--with-roots "/repo/apps/web/" "/repo/"
      (should (equal (ai-code--detected-project-root) "/repo/")))))

(ert-deftest test-ai-code-utils-detected-root-falls-back-to-single-backend ()
  "Each backend answers alone when the other finds nothing."
  (let ((ai-code-project-root-detection 'innermost))
    (ai-code-test--with-roots "/repo/" nil
      (should (equal (ai-code--detected-project-root) "/repo/")))
    (ai-code-test--with-roots nil "/proj/"
      (should (equal (ai-code--detected-project-root) "/proj/")))))

(ert-deftest test-ai-code-utils-detected-root-nil-outside-any-project ()
  "Neither backend finding a root must stay distinguishable from a hit."
  (let ((ai-code-project-root-detection 'innermost))
    (ai-code-test--with-roots nil nil
      (should-not (ai-code--detected-project-root))
      ;; The session accessor still has to name a directory.
      (should (equal (ai-code--session-project-root) "/tmp/fallback/")))))

(ert-deftest test-ai-code-utils-detected-root-override-wins ()
  "The buffer-local override outranks both backends."
  (let ((ai-code-project-root-detection 'innermost))
    (ai-code-test--with-roots "/repo/" "/repo/apps/web/"
      (let ((ai-code--session-project-root-override "/somewhere/else/"))
        (should (equal (ai-code--detected-project-root) "/somewhere/else/"))))))

(ert-deftest test-ai-code-utils-detected-root-uses-registered-project ()
  "A registered project deeper than the Git root anchors the session.
This is the shape of a repository holding one directory per host: Git and
`project-current' both answer with the repository, and only
`project--list' knows the subdirectory is a project of its own."
  (let ((ai-code-project-root-detection 'innermost)
        (default-directory "/home/u/system/martin@dev.local/"))
    (ai-code-test--with-known-roots '("~/system/" "~/system/martin@dev.local/")
      (cl-letf (((symbol-function 'magit-toplevel)
                 (lambda (&optional _dir) "/home/u/system/"))
                ((symbol-function 'expand-file-name)
                 (lambda (name &optional _dir)
                   (replace-regexp-in-string "\\`~/" "/home/u/" name)))
                ((symbol-function 'file-directory-p) (lambda (_dir) t))
                ((symbol-function 'file-truename) #'identity)
                ((symbol-function 'project-current)
                 (lambda (&optional _maybe-prompt _dir) (list 'vc 'Git "/home/u/system/")))
                ((symbol-function 'project-root) (lambda (project) (nth 2 project))))
        (should (equal (ai-code--detected-project-root)
                       "/home/u/system/martin@dev.local/"))))))

(ert-deftest test-ai-code-utils-detected-root-ignores-registered-ancestor ()
  "A registered project shallower than the Git root leaves it alone.
Registering a directory of repositories must not pull sessions up out of
the repository they were opened in."
  (let ((ai-code-project-root-detection 'innermost))
    (ai-code-test--with-known-roots '("/parent/")
      (let ((default-directory "/parent/repo/"))
        (cl-letf (((symbol-function 'magit-toplevel)
                   (lambda (&optional _dir) "/parent/repo/"))
                  ((symbol-function 'file-directory-p) (lambda (_dir) t))
                  ((symbol-function 'file-truename) #'identity)
                  ((symbol-function 'project-current)
                   (lambda (&optional _maybe-prompt _dir) nil)))
          (should (equal (ai-code--detected-project-root) "/parent/repo/")))))))

(ert-deftest test-ai-code-utils-known-root-skips-remote-entries ()
  "Remote entries must never be expanded: Tramp would dial the host.
The project list routinely names hosts that are unreachable, and this
runs on every completion keystroke."
  (let ((default-directory "/local/repo/sub/")
        (expanded '()))
    (cl-letf (((symbol-function 'project-known-project-roots)
               (lambda () '("/rpc:user@host:~/services/" "/local/repo/sub/")))
              ((symbol-function 'file-truename) #'identity)
              ((symbol-function 'expand-file-name)
               (lambda (name &optional _dir) (push name expanded) name)))
      (should (equal (ai-code--known-project-root) "/local/repo/sub/"))
      (should-not (seq-find (lambda (name) (string-prefix-p "/rpc:" name))
                            expanded)))))

(ert-deftest test-ai-code-utils-detected-root-git-setting-ignores-registered ()
  "`git' detection stays on the Git root whatever is registered."
  (let ((ai-code-project-root-detection 'git)
        (default-directory "/repo/sub/"))
    (ai-code-test--with-known-roots '("/repo/sub/")
      (cl-letf (((symbol-function 'magit-toplevel)
                 (lambda (&optional _dir) "/repo/"))
                ((symbol-function 'file-directory-p) (lambda (_dir) t))
                ((symbol-function 'file-truename) #'identity)
                ((symbol-function 'project-current)
                 (lambda (&optional _maybe-prompt _dir) nil)))
        (should (equal (ai-code--detected-project-root) "/repo/"))))))

;;; --- Prompt paths ---

(ert-deftest test-ai-code-utils-prompt-path-relative-inside-root ()
  "A file under the root is rendered relative to it."
  (let ((root (file-name-as-directory
               (file-truename (make-temp-file "ai-code-prompt-path-" t)))))
    (unwind-protect
        (let ((file (expand-file-name "src/main.el" root)))
          (make-directory (file-name-directory file) t)
          (with-temp-file file (insert "content"))
          (should (equal (ai-code--prompt-path file root) "src/main.el")))
      (ignore-errors (delete-directory root t)))))

(ert-deftest test-ai-code-utils-prompt-path-absolute-outside-root ()
  "A file outside the root keeps its absolute path so it still resolves."
  (let ((root (file-name-as-directory
               (file-truename (make-temp-file "ai-code-prompt-path-" t))))
        (sibling (file-name-as-directory
                  (file-truename (make-temp-file "ai-code-prompt-other-" t)))))
    (unwind-protect
        (let ((file (expand-file-name "main.el" sibling)))
          (with-temp-file file (insert "content"))
          (should (equal (ai-code--prompt-path file root) file)))
      (ignore-errors (delete-directory root t))
      (ignore-errors (delete-directory sibling t)))))

(ert-deftest test-ai-code-utils-files-dir-name-is-string ()
  "ai-code-files-dir-name should be a non-empty string constant."
  (should (stringp ai-code-files-dir-name))
  (should (not (string-empty-p ai-code-files-dir-name))))

(ert-deftest test-ai-code-utils-get-files-directory-under-git-root ()
  "get-files-directory should return files dir under git root."
  (cl-letf (((symbol-function 'magit-toplevel)
             (lambda (&optional _dir) "/repo/")))
    (should (string-match-p "\\.ai\\.code\\.files"
                            (ai-code--get-files-directory)))))

(ert-deftest test-ai-code-utils-get-files-directory-fallback ()
  "get-files-directory should fall back to default-directory outside git."
  (let ((default-directory "/tmp/no-git/"))
    (cl-letf (((symbol-function 'magit-toplevel)
               (lambda (&optional _dir) nil)))
      (should (equal (ai-code--get-files-directory) "/tmp/no-git/")))))

(ert-deftest test-ai-code-utils-get-files-directory-under-subproject ()
  "Task files follow the session root into a monorepo subproject."
  (cl-letf (((symbol-function 'ai-code--detected-project-root)
             (lambda (&optional _dir) "/repo/apps/web/"))
            ((symbol-function 'ai-code--worktree-main-repo-root) (lambda () nil))
            ((symbol-function 'ai-code--git-root) (lambda (&optional _dir) "/repo/")))
    (should (equal (ai-code--get-files-directory)
                   "/repo/apps/web/.ai.code.files"))))

(ert-deftest test-ai-code-utils-get-files-directory-maps-worktree-subproject ()
  "A worktree subproject shares task files with the same subproject upstream."
  (cl-letf (((symbol-function 'ai-code--detected-project-root)
             (lambda (&optional _dir) "/wt/apps/web/"))
            ((symbol-function 'ai-code--worktree-main-repo-root)
             (lambda () "/repo/"))
            ((symbol-function 'ai-code--git-root) (lambda (&optional _dir) "/wt/"))
            ((symbol-function 'file-directory-p) (lambda (_dir) t)))
    (should (equal (ai-code--get-files-directory)
                   "/repo/apps/web/.ai.code.files"))))

(ert-deftest test-ai-code-utils-ensure-files-directory-creates-dir ()
  "ensure-files-directory should create the directory if needed."
  (let* ((tmp-root (file-truename (make-temp-file "ai-code-utils-test-" t)))
         (expected-dir (expand-file-name ".ai.code.files" tmp-root)))
    (unwind-protect
        (cl-letf (((symbol-function 'magit-toplevel)
                   (lambda (&optional _dir) tmp-root)))
          (should-not (file-directory-p expected-dir))
          (let ((result (ai-code--ensure-files-directory)))
            (should (file-directory-p expected-dir))
            (should (equal result expected-dir))))
      (ignore-errors (delete-directory tmp-root t)))))

;;; --- Text utilities ---

(ert-deftest test-ai-code-utils-get-clipboard-text-returns-string-or-nil ()
  "get-clipboard-text should return a plain string or nil."
  (cl-letf (((symbol-function 'gui-get-selection)
             (lambda (&rest _args) nil))
            ((symbol-function 'current-kill)
             (lambda (&rest _args) "kill ring text")))
    (let ((result (ai-code--get-clipboard-text)))
      (should (stringp result))
      (should (equal result "kill ring text")))))

(ert-deftest test-ai-code-utils-get-clipboard-text-strips-properties ()
  "get-clipboard-text should strip text properties."
  (let ((propertied (propertize "hello" 'face 'bold)))
    (cl-letf (((symbol-function 'gui-get-selection)
               (lambda (&rest _args) nil))
              ((symbol-function 'current-kill)
               (lambda (&rest _args) propertied)))
      (let ((result (ai-code--get-clipboard-text)))
        (should (equal result "hello"))
        (should-not (text-properties-at 0 result))))))

(ert-deftest test-ai-code-utils-get-clipboard-text-nil-when-empty ()
  "get-clipboard-text should return nil when clipboard and kill ring are empty."
  (cl-letf (((symbol-function 'gui-get-selection)
             (lambda (&rest _args) nil))
            ((symbol-function 'current-kill)
             (lambda (&rest _args) (error "Kill ring empty"))))
    (should-not (ai-code--get-clipboard-text))))

(ert-deftest test-ai-code-utils-get-window-files-returns-list ()
  "get-window-files should return a list of file paths from visible windows."
  (with-temp-buffer
    (setq-local buffer-file-name "/tmp/test.el")
    (cl-letf (((symbol-function 'window-list)
               (lambda (&rest _args) (list (selected-window))))
              ((symbol-function 'window-buffer)
               (lambda (_w) (current-buffer))))
      (let ((result (ai-code--get-window-files)))
        (should (listp result))
        (should (member "/tmp/test.el" result))))))

(ert-deftest test-ai-code-utils-get-context-files-string-with-file ()
  "get-context-files-string should include current buffer file."
  (with-temp-buffer
    (setq-local buffer-file-name "/tmp/main.el")
    (cl-letf (((symbol-function 'ai-code--get-window-files)
               (lambda () '("/tmp/main.el" "/tmp/other.el"))))
      (let ((result (ai-code--get-context-files-string)))
        (should (string-match-p "/tmp/main.el" result))
        (should (string-match-p "/tmp/other.el" result))))))

(ert-deftest test-ai-code-utils-get-context-files-string-empty-without-file ()
  "get-context-files-string should return empty string without buffer-file-name."
  (with-temp-buffer
    (should (equal (ai-code--get-context-files-string) ""))))

(ert-deftest test-ai-code-utils-format-repo-context-info-nil-when-empty ()
  "format-repo-context-info should return nil when no context stored."
  (let ((ai-code--repo-context-info (make-hash-table :test #'equal)))
    (cl-letf (((symbol-function 'magit-toplevel)
               (lambda (&optional _dir) "/repo/")))
      (should-not (ai-code--format-repo-context-info)))))

(ert-deftest test-ai-code-utils-format-repo-context-info-with-entries ()
  "format-repo-context-info should format stored context entries."
  (let ((ai-code--repo-context-info (make-hash-table :test #'equal)))
    (puthash "/repo/root/" '("entry2" "entry1")
             ai-code--repo-context-info)
    (cl-letf (((symbol-function 'ai-code--git-root)
               (lambda (&optional _dir) "/repo/root/")))
      (let ((result (ai-code--format-repo-context-info)))
        (should (stringp result))
        (should (string-match-p "entry1" result))
        (should (string-match-p "entry2" result))))))

(provide 'test_ai-code-utils)

;;; test_ai-code-utils.el ends here
