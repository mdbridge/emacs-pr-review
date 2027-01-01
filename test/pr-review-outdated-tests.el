;;; pr-review-outdated-tests.el --- Tests for placing review threads  -*- lexical-binding: t; -*-

;; This program is free software; you can redistribute it and/or modify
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

;; Run with (dependencies must be installed as packages):
;;   emacs -Q --batch -f package-initialize -L . \
;;     -l test/pr-review-outdated-tests.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'pr-review)

(defun pr-review-tests--lines (&rest items)
  "Return text made of ITEMS, each a line or a range (FROM . TO) of \"line N\"."
  (mapconcat (lambda (item)
               (if (consp item)
                   (mapconcat (lambda (i) (format "line %d\n" i))
                              (number-sequence (car item) (cdr item)) "")
                 (concat item "\n")))
             items ""))

;;; Mapping lines

(ert-deftest pr-review-outdated-test-map-line ()
  ;; 3 lines added at the top, 20-22 rewritten as 5 lines, 40-41 removed
  (let ((old (pr-review-tests--lines '(1 . 50)))
        (new (pr-review-tests--lines "a" "b" "c" '(1 . 19) "v" "w" "x" "y" "z"
                                     '(23 . 39) '(42 . 50))))
    (pcase-dolist (`(,line ,expected ,label)
                   '((1 4 "same line")
                     (10 13 "same line")
                     (19 22 "same line")
                     (20 27 "no match; code here was rewritten")
                     (21 27 "no match; code here was rewritten")
                     (22 27 "no match; code here was rewritten")
                     (23 28 "same line")
                     (30 35 "same line")
                     (39 44 "same line")
                     (40 44 "no match; code here was removed")
                     (41 44 "no match; code here was removed")
                     (42 45 "same line")
                     (50 53 "same line")))
      (should (equal (cons line (pr-review-outdated--map-line old new line))
                     (cons line (cons expected label)))))))

(ert-deftest pr-review-outdated-test-map-line-edges ()
  (let ((old (pr-review-tests--lines '(1 . 5)))
        (removed "no match; code here was removed")
        (bad "original line not found"))
    (should (equal (pr-review-outdated--map-line old old 5) '(5 . "same line")))
    ;; removed at the top and at the end; empty file
    (should (equal (pr-review-outdated--map-line old (pr-review-tests--lines '(3 . 5)) 2)
                   (cons 0 removed)))
    (should (equal (pr-review-outdated--map-line old (pr-review-tests--lines '(1 . 3)) 5)
                   (cons 3 removed)))
    (should (equal (pr-review-outdated--map-line old "" 3) (cons 0 removed)))
    ;; line added right after, and right before
    (should (equal (pr-review-outdated--map-line
                    old (pr-review-tests--lines '(1 . 3) "x" '(4 . 5)) 3)
                   '(3 . "same line")))
    (should (equal (pr-review-outdated--map-line
                    old (pr-review-tests--lines '(1 . 3) "x" '(4 . 5)) 4)
                   '(5 . "same line")))
    ;; bad line numbers
    (dolist (line '(6 0 nil))
      (should (equal (pr-review-outdated--map-line old old line) (cons nil bad))))
    ;; non-ASCII text, and something that looks like a hunk header
    (should (equal (pr-review-outdated--map-line
                    "\u00e9\n@@ -1 +1 @@\nz\n" "new\n\u00e9\n@@ -1 +1 @@\nz\n" 3)
                   '(4 . "same line")))))

;;; Placing threads

(cl-defun pr-review-tests--thread (id &key (path "a.txt") (side "RIGHT") line start-line
                                      original (outdated t) (type "LINE") (commit "old")
                                      resolved)
  "Return a fake review thread with ID, as fetched from GitHub."
  `((id . ,id) (path . ,path) (diffSide . ,side) (line . ,line) (startLine . ,start-line)
    (originalLine . ,original) (isOutdated . ,outdated) (subjectType . ,type)
    (isResolved . ,resolved) (isCollapsed . nil)
    (comments (nodes ((id . ,(concat id "-comment")) (databaseId . 1)
                      (originalCommit . ,(and commit `((oid . ,commit))))
                      (author (login . "bob")) (body . "hi") (bodyHTML . "<p>hi</p>")
                      (createdAt . "2026-01-01T00:00:00Z")
                      (diffHunk . "@@ -1 +1 @@\n-gone\n+quoted"))))))

(defmacro pr-review-tests--with-files (files &rest body)
  "Run BODY in a temporary PR buffer, where only FILES can be fetched.
FILES is an alist from \"COMMIT:PATH\" to text, `unreadable', or `error'.
The variable `requests' is the list of files requested by each fetch."
  (declare (indent 1))
  `(with-temp-buffer
     (let (requests)
       (setq pr-review--pr-path '("owner" "repo" 1))
       (cl-letf (((symbol-function 'pr-review--execute-graphql-raw)
                  (lambda (_query variables)
                    (let ((names (mapcar #'cdr (cddr variables))))
                      (push names requests)
                      (when (seq-some (lambda (name)
                                        (eq 'error (alist-get name ,files nil nil #'equal)))
                                      names)
                        (error "Fake failure"))
                      `((repository
                         . ,(mapcar
                             (lambda (variable)
                               (let ((file (alist-get (cdr variable) ,files nil nil #'equal)))
                                 (cons (car variable)
                                       (pcase file
                                         ('nil nil)
                                         ('unreadable '((__typename . "Commit")))
                                         (_ `((__typename . "Blob") (text . ,file)
                                              (isTruncated . nil)))))))
                             (cddr variables))))))))
         ,@body))))

(defun pr-review-tests--placement (id)
  "Return the placement of thread ID as a list."
  (let ((placement (pr-review-outdated-lookup id)))
    (list (pr-review-placement-side placement)
          (pr-review-placement-line placement)
          (pr-review-placement-label placement))))

(ert-deftest pr-review-outdated-test-prepare ()
  (pr-review-tests--with-files `(("old:a.txt" . ,(pr-review-tests--lines '(1 . 9)))
                                 ("old2:a.txt" . ,(pr-review-tests--lines '(3 . 9)))
                                 ("head:a.txt" . ,(pr-review-tests--lines "x" '(1 . 9)))
                                 ("old:gone.txt" . "text\n")
                                 ("old:sub" . unreadable)
                                 ("head:sub" . unreadable))
    (let ((threads
           (list (pr-review-tests--thread "file" :type "FILE" :line 1)
                 (pr-review-tests--thread "current" :outdated nil :line 7 :original 5)
                 (pr-review-tests--thread "current-left" :outdated nil :side "LEFT" :line 8)
                 (pr-review-tests--thread "left" :side "LEFT" :original 5)
                 (pr-review-tests--thread "left-line" :side "LEFT" :line 6 :original 5)
                 (pr-review-tests--thread "gone" :path "gone.txt" :original 1)
                 (pr-review-tests--thread "no-old" :commit "lost" :original 1)
                 (pr-review-tests--thread "no-commit" :commit nil :original 1)
                 (pr-review-tests--thread "sub" :path "sub" :original 1)
                 (pr-review-tests--thread "right" :original 5)
                 (pr-review-tests--thread "right2" :commit "old2" :original 5))))
      (pr-review-outdated-prepare threads "head")
      (pcase-dolist (`(,id . ,expected)
                     '(("file" nil nil "comment on whole file")
                       ("current" "RIGHT" 7 "")
                       ("current-left" "LEFT" 8 "")
                       ("left" nil nil "left side not handled yet")
                       ("left-line" "LEFT" 6 "GitHub's line")
                       ("gone" nil nil "file deleted or renamed")
                       ("no-old" nil nil "original version not available")
                       ("no-commit" nil nil "original version not available")
                       ("sub" nil nil "file not readable")
                       ("right" "RIGHT" 6 "same line")
                       ("right2" "RIGHT" 8 "same line")))
        (should (equal (cons id (pr-review-tests--placement id)) (cons id expected))))
      ;; files are fetched once, even over a refresh, unless the head changes
      (should (= 1 (length requests)))
      (should (equal (length (car requests)) (length (seq-uniq (car requests)))))
      (pr-review-outdated-prepare threads "head")
      (should (= 1 (length requests)))
      (pr-review-outdated-prepare threads "head2")
      (should (= 2 (length requests)))
      (should (seq-every-p (lambda (name) (string-prefix-p "head2:" name)) (car requests))))))

(ert-deftest pr-review-outdated-test-failures ()
  (pr-review-tests--with-files '(("old:a.txt" . "a\n") ("head:a.txt" . "a\n")
                                 ("old:bad.txt" . error))
    (let ((pr-review-outdated--fetch-batch-size 2)
          (threads (list (pr-review-tests--thread "ok" :original 1)
                         (pr-review-tests--thread "bad" :path "bad.txt" :original 1)))
          (inhibit-message t))
      (pr-review-outdated-prepare threads "head")
      ;; one failed request does not affect files in others, and is retried
      (should (equal (pr-review-tests--placement "ok") '("RIGHT" 1 "same line")))
      (should (equal (pr-review-tests--placement "bad") '(nil nil "file not readable")))
      (should (= 2 (length requests)))
      (pr-review-outdated-prepare threads "head")
      (should (= 3 (length requests)))
      ;; git not working
      (cl-letf (((symbol-function 'call-process) (lambda (&rest _) 128)))
        (puthash '("old" . "a.txt") "b\n" pr-review-outdated--files)
        (pr-review-outdated-prepare threads "head")
        (should (equal (pr-review-tests--placement "ok")
                       '(nil nil "could not compare versions")))))))

(ert-deftest pr-review-outdated-test-large-files ()
  (let ((old (pr-review-tests--lines '(1 . 9)))
        (new (pr-review-tests--lines "x" '(1 . 9)))
        (threads (list (pr-review-tests--thread "big" :original 9)))
        (inhibit-message t)
        fetched broken)
    (with-temp-buffer
      (setq pr-review--pr-path '("owner" "repo" 1))
      (cl-letf (((symbol-function 'pr-review--execute-graphql-raw)
                 (lambda (_query variables)
                   `((repository
                      . ,(mapcar (lambda (variable)
                                   `(,(car variable) (__typename . "Blob")
                                     (text . "line 1\nli") (isTruncated . t)))
                                 (cddr variables))))))
                ((symbol-function 'pr-review--fetch-file)
                 (lambda (path commit)
                   (push (cons commit path) fetched)
                   (when (and broken (equal commit "head"))
                     (error "Fake failure"))
                   (if (equal commit "old") old new))))
        ;; one failing does not affect the other, and is retried
        (setq broken t)
        (pr-review-outdated-prepare threads "head")
        (should (equal (pr-review-tests--placement "big") '(nil nil "file not readable")))
        (should (= 2 (length fetched)))
        (setq broken nil fetched nil)
        (pr-review-outdated-prepare threads "head")
        (should (equal fetched '(("head" . "a.txt"))))
        (should (equal (pr-review-tests--placement "big") '("RIGHT" 10 "same line")))
        (should (= 10 (length (pr-review-outdated-file-lines "a.txt"))))
        ;; then kept
        (pr-review-outdated-prepare threads "head")
        (should (= 1 (length fetched)))))))

(ert-deftest pr-review-outdated-test-status ()
  (cl-flet ((status (line label &rest args)
              (pr-review-outdated-status (apply #'pr-review-tests--thread "x" args)
                                         (make-pr-review-placement :line line :label label))))
    (should (equal (status 5 "" :outdated nil :line 5) ""))
    (should (equal (status 5 "same line") "ADJUSTED (same line)"))
    (should (equal (status 5 "same line" :line 6) "ADJUSTED (same line)"))
    (should (equal (status 5 "same line" :line 5) "ADJUSTED (same line)"))
    (should (equal (status 0 "removed") "ADJUSTED (removed)"))
    (should (equal (status 6 "GitHub's line" :line 6 :side "LEFT") "OUTDATED (GitHub's line)"))
    (should (equal (status nil "why") "OUTDATED (why)"))
    (should (equal (status nil "whole file" :type "FILE" :line 1) "OUTDATED (whole file)"))
    (should (equal (status nil "whole file" :type "FILE" :outdated nil :line 1)
                   "(whole file)"))))

;;; Commenting

(defun pr-review-tests--git-diff (old new)
  "Return a diff from text OLD to text NEW, of a file a.txt."
  (let ((default-directory (file-name-as-directory (make-temp-file "pr-review-" t))))
    (unwind-protect
        (with-temp-buffer
          (dolist (dir '("old" "new"))
            (make-directory dir)
            (write-region (if (equal dir "old") old new) nil (concat dir "/a.txt") nil 'silent))
          (call-process "git" nil t nil "diff" "--no-index" "--no-prefix" "--no-color"
                        "old/a.txt" "new/a.txt")
          (replace-regexp-in-string (rx (or "old" "new") "/a.txt") "a.txt" (buffer-string)))
      (delete-directory default-directory t))))

(defun pr-review-tests--random-edit (lines prefix)
  "Return LINES with some deleted, and some added that start with PREFIX."
  (let ((count 0))
    (seq-mapcat (lambda (line)
                  (pcase (random 12)
                    (0 nil)
                    (1 (list line (format "%s %d" prefix (setq count (1+ count)))))
                    (2 (list (format "%s %d" prefix (setq count (1+ count)))))
                    (_ (list line))))
                lines)))

(ert-deftest pr-review-test-comment-line-random ()
  (random "comment line")
  (let ((text (lambda (lines) (concat (string-join lines "\n") "\n")))
        (found 0) (refused 0))
    (dotimes (_ 25)
      (let* ((base (mapcar (lambda (i) (format "base %d" i)) (number-sequence 1 60)))
             (middle (pr-review-tests--random-edit base "middle"))
             (head (pr-review-tests--random-edit middle "head"))
             (earlier (pr-review-tests--git-diff (funcall text base) (funcall text middle)))
             (shown (pr-review-tests--git-diff (funcall text middle) (funcall text head)))
             (full (pr-review-tests--git-diff (funcall text base) (funcall text head))))
        (pcase-dolist (`(,left ,right ,_)
                       (pr-review-comment-line--file-lines
                        (car (pr-review-comment-line--parse shown))))
          (let ((result (pr-review-comment-line-find "a.txt" left right shown full
                                                     (lambda () earlier)))
                (wanted (if right (nth (1- right) head) (nth (1- left) middle))))
            (if (stringp result)
                (progn
                  (setq refused (1+ refused))
                  ;; deleted lines of the base are always in the full diff
                  (should (or right (not (member wanted base)))))
              (setq found (1+ found))
              (pcase-let ((`(,side ,line . ,_) result))
                (should (equal wanted
                               (nth (1- line) (if (equal side "LEFT") base head))))))))))
    (should (< 100 found))
    (should (< 20 refused))))

(ert-deftest pr-review-test-comment-line-unknown-version ()
  (let ((shown (pr-review-tests--git-diff "a\nb\nc\n" "a\nc\n"))
        (other (pr-review-tests--git-diff "x\na\nb\nc\n" "a\nc\n")))
    (should (equal (pr-review-comment-line-find "a.txt" 2 nil shown shown #'ignore)
                   '("LEFT" 2 1 1)))
    ;; the versions do not fit together, e.g., because of a merge
    (should (string-prefix-p "cannot tell"
                             (pr-review-comment-line-find "a.txt" 2 nil shown other #'ignore)))
    (should (string-prefix-p "cannot tell"
                             (pr-review-comment-line-find "a.txt" 2 nil shown shown
                                                          (lambda () other))))
    (should (string-match-p "does not change this file"
                            (pr-review-comment-line-find "a.txt" 2 nil shown "" #'ignore)))))

(ert-deftest pr-review-test-comment-line-renamed-earlier ()
  ;; an earlier commit that does not change the contents has no hashes
  (let* ((shown (pr-review-tests--git-diff "a\nb\nc\n" "a\nc\n"))
         (other (pr-review-tests--git-diff "x\na\nb\nc\n" "a\nc\n"))
         (rename "diff --git old.txt a.txt\nsimilarity index 100%\nrename from old.txt\nrename to a.txt\n")
         (mode "diff --git a.txt a.txt\nold mode 100644\nnew mode 100755\n")
         (full (replace-regexp-in-string "\\`diff.*\n" rename shown)))
    (should (equal (pr-review-comment-line-find "a.txt" 2 nil shown full (lambda () rename))
                   '("LEFT" 2 1 1)))
    (should (equal (pr-review-comment-line-find "a.txt" 2 nil shown shown (lambda () mode))
                   '("LEFT" 2 1 1)))
    (should (string-prefix-p "cannot tell"
                             (pr-review-comment-line-find "a.txt" 2 nil shown other
                                                          (lambda () mode))))))

(defun pr-review-tests--selected-region-input (base middle head count)
  "Return input for a thread on the first COUNT lines from MIDDLE to HEAD.
BASE, MIDDLE, and HEAD are texts of the file, the first being that of the
PR's base."
  (with-temp-buffer
    (pr-review-mode)
    (let ((inhibit-read-only t)
          (shown (pr-review-tests--git-diff middle head)))
      (setq pr-review--pr-info '((baseRefOid . "base") (headRefOid . "head"))
            pr-review--selected-commits '("x")
            pr-review--selected-commit-base "middle"
            pr-review--selected-commit-head "head")
      (magit-insert-section (magit-section)
        (insert "Files changed\n")
        (pr-review--insert-diff shown))
      (goto-char (point-min))
      (re-search-forward "^@@ ")
      (forward-line)
      (push-mark (point) t t)
      (forward-line count)
      (cl-letf (((symbol-function 'pr-review--fetch-compare-cached)
                 (lambda (from to)
                   (pcase (list from to)
                     ('("middle" "head") shown)
                     ('("base" "head") (pr-review-tests--git-diff base head))
                     ('("base" "middle") (pr-review-tests--git-diff base middle)))))
                (transient-mark-mode t))
        (let-alist (pr-review--get-review-thread-input-at-current-point)
          (list .startSide .startLine .side .line))))))

(ert-deftest pr-review-test-comment-region-order ()
  ;; "a" was added before "b" first, and then "b" was deleted; the full diff
  ;; has the deleted line first
  (should (equal (pr-review-tests--selected-region-input "b\n" "a\nb\n" "a\n" 2)
                 '("LEFT" 1 "RIGHT" 1)))
  ;; nothing to change if the order is the same
  (should (equal (pr-review-tests--selected-region-input "a\nb\n" "a\nb\n" "a\n" 2)
                 '("RIGHT" 1 "LEFT" 2)))
  ;; the full diff has -b -c +a +d, so that from b to a there would be c too
  (should (string-match-p
           "another order"
           (error-message-string
            (should-error (pr-review-tests--selected-region-input
                           "b\nc\n" "a\nb\nc\n" "a\nd\n" 2)
                          :type 'user-error)))))

(ert-deftest pr-review-test-unquote-diff-paths ()
  (let ((quoted (concat "diff --git \"a/caf\\303\\251 x.txt\" \"b/caf\\303\\251 x.txt\"\n"
                        "index 123..456 100644\n"
                        "--- \"a/caf\\303\\251 x.txt\"\t\n+++ \"b/caf\\303\\251 x.txt\"\t\n"
                        "@@ -1 +1 @@\n--- \"a/caf\\303\\251\"\n+b\n"))
        (rename (concat "diff --git a/plain \"b/\\\"q\\\" \\303\\251\"\nsimilarity index 100%\n"
                        "rename from plain\nrename to \"\\\"q\\\" \\303\\251\"\n"))
        (plain "diff --git a/x b/x\n--- a/x\n+++ b/x\n@@ -1 +1 @@\n-\"y\"\n+b\n"))
    (should (equal (pr-review--unquote-diff-paths (concat plain quoted plain))
                   (concat plain
                           "diff --git a/caf\u00e9 x.txt b/caf\u00e9 x.txt\n"
                           "index 123..456 100644\n"
                           "--- a/caf\u00e9 x.txt\t\n+++ b/caf\u00e9 x.txt\t\n"
                           ;; contents stay the same
                           "@@ -1 +1 @@\n--- \"a/caf\\303\\251\"\n+b\n"
                           plain)))
    ;; a name that starts with a quote must stay quoted
    (should (equal (pr-review--unquote-diff-paths rename)
                   (string-replace "\"b/\\\"q\\\" \\303\\251\"" "b/\"q\" \u00e9" rename)))
    (should (eq (pr-review--unquote-diff-paths plain) plain))))

(ert-deftest pr-review-test-suggestion-text ()
  (with-temp-buffer
    (pr-review-mode)
    (setq pr-review--pr-info '((baseRefOid . "base") (headRefOid . "head")))
    (let ((inhibit-read-only t) (transient-mark-mode t) (inhibit-message t)
          (suggestion
           (lambda (from to)
             (goto-char (point-min))
             (re-search-forward from)
             (push-mark (line-beginning-position) t t)
             (re-search-forward to)
             (let (text)
               (cl-letf (((symbol-function 'pr-review--open-input-buffer)
                          (lambda (_ open &rest _)
                            (setq text (with-temp-buffer
                                         (when open (funcall open))
                                         (buffer-string))))))
                 (pr-review-add-pending-review-thread))
               text))))
      (magit-insert-section (magit-section)
        (insert "Files changed\n")
        (pr-review--insert-diff
         (pr-review-tests--git-diff "one\ntwo\nthree\n  - x\n" "one\nnew\n\n  - x\n")))
      (pr-review--add-pending-review-thread-exit-callback
       (current-buffer)
       '((path . "a.txt") (line . 2) (side . "RIGHT") (-commit . "head")) "comment")
      (goto-char (point-min))
      (re-search-forward "^-three\n")
      (insert "> 1 comments from @x  Go to thread\n")
      (should (equal (funcall suggestion "^-two" "^   - x")
                     "```suggestion\nnew\n\n  - x\n```"))
      ;; the region can end inside a line
      (should (equal (funcall suggestion "^-three" "^[+]ne")
                     "```suggestion\nnew\n```"))
      (should (equal (funcall suggestion "^-two" "^-three") "")))))

(ert-deftest pr-review-test-view-renamed-file ()
  (with-temp-buffer
    (pr-review-mode)
    (setq pr-review--pr-path '("owner" "repo" 1)
          pr-review--pr-info '((baseRefOid . "base") (headRefOid . "head")))
    (let ((inhibit-read-only t) requests)
      (magit-insert-section (magit-section)
        (insert "Files changed\n")
        (pr-review--insert-diff
         (concat "diff --git a/d/old.txt b/d/new \u00e9.txt\nsimilarity index 50%\n"
                 "rename from d/old.txt\nrename to d/new \u00e9.txt\nindex 1234567..2345678 100644\n"
                 "--- d/old.txt\n+++ d/new \u00e9.txt\n@@ -1 +1 @@\n-old line\n+new line\n")))
      (cl-letf (((symbol-function 'ghub-request)
                 (lambda (_method url params &rest _)
                   (push (cons url (alist-get 'ref params)) requests)
                   "text\n"))
                ((symbol-function 'pr-review--ghub-common-request-args) #'ignore)
                ((symbol-function 'pr-review--make-temp-file) #'ignore)
                ((symbol-function 'find-file-other-window) (lambda (_) (current-buffer)))
                ((symbol-function 'ediff-files) #'ignore))
        (let ((old '("/repos/owner/repo/contents/d/old.txt" . "base"))
              (new '("/repos/owner/repo/contents/d/new%20%C3%A9.txt" . "head")))
          (dolist (item `(("^-old" ,old) ("^[+]new" ,new)))
            (setq requests nil)
            (goto-char (point-min))
            (re-search-forward (car item))
            (save-excursion (call-interactively #'pr-review-view-file))
            (should (equal requests (cdr item))))
          (setq requests nil)
          (call-interactively #'pr-review-ediff-file)
          (should (equal (reverse requests) (list old new))))))))

(ert-deftest pr-review-test-gitlab-partly-submitted ()
  (with-temp-buffer
    (pr-review-mode)
    (setq pr-review--forge 'gitlab
          pr-review--diff-begin-point (point-min)
          pr-review--pr-info '((id . "MR") (headRefOid . "h") (baseRefOid . "b")))
    (let ((refused '("two")) (inhibit-read-only t) (inhibit-message t) sent)
      (insert "diff\n")
      (cl-letf (((symbol-function 'pr-review--execute-graphql)
                 (lambda (name variables)
                   (let ((text (let-alist variables .input.body)))
                     (push text sent)
                     (if (eq name 'create-note)
                         '((createNote (note (id . 1))))
                       (if (member text refused)
                           '((createDiffNote (note) (errors "bad line")))
                         '((createDiffNote (note (id . 1)) (errors)))))))))
        (dolist (body '("one" "two" "three"))
          (pr-review--add-pending-review-thread-exit-callback
           (current-buffer)
           `((newLine . 1) (-gh-compat-info (path . "a") (side . "RIGHT") (line . 1)) (-commit . "h"))
           body))
        (should (string-match-p
                 "PARTLY submitted: 1 of 3.*bad line"
                 (error-message-string
                  (should-error (pr-review--submit-review-exit-callback
                                 (current-buffer) "COMMENT" "body")))))
        (should (equal (reverse sent) '("one" "two")))
        (should (equal (mapcar (lambda (thread) (alist-get 'body thread))
                               pr-review--pending-review-threads)
                       '("three" "two")))
        ;; it is not shown as pending any more, and not posted again
        (should-not (string-match-p "one" (buffer-string)))
        (should (string-match-p "two" (buffer-string)))
        (should (string-match-p "three" (buffer-string)))
        (setq sent nil refused nil)
        (pr-review--submit-review-exit-callback (current-buffer) "COMMENT" "body")
        (should (equal (reverse sent) '("two" "three" "body")))
        (should-not pr-review--pending-review-threads)))))

(ert-deftest pr-review-test-refused-mutation ()
  (cl-letf* ((response nil)
             ((symbol-function 'ghub-graphql) (lambda (&rest _) response))
             (run (lambda (query) (pr-review--execute-graphql-raw query nil))))
    (setq response '((data (addPullRequestReview))
                     (errors ((type . "UNPROCESSABLE") (message . "Line could not be resolved")))))
    (should (string-match-p "Line could not be resolved"
                            (error-message-string (should-error (funcall run "mutation($x: Y) {}")))))
    ;; for queries, or if only some changes failed, go on
    (should (equal (funcall run "query {}") '((addPullRequestReview))))
    (setq response '((data (a) (b (id . 1))) (errors ((message . "a failed")))))
    (should (equal (funcall run "mutation {}") '((a) (b (id . 1)))))
    (setq response '((data (a))))
    (should (equal (funcall run "mutation {}") '((a))))))

(ert-deftest pr-review-test-pending-threads-commit ()
  (with-temp-buffer
    (pr-review-mode)
    (setq pr-review--diff-begin-point (point-min)
          pr-review--pr-info
          '((id . "PR") (baseRefOid . "base") (headRefOid . "ccc1")
            (commits (nodes ((commit (oid . "aaa1") (abbreviatedOid . "aaa")))
                            ((commit (oid . "bbb1") (abbreviatedOid . "bbb")))
                            ((commit (oid . "ccc1") (abbreviatedOid . "ccc")))))))
    (let* ((answer t) (fail t) posted
           (thread '((path . "a") (line . 1) (side . "RIGHT") (-commit . "ccc1")
                     (-view (line . 5))))
           (state (lambda () (cons (length pr-review--pending-review-threads)
                                   (pr-review--current-commit-head))))
           (inhibit-message t))
      (cl-letf (((symbol-function 'pr-review--refresh-internal) #'ignore)
                ((symbol-function 'yes-or-no-p) (lambda (_) t))
                ((symbol-function 'y-or-n-p) (lambda (_) answer))
                ((symbol-function 'pr-review--post-review)
                 (lambda (&rest args)
                   (when fail (error "Line could not be resolved"))
                   (setq posted args))))
        (pr-review--add-pending-review-thread-exit-callback (current-buffer) (copy-alist thread) "one")
        ;; the version stays the same with all later commits, or all of them
        (pr-review--select-commit-at "bbb1")
        (pr-review--select-commit-at "aaa1")
        (should (equal (funcall state) '(1 . "ccc1")))
        ;; but not with only an earlier commit: nothing may change then
        (setq answer nil)
        (should-error (pr-review--select-commit-at "bbb1") :type 'user-error)
        (cl-letf (((symbol-function 'completing-read-multiple) (lambda (&rest _) '("bbb"))))
          (should-error (pr-review-select-commit) :type 'user-error))
        (should (equal (funcall state) '(1 . "ccc1")))
        ;; the same for a thread being written while the version was changed
        (should-error (pr-review--add-pending-review-thread-exit-callback
                       (current-buffer) '((path . "a") (line . 1) (-commit . "bbb1")) "two")
                      :type 'user-error)
        (should (equal (funcall state) '(1 . "ccc1")))
        ;; a failure keeps everything
        (should (string-match-p
                 "NOT submitted.*Line could not be resolved"
                 (error-message-string
                  (should-error (pr-review--submit-review-exit-callback
                                 (current-buffer) "COMMENT" "body")))))
        (should (equal (funcall state) '(1 . "ccc1")))
        (setq fail nil)
        (pr-review--submit-review-exit-callback (current-buffer) "COMMENT" "body")
        (should (equal (funcall state) '(0 . "ccc1")))
        (should (equal (seq-take posted 5) '("PR" "ccc1" "COMMENT"
                                (((body . "one") (path . "a") (line . 1) (side . "RIGHT")))
                                "body")))
        ;; with threads on an earlier commit, a refresh stays there
        (pr-review--select-commit-at "bbb1")
        (pr-review--add-pending-review-thread-exit-callback
         (current-buffer) '((path . "a") (line . 1) (side . "RIGHT") (-commit . "bbb1")) "three")
        (call-interactively #'pr-review-refresh)
        (should (equal (funcall state) '(1 . "bbb1")))
        ;; but not if the thread is for the PR's head, since it was being
        ;; written while the earlier commit was selected
        (setq pr-review--pending-review-threads nil)
        (pr-review--add-pending-review-thread-exit-callback (current-buffer) (copy-alist thread) "four")
        (call-interactively #'pr-review-refresh)
        (should (equal (funcall state) '(1 . "ccc1")))
        (setq pr-review--pending-review-threads nil)
        (pr-review--select-commit-at "bbb1")
        (pr-review--add-pending-review-thread-exit-callback
         (current-buffer) '((path . "a") (line . 1) (side . "RIGHT") (-commit . "bbb1")) "five")
        ;; unless they are discarded
        (cl-letf (((symbol-function 'yes-or-no-p) #'ignore))
          (call-interactively #'pr-review-refresh))
        (should (equal (funcall state) '(0 . "ccc1")))))))

(ert-deftest pr-review-test-pending-thread-position ()
  (with-temp-buffer
    (setq pr-review--pr-info '((baseRefOid . "base") (headRefOid . "head")))
    (let* ((view '((base . "b1") (head . "head") (path . "a") (line . 5) (side . "LEFT")))
           (left `((path . "a") (line . 3) (side . "LEFT") (-commit . "head") (-view . ,view)))
           (right '((path . "a") (line . 3) (side . "RIGHT") (-commit . "head")))
           (old '((path . "a") (line . 3) (side . "RIGHT") (-commit . "older"))))
      (should (eq (pr-review--pending-review-thread-position left) left))
      (should (eq (pr-review--pending-review-thread-position right) right))
      (should-not (pr-review--pending-review-thread-position old))
      (setq pr-review--selected-commits '("x")
            pr-review--selected-commit-head "head"
            pr-review--selected-commit-base "b1")
      (should (eq (pr-review--pending-review-thread-position left) view))
      (setq pr-review--selected-commit-base "b2")
      (should-not (pr-review--pending-review-thread-position left))
      (should (eq (pr-review--pending-review-thread-position right) right)))))

;;; Fetching PRs with many items

(defun pr-review-tests--fetch-paged (timeline threads page-size &optional fail-at)
  "Fetch a fake PR that has the lists TIMELINE and THREADS as items.
GitHub returns PAGE-SIZE items at once.  Request number FAIL-AT fails.
Return (PR . REQUESTS), where REQUESTS is the number of requests made."
  (let ((requests 0)
        (inhibit-message t))
    (cl-letf (((symbol-function 'pr-review--execute-graphql)
               (lambda (_name variables)
                 (setq requests (1+ requests))
                 (when (eql requests fail-at)
                   (error "Fake failure"))
                 (let-alist variables
                   (should (equal .pr_id 7))
                   (let* ((first (not (assq 'first_page variables)))
                          (end (if .timeline_before
                                   (string-to-number .timeline_before)
                                 (length timeline)))
                          (start (max 0 (- end page-size)))
                          (from (if .threads_after (string-to-number .threads_after) 0))
                          (to (min (length threads) (+ from page-size))))
                     `((repository
                        (pullRequest
                         ,@(when first '((title . "PR")))
                         ,@(when (or first .more_timeline)
                             `((timelineItems
                                (filteredCount . ,end)
                                (pageInfo (hasPreviousPage . ,(< 0 start))
                                          (startCursor . ,(number-to-string start)))
                                (nodes . ,(seq-subseq timeline start end)))))
                         ,@(when (or first .more_threads)
                             `((reviewThreads
                                (totalCount . ,(length threads))
                                (pageInfo (hasNextPage . ,(< to (length threads)))
                                          (endCursor . ,(number-to-string to)))
                                (nodes . ,(seq-subseq threads from to)))))))))))))
      (with-temp-buffer
        (setq pr-review--pr-path '("owner" "repo" "7"))
        (cons (pr-review--fetch-pr-info) requests)))))

(ert-deftest pr-review-test-fetch-all-pages ()
  (pcase-dolist (`(,timeline-length ,threads-length ,expected-requests)
                 '((0 0 1) (3 3 1) (4 0 2) (0 4 2) (10 2 4) (2 10 4) (10 5 4) (6 9 3)))
    (let ((timeline (number-sequence 1 timeline-length))
          (threads (number-sequence 101 (+ 100 threads-length))))
      (pcase-let ((`(,pr . ,requests) (pr-review-tests--fetch-paged timeline threads 3)))
        (let-alist pr
          (should (equal .title "PR"))
          (should (equal .timelineItems.nodes timeline))
          (should (equal .timelineItems.filteredCount timeline-length))
          (should-not .timelineItems.pageInfo.hasPreviousPage)
          (should (equal .reviewThreads.nodes threads))
          (should-not .reviewThreads.pageInfo.hasNextPage))
        (should (= requests expected-requests))))))

(ert-deftest pr-review-test-fetch-pages-independently ()
  ;; a bad page for the timeline does not affect the threads
  (pcase-dolist (`(,bad-page ,expected-requests ,still-more)
                 '((nil 3 t)
                   (((pageInfo (hasPreviousPage . t) (startCursor . nil))) 3 t)
                   (((pageInfo (hasPreviousPage . t) (startCursor . "c1"))) 3 t)
                   (((pageInfo (hasPreviousPage . nil) (startCursor . nil))) 3 nil)
                   ;; empty, but there is progress, so go on until there is none
                   (((pageInfo (hasPreviousPage . t) (startCursor . "c0"))) 3 t)))
    (let ((requests 0)
          (inhibit-message t))
      (cl-letf (((symbol-function 'pr-review--execute-graphql)
                 (lambda (_name variables)
                   (setq requests (1+ requests))
                   (should (< requests 10))
                   (let-alist variables
                     `((repository
                        (pullRequest
                         (timelineItems
                          . ,(if (= requests 1)
                                 '((filteredCount . 9)
                                   (pageInfo (hasPreviousPage . t) (startCursor . "c1"))
                                   (nodes 8 9))
                               bad-page))
                         (reviewThreads
                          (totalCount . 3)
                          (pageInfo (hasNextPage . ,(< requests 3))
                                    (endCursor . ,(format "t%d" requests)))
                          (nodes ,requests)))))))))
        (with-temp-buffer
          (setq pr-review--pr-path '("owner" "repo" 7))
          (let-alist (pr-review--fetch-pr-info)
            (should (equal .reviewThreads.nodes '(1 2 3)))
            (should-not .reviewThreads.pageInfo.hasNextPage)
            (should (equal .timelineItems.nodes '(8 9)))
            (should (eq still-more .timelineItems.pageInfo.hasPreviousPage)))
          (should (= requests expected-requests)))))))

(ert-deftest pr-review-test-fetch-all-pages-failure ()
  ;; keep what we have, and remember that it is not everything
  (let-alist (car (pr-review-tests--fetch-paged (number-sequence 1 10)
                                                (number-sequence 101 105) 3 3))
    (should (equal .timelineItems.nodes '(5 6 7 8 9 10)))
    (should (equal .timelineItems.filteredCount 10))
    (should (eq t .timelineItems.pageInfo.hasPreviousPage))
    (should (equal .reviewThreads.nodes '(101 102 103 104 105)))
    (should-not .reviewThreads.pageInfo.hasNextPage))
  ;; without the first page, there is nothing to show
  (should-error (pr-review-tests--fetch-paged '(1) nil 3 1)))

;;; Drawing

(ert-deftest pr-review-test-timeline-heading ()
  (pcase-dolist (`(,shown ,total ,expected)
                 '((nil nil "Timeline\n")
                   (0 0 "Timeline (0 events)\n")
                   (1 1 "Timeline (1 event)\n")
                   (424 424 "Timeline (424 events)\n")
                   (100 424 "Timeline (last 100 of 424 events)\n")))
    (with-temp-buffer
      (pr-review-mode)
      (let ((inhibit-read-only t))
        (magit-insert-section (pr-review--root-section)
          (magit-insert-heading "title")
          (pr-review--insert-timeline-heading shown total)
          (insert "after\n")))
      (should (equal (buffer-string) (concat "title\n" expected "after\n")))
      (goto-char (point-min))
      (forward-line)
      (should (pr-review--timeline-section-p (magit-current-section)))
      ;; nothing to collapse, but this must be harmless
      (call-interactively #'magit-section-show)
      (should (looking-at-p "Timeline")))))

(defconst pr-review-tests--diff "\
diff --git a.txt a.txt
index 111..222 100644
--- a.txt
+++ a.txt
@@ -10,4 +10,2 @@
 line 10
-old 11
 line 12
-old 13
@@ -31,2 +29,3 @@
 line 30
+new 30
 line 31
diff --git b.txt b.txt
index 111..222 100644
--- b.txt
+++ b.txt
@@ -1 +1 @@
-old
+new
diff --git old-name.txt new-name.txt
similarity index 100%
rename from old-name.txt
rename to new-name.txt
")

(defun pr-review-tests--draw (specs &optional diff)
  "Draw DIFF in the current buffer, with a link for each of SPECS.
Each is (ID PATH SIDE LINE)."
  (pr-review-mode)
  (let ((inhibit-read-only t))
    (magit-insert-section (pr-review--root-section)
      (insert "conversation\n")
      (magit-insert-section (pr-review--diff-section)
        (magit-insert-heading "Files changed")
        (pr-review--insert-diff (or diff pr-review-tests--diff)))
      (insert "buttons\n")
      (setq pr-review--in-diff-review-thread-links nil)
      (pcase-dolist (`(,id ,path ,side ,line) specs)
        (push (list (make-pr-review-placement :path path :side side :line line)
                    (format "> %s " id) "details" id nil)
              pr-review--in-diff-review-thread-links))
      (pr-review--insert-in-diff-review-thread-links))
    (magit-section-show magit-root-section)))

(defun pr-review-tests--shown (&optional visible-only)
  "Return the lines from the first file on, if VISIBLE-ONLY without hidden ones."
  (save-excursion
    (goto-char pr-review--diff-begin-point)
    (let (lines)
      (while (not (eobp))
        (unless (and visible-only (invisible-p (point)))
          (push (replace-regexp-in-string
                 "Go to thread" ""
                 (string-trim-right (buffer-substring-no-properties
                                     (line-beginning-position) (line-end-position))))
                lines))
        (forward-line))
      (mapcar #'string-trim-right (nreverse lines)))))

(ert-deftest pr-review-outdated-test-draw ()
  (with-temp-buffer
    (pr-review-tests--draw
     '(("after-all" "a.txt" "RIGHT" 90)
       ("whole" "a.txt" nil nil)
       ("ten" "a.txt" "RIGHT" 10)
       ("twenty-a" "a.txt" "RIGHT" 20)
       ("eighteen" "a.txt" "RIGHT" 18)
       ("twenty-b" "a.txt" "RIGHT" 20)
       ("zero" "a.txt" "RIGHT" 0)
       ("nine" "a.txt" "RIGHT" 9)
       ("ten-b" "a.txt" "RIGHT" 10)
       ("left" "a.txt" "LEFT" 11)
       ("left-hidden" "a.txt" "LEFT" 20)
       ("whole-b" "a.txt" nil nil)
       ("last" "b.txt" "RIGHT" 1)
       ("no-hunks" "new-name.txt" "RIGHT" 5)
       ("missing" "missing.txt" "RIGHT" 5)))
    (should (equal (pr-review-tests--shown)
                   '("modified   a.txt"
                     "> whole"
                     "> whole-b"
                     "> zero"
                     "[line 9, not part of the diff]"
                     "> nine"
                     "@@ -10,4 +10,2 @@"
                     " line 10"
                     "> ten"
                     "> ten-b"
                     "-old 11"
                     "> left"
                     " line 12"
                     "-old 13"
                     "[line 18, not part of the diff]"
                     "> eighteen"
                     "[line 20, not part of the diff]"
                     "> twenty-a"
                     "> twenty-b"
                     "[old line 20, not part of the diff]"
                     "> left-hidden"
                     "@@ -31,2 +29,3 @@"
                     " line 30"
                     "+new 30"
                     " line 31"
                     "[line 90, not part of the diff]"
                     "> after-all"
                     "modified   b.txt"
                     "@@ -1 +1 @@"
                     "-old"
                     "+new"
                     "> last"
                     "renamed    old-name.txt -> new-name.txt"
                     "rename from old-name.txt"
                     "rename to new-name.txt"
                     "[line 5, not part of the diff]"
                     "> no-hunks"
                     "buttons")))
    ;; nothing but diff lines can be commented on
    (goto-char (point-min))
    (while (re-search-forward "^\\(?:\\[\\|> \\)" nil t)
      (should-not (pr-review--get-diff-line-info (point))))
    ;; collapsing files hides everything in them
    (dolist (path '("a.txt" "b.txt" "new-name.txt"))
      (magit-section-hide (pr-review--find-diff-file-section path)))
    (should (equal (pr-review-tests--shown t)
                   '("modified   a.txt" "modified   b.txt"
                     "renamed    old-name.txt -> new-name.txt" "buttons")))))

(ert-deftest pr-review-outdated-test-draw-without-diff ()
  (with-temp-buffer
    (pr-review-mode)
    (let ((inhibit-read-only t))
      (magit-insert-section (pr-review--root-section)
        (pr-review--insert-diff nil)
        (setq pr-review--in-diff-review-thread-links
              (list (list (make-pr-review-placement :path "a.txt" :side "RIGHT" :line 1)
                          "> x " "details" "x" nil)))
        (pr-review--insert-in-diff-review-thread-links)))
    (should (equal (buffer-string) "Diff not available\n"))))

(ert-deftest pr-review-outdated-test-goto-placement ()
  (with-temp-buffer
    (pr-review-tests--draw '(("whole" "a.txt" nil nil)
                             ("zero" "a.txt" "RIGHT" 0)
                             ("ten" "a.txt" "RIGHT" 10)
                             ("twenty" "a.txt" "RIGHT" 20)))
    (pcase-dolist (`(,path ,side ,line ,expected ,found)
                   '(("a.txt" nil nil "modified   a.txt" t)
                     ("a.txt" "RIGHT" 0 "> zero Go to thread" t)
                     ("a.txt" "RIGHT" 10 " line 10" t)
                     ("a.txt" "LEFT" 13 "-old 13" t)
                     ("a.txt" "RIGHT" 20 "[line 20, not part of the diff]" t)
                     ("missing.txt" "RIGHT" 20 "modified   a.txt" nil)))
      (should (eq found (and (pr-review--goto-placement
                              (make-pr-review-placement :path path :side side :line line))
                             t)))
      (should (equal (buffer-substring-no-properties
                      (line-beginning-position) (line-end-position))
                     expected)))))

(ert-deftest pr-review-outdated-test-jump ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (pr-review-tests--draw '(("whole" "a.txt" nil nil)
                               ("ten" "a.txt" "RIGHT" 10)
                               ("ten-b" "a.txt" "RIGHT" 10)
                               ("last" "a.txt" "RIGHT" 90)))
      (cl-flet ((jump (id line)
                  (let ((inhibit-message t))
                    (pr-review--jump-to-placement
                     (make-pr-review-placement :path "a.txt" :side "RIGHT" :line line) id))
                  (should-not (invisible-p (point)))
                  (buffer-substring-no-properties
                   (line-beginning-position) (line-end-position))))
        ;; to the thread's own link, even if collapsed
        (dolist (collapse '(nil t))
          (pcase-dolist (`(,id ,line) '(("whole" nil) ("ten" 10) ("ten-b" 10) ("last" 90)))
            (when collapse
              (let ((file (pr-review--find-diff-file-section "a.txt")))
                (mapc #'magit-section-hide (oref file children))
                (magit-section-hide file)))
            (should (equal (jump id line) (format "> %s Go to thread" id)))))
        ;; without a link, to the line
        (should (equal (jump "unknown" 11) " line 12"))))))

(ert-deftest pr-review-outdated-test-link-line-is-button ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (pr-review-tests--draw '(("ten" "a.txt" "RIGHT" 10)))
      (let (jumped)
        (cl-letf (((symbol-function 'pr-review--goto-section-with-value)
                   (lambda (id) (push id jumped) (point))))
          (pr-review--goto-thread-link "ten")
          (let ((beg (point))
                (end (line-end-position)))
            (dolist (pos (number-sequence beg end))
              (setq jumped nil)
              (goto-char pos)
              (should (eq (key-binding (kbd "RET")) 'push-button))
              (push-button)
              (should (equal jumped '("ten"))))
            ;; but not on the lines around it
            (should-not (button-at (1- beg)))
            (should-not (button-at (1+ end)))
            ;; only the last part looks like a button
            (should (eq (get-text-property beg 'face) 'pr-review-in-diff-thread-title-face))
            (should (eq (get-text-property (1- end) 'face) 'pr-review-button-face))))))))

(ert-deftest pr-review-test-diff-paths ()
  (should (equal (pr-review--diff-paths nil) nil))
  (should (equal (pr-review--diff-paths pr-review-tests--diff)
                 '("a.txt" "b.txt" "new-name.txt")))
  (should (equal (pr-review--diff-paths
                  "diff --git a b.txt a b.txt\n--- a b.txt\n+++ /dev/null\n@@ -1 +0,0 @@\n-rename to x\n")
                 '("a b.txt"))))

(ert-deftest pr-review-test-threads-with-selected-commits ()
  (cl-flet ((item (path resolved)
              (list (make-pr-review-placement :path path) "title" "details" "id" resolved)))
    (with-temp-buffer
      (pr-review-mode)
      (setq pr-review--pr-info '((headRefOid . "head")))
      (should (pr-review--threads-in-diff-p))
      (setq pr-review--selected-commits '("x")
            pr-review--selected-commit-head "x")
      (should-not (pr-review--threads-in-diff-p))
      (setq pr-review--selected-commit-head "head")
      (should (pr-review--threads-in-diff-p))
      (setq pr-review--in-diff-review-thread-links (list (item "a.txt" nil)))
      (should-not (pr-review--threads-not-shown-note pr-review-tests--diff))
      (push (item "other.txt" t) pr-review--in-diff-review-thread-links)
      (push (item "other.txt" nil) pr-review--in-diff-review-thread-links)
      (push (item "old-name.txt" t) pr-review--in-diff-review-thread-links)
      (should (string-prefix-p "[not shown: 3 review threads (1 unresolved) "
                               (pr-review--threads-not-shown-note pr-review-tests--diff))))))

(ert-deftest pr-review-test-left-thread-with-selected-commits ()
  (let ((thread '((id . "t1") (path . "a.txt") (diffSide . "LEFT") (line . 11)
                  (subjectType . "LINE")
                  (comments (nodes ((id . "c1") (body . "hi") (bodyHTML . "<p>hi</p>") (author (login . "me"))
                                    (createdAt . "2026-07-16T10:00:00Z")
                                    (diffHunk . "@@ -11 +10,0 @@\n-old 11")))))))
    (dolist (selected '(nil ("x")))
      (with-temp-buffer
        (pr-review-mode)
        (setq pr-review--pr-info '((headRefOid . "head"))
              pr-review--selected-commits selected
              pr-review--selected-commit-head (and selected "head"))
        (pr-review-outdated-prepare (list thread) "head")
        (let ((inhibit-read-only t))
          (magit-insert-section (pr-review--root-section)
            (pr-review--insert-review-thread-section
             (car (let-alist thread .comments.nodes)) thread)))
        (let* ((link (car pr-review--in-diff-review-thread-links))
               (placement (car link)))
          (if selected
              (progn
                (should-not (pr-review-placement-line placement))
                (should (string-search "on line 11 of the PR's base" (nth 1 link))))
            (should (equal (pr-review-placement-side placement) "LEFT"))
            (should (= (pr-review-placement-line placement) 11))))
        ;; the thread itself says the same either way
        (goto-char (point-min))
        (should (search-forward "a.txt:11" nil t))))))

;;; Adding lines to the diff

(defun pr-review-tests--expand (diff ranges &optional context)
  "Expand DIFF for RANGES of a.txt and b.txt, of 40 lines, with CONTEXT."
  (pr-review-expand-diff diff ranges
                         (lambda (path)
                           (when (member path '("a.txt" "b.txt"))
                             (mapcar (lambda (i) (format "line %d" i))
                                     (number-sequence 1 40))))
                         context))

(defun pr-review-tests--headers (diff)
  "Return the headers of the hunks in DIFF, shortened."
  (mapcar (lambda (line) (replace-regexp-in-string " @@\\( (not.*\\)?" (lambda (m) (if (string-suffix-p "@@" m) "" " new")) line))
          (seq-filter (lambda (line) (string-prefix-p "@@" line)) (split-string diff "\n"))))

(ert-deftest pr-review-expand-test-ranges ()
  (cl-flet ((headers (&rest args)
              (pr-review-tests--headers
               (apply #'pr-review-tests--expand pr-review-tests--diff args))))
    (let ((real '("@@ -10,4 +10,2" "@@ -31,2 +29,3" "@@ -1 +1")))
      ;; the hunks have right-side lines 10-11 and 29-31
      (should (equal (headers nil 4) real))
      ;; in the diff, not in the file, not in the diff's files, or not known
      (should (equal (headers '(("a.txt" 10 10) ("a.txt" 41 50) ("c.txt" 1 1)
                                ("new-name.txt" 1 1))
                              4)
                     real))
      ;; before, between, and after hunks; left is ahead after deleted lines
      (should (equal (headers '(("a.txt" 2 2) ("a.txt" 20 20) ("a.txt" 40 40)) 2)
                     '("@@ -1,4 +1,4 new" "@@ -10,4 +10,2" "@@ -20,5 +18,5 new"
                       "@@ -31,2 +29,3" "@@ -39,3 +38,3 new" "@@ -1 +1")))
      ;; stop at hunks, and merge
      (should (equal (headers '(("a.txt" 28 28) ("a.txt" 9 9) ("a.txt" 24 24)) 4)
                     '("@@ -5,5 +5,5 new" "@@ -10,4 +10,2" "@@ -22,9 +20,9 new"
                       "@@ -31,2 +29,3" "@@ -1 +1")))
      ;; a range over a hunk, without context; in the last hunk of a file
      (should (equal (headers '(("a.txt" 8 14) ("b.txt" 3 4)))
                     '("@@ -8,2 +8,2 new" "@@ -10,4 +10,2" "@@ -14,3 +12,3 new"
                       "@@ -31,2 +29,3" "@@ -1 +1" "@@ -3,2 +3,2 new"))))))

(ert-deftest pr-review-expand-test-text ()
  ;; contents of hunks that look like something else, and the end of the diff
  (let ((diff "diff --git a.txt a.txt\n--- a.txt\n+++ a.txt\n@@ -5,2 +5,2 @@ f\n-diff --git x x\n--- b.txt\n+++ b.txt\n+@@ -1 +1 @@\n"))
    (should (equal (substring-no-properties
                    (pr-review-tests--expand diff '(("a.txt" 8 8)) 1))
                   (concat diff "@@ -7,3 +7,3 @@ (not part of the PR's changes)\n line 7\n line 8\n line 9\n")))
    (should (eq (pr-review-tests--expand diff '(("b.txt" 8 8)) 1) diff))))

(ert-deftest pr-review-expand-test-draw ()
  (with-temp-buffer
    (pr-review-tests--draw '(("twenty" "a.txt" "RIGHT" 20) ("nine" "a.txt" "RIGHT" 9))
                           (pr-review-tests--expand pr-review-tests--diff
                                                    '(("a.txt" 20 20) ("a.txt" 9 9)) 1))
    (should (equal (seq-take (seq-drop (pr-review-tests--shown) 2) 14)
                   '(" line 8" " line 9" "> nine" "@@ -10,4 +10,2 @@" " line 10" "-old 11"
                     " line 12" "-old 13" "@@ -21,3 +19,3 @@ (not part of the PR's changes)"
                     " line 19" " line 20" "> twenty" " line 21" "@@ -31,2 +29,3 @@")))
    (cl-flet ((at (regexp) (goto-char pr-review--diff-begin-point)
                (re-search-forward regexp) (forward-line 0) (point)))
      ;; numbers on both sides, and going to the file
      (at "^ line 20")
      (should (equal (alist-get 'line (get-text-property (point) 'pr-review-diff-line-left)) 22))
      (should (equal (pr-review--file-line-at-point) '("a.txt" . 20)))
      ;; no comments, whether on the line or in a region with it
      (should-error (pr-review-add-pending-review-thread) :type 'user-error)
      (should-not (progn (at "^ line 10") (pr-review--expanded-lines-p)))
      (let ((transient-mark-mode t))
        (pcase-dolist (`(,from ,to ,expected)
                       '(("^ line 10" "^-old 13" nil) ("^ line 10" "^ line 20" t)
                         ("^ line 9" "^-old 11" t) ("^ line 10" "^ line 30" t)))
          (let ((from (at from)))
            (at to)
            (goto-char (line-end-position))
            (set-mark from)
            (activate-mark)
            (should (eq (and (pr-review--expanded-lines-p) t) expected))
            (when expected
              (should-error (pr-review-add-pending-review-thread) :type 'user-error))
            (deactivate-mark)))))))

;;; Excerpts of the original diff

(ert-deftest pr-review-test-diff-hunk-excerpt ()
  (let ((pr-review-diff-hunk-limit 2)
        (hunk "@@ -10,6 +20,6 @@ context\n a\n-b\n-c\n+d\n+e\n f\n g"))
    (cl-flet ((excerpt (side start)
                (string-join (pr-review--diff-hunk-excerpt hunk side start) "|")))
      (should (equal (excerpt "RIGHT" nil) " f| g"))
      ;; short ranges
      (should (equal (excerpt "RIGHT" 24) " f| g"))
      (should (equal (excerpt "RIGHT" 23) " f| g"))
      ;; long ones
      (should (equal (excerpt "RIGHT" 22) "+e| f| g"))
      (should (equal (excerpt "RIGHT" 21) "+d|+e| f| g"))
      (should (equal (excerpt "RIGHT" 20) " a|-b|-c|+d|+e| f| g"))
      (should (equal (excerpt "LEFT" 12) "-c|+d|+e| f| g"))
      (should (equal (excerpt "LEFT" 11) "-b|-c|+d|+e| f| g"))
      (should (equal (excerpt "LEFT" 13) " f| g"))
      ;; starting before the hunk, or not in it at all
      (should (equal (excerpt "RIGHT" 5) " a|-b|-c|+d|+e| f| g"))
      (should (equal (excerpt "RIGHT" 99) " f| g")))
    ;; short or odd hunks
    (should (equal (pr-review--diff-hunk-excerpt "@@ -1 +1 @@" "RIGHT" 1) '("@@ -1 +1 @@")))
    (should (equal (pr-review--diff-hunk-excerpt "" "RIGHT" 1) '("")))))

(ert-deftest pr-review-test-diff-hunk-right-lines ()
  (should (equal (pr-review--diff-hunk-right-lines
                  "@@ -10,6 +20,6 @@ context\n a\n-b\n-c\n+d\n f\n\\ No newline\n-g")
                 '(20 20 21 21 21 22 23 23)))
  (should (equal (pr-review--diff-hunk-right-lines "@@ -1 +1 @@\n+a") '(1 1)))
  (should-not (pr-review--diff-hunk-right-lines "")))

(ert-deftest pr-review-test-view-original-file ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (pr-review-mode)
      (setq pr-review--char-pixel-width 1)
      (let ((inhibit-read-only t)
            (pr-review-diff-hunk-limit 5)
            (thread '((id . "T") (path . "dir/a.txt") (diffSide . "RIGHT")
                      (originalLine . 12) (isOutdated . t)
                      (comments (nodes ((id . "C") (body . "hi") (bodyHTML . "hi")
                                        (createdAt . "2026-01-01T00:00:00Z")
                                        (author (login . "bob"))
                                        (originalCommit (oid . "abcdef0123456789")))))))
            (top '((diffHunk . "@@ -9,4 +9,4 @@\n line 9\n line 10\n-old\n+line 11\n line 12")))
            fetched)
        (cl-letf (((symbol-function 'pr-review-outdated--fetch-files) #'ignore))
          (pr-review-outdated-prepare (list thread) "head"))
        (magit-insert-section (pr-review--root-section)
          (pr-review--insert-review-thread-section top thread))
        (cl-letf (((symbol-function 'pr-review--fetch-file)
                   (lambda (path commit)
                     (setq fetched (list path commit))
                     (pr-review-tests--lines '(1 . 20))))
                  (pr-buffer (current-buffer)))
          (pcase-dolist (`(,regexp . ,line) '((" line 9$" . 9) ("-old$" . 11)
                                              ("\\+line 11$" . 11) (" line 12$" . 12)))
            (goto-char (point-min))
            (re-search-forward regexp)
            (call-interactively #'pr-review-view-file)
            (set-buffer (window-buffer))
            (let ((file buffer-file-name))
              (unwind-protect
                  (progn
                    (should (equal fetched '("dir/a.txt" "abcdef0123456789")))
                    (should (string-match-p "/abcdef012~.*~a\\.txt\\'" file))
                    (should (= (line-number-at-pos) line)))
                (kill-buffer)
                (delete-file file)))
            (select-window (get-buffer-window pr-buffer))))
        ;; the borders of the hunk work too, but not the lines around them
        (goto-char (point-min))
        (cl-flet ((line-here () (nth 2 (get-text-property (line-beginning-position)
                                                          'pr-review-original-line))))
          (re-search-forward " line 9$")
          (forward-line -1)
          (should (equal (line-here) 9))
          (forward-line -1)
          (should-not (line-here))
          (re-search-forward " line 12$")
          (forward-line)
          (should (equal (line-here) 12))
          (forward-line)
          (should-not (line-here)))
        ;; comments on the whole file have no hunk
        (save-excursion
          (goto-char (point-max))
          (let ((start (point)))
            (magit-insert-section (pr-review--root-section)
              (pr-review--insert-review-thread-section '((diffHunk . "")) thread))
            (goto-char start)
            (let ((lines 0))
              (while (not (eobp))
                (when (get-text-property (point) 'pr-review-original-line)
                  (setq lines (1+ lines))
                  (should (equal (get-text-property (point) 'pr-review-original-line)
                                 '("abcdef0123456789" "dir/a.txt" nil))))
                (forward-line))
              (should (>= lines 2)))))
        ;; not available: say why, and stay
        (goto-char (point-min))
        (re-search-forward "-old$")
        (pcase-dolist (`(,payload . ,message)
                       '(("Not Found" . "dir/a.txt is not in commit abcdef012; it may have been renamed")
                         ("No commit found for the ref" . "Commit abcdef012 is no longer available")))
          (cl-letf (((symbol-function 'pr-review--fetch-file)
                     (lambda (&rest _)
                       (signal 'ghub-http-error (list 404 "Not found" "url" payload)))))
            (let ((position (point)))
              (should (equal (cadr (should-error (call-interactively #'pr-review-view-file)
                                                 :type 'user-error))
                             message))
              (should (= (point) position)))))))))

;;; The list of commits

(ert-deftest pr-review-test-diff-stats ()
  (should (equal (pr-review--diff-stats nil) '(0 0 0)))
  (should (equal (pr-review--diff-stats
                  (concat "diff --git a.txt a.txt\n--- a.txt\n+++ a.txt\n"
                          "@@ -1,3 +1,3 @@\n one\n--- two\n+++ two\n+three\n-four\n"
                          "@@ -9 +9,2 @@\n nine\n+ten\n"
                          "diff --git b.png b.png\nBinary files b.png and b.png differ\n"
                          "diff --git c.txt c.txt\n--- c.txt\n+++ /dev/null\n"
                          "@@ -1 +0,0 @@\n-one\n"))
                 '(3 3 3))))

;; the commits are aaa1, bbb1, and ccc1
(ert-deftest pr-review-test-select-commit-at ()
  (with-temp-buffer
    (pr-review-mode)
    (setq pr-review--pr-info
          '((baseRefOid . "base") (headRefOid . "ccc1")
            (commits (nodes ((commit (oid . "aaa1") (abbreviatedOid . "aaa")))
                            ((commit (oid . "bbb1") (abbreviatedOid . "bbb")))
                            ((commit (oid . "ccc1") (abbreviatedOid . "ccc")))))))
    (let (answer (asked 0))
      (cl-letf (((symbol-function 'pr-review--refresh-internal) #'ignore)
                ((symbol-function 'y-or-n-p)
                 (lambda (_) (setq asked (1+ asked)) answer)))
        (cl-flet ((state () (list pr-review--selected-commits
                                  (pr-review--current-commit-base)
                                  (pr-review--current-commit-head))))
          (setq answer t)
          (pr-review--select-commit-at "bbb1")
          (should (equal (state) '(("bbb1" "ccc1") "aaa1" "ccc1")))
          ;; a refresh by some other command keeps the selection
          (pr-review-refresh)
          (should (equal (car (state)) '("bbb1" "ccc1")))
          ;; but one by the user does not
          (call-interactively #'pr-review-refresh)
          (should (equal (state) '(nil "base" "ccc1")))
          (setq answer nil)
          (pr-review--select-commit-at "bbb1")
          (should (equal (state) '(("bbb1") "aaa1" "bbb1")))
          (pr-review--select-commit-at "aaa1")
          (should (equal (state) '(("aaa1") "base" "aaa1")))
          ;; from the first one on is everything
          (setq answer t)
          (pr-review--select-commit-at "aaa1")
          (should (equal (state) '(nil "base" "ccc1")))
          ;; nothing to ask about the last one
          (setq asked 0)
          (pr-review--select-commit-at "ccc1")
          (should (equal (state) '(("ccc1") "bbb1" "ccc1")))
          (should (= asked 0))
          (should-error (pr-review--select-commit-at "zzz") :type 'user-error))))))

(ert-deftest pr-review-test-commit-line-is-button ()
  (with-temp-buffer
    (magit-section-mode)
    (let ((inhibit-read-only t)
          selected)
      (magit-insert-section (magit-section)
        (pr-review--insert-commit-section
         '(("aaa" "aaa1" "One" "2026-07-16T10:00:00Z" "2026-07-18T10:00:00Z")
           ("bbb" "bbb1" "Two" "2026-07-16T10:00:00Z"))))
      (cl-letf (((symbol-function 'pr-review--select-commit-at)
                 (lambda (oid) (setq selected oid))))
        (goto-char (point-min))
        (search-forward "* bbb")
        (dolist (pos (number-sequence (line-beginning-position) (line-end-position)))
          (setq selected nil)
          (goto-char pos)
          (push-button)
          (should (equal selected "bbb1"))
          ;; it does not look like a button
          (should (get-text-property pos 'face)))
        (goto-char (point-min))
        (should-not (button-at (point)))))))

;; mid-year, so that the time zone does not matter for the year
(ert-deftest pr-review-test-commit-date-year ()
  (let ((year (format-time-string "%Y")))
    (should-not (string-search year (pr-review--format-commit-date
                                     (concat year "-06-15T10:00:00Z"))))
    (should (string-search ", 2001, " (pr-review--format-commit-date
                                       "2001-06-15T10:00:00Z")))))

(ert-deftest pr-review-test-commit-dates ()
  (cl-letf (((symbol-function 'pr-review--format-commit-date) #'identity))
    (with-temp-buffer
      (magit-section-mode)
      (let ((inhibit-read-only t))
        (magit-insert-section (magit-section)
          (pr-review--insert-commit-section
           '(("aaa" "aaa1" "Short" "2026-07-16T10:00:00Z" "2026-07-16T10:00:59Z")
             ("bbb" "bbb1" "A longer title" "2026-07-16T10:00:00Z" "2026-07-18T11:00:00Z")
             ("ccc" "ccc1" "No date"))
           "(a note)")))
      (let ((text (buffer-substring-no-properties (point-min) (point-max))))
        (should (string-search "Total 3 commits (a note)\n" text))
        (should (string-search "* aaa Short           2026-07-16T10:00:00Z\n" text))
        (should (string-search (concat "* bbb A longer title  2026-07-16T10:00:00Z"
                                       "  (rewritten 2026-07-18T11:00:00Z)\n")
                               text))
        (should (string-search "* ccc No date\n" text))))))

;;; Going from a file to the diff

(ert-deftest pr-review-goto-test-nearest-line ()
  (with-temp-buffer
    (pr-review-tests--draw '(("twenty" "a.txt" "RIGHT" 20)))
    (let ((go (lambda (path line &optional deleted)
                (let ((result (pr-review--goto-nearest-line
                               (pr-review--find-diff-file-section path) line deleted)))
                  (list result (buffer-substring-no-properties
                                (point) (line-end-position)))))))
      (should (equal (funcall go "a.txt" 10) '(10 " line 10")))
      (should (equal (funcall go "a.txt" 30) '(30 "+new 30")))
      ;; not in the diff: the nearest one, before or after
      (should (equal (funcall go "a.txt" 1) '(10 " line 10")))
      (should (equal (funcall go "a.txt" 15) '(11 " line 12")))
      (should (equal (funcall go "a.txt" 25) '(29 " line 30")))
      (should (equal (funcall go "a.txt" 99) '(31 " line 31")))
      ;; deletions
      (should (equal (funcall go "a.txt" 10 t) '(deleted "-old 11")))
      (should (equal (funcall go "a.txt" 11 t) '(deleted "-old 13")))
      (should (equal (funcall go "a.txt" 30 t) '(30 "+new 30")))
      (should (equal (funcall go "b.txt" 1 t) '(deleted "-old")))
      ;; no lines at all
      (should (equal (car (funcall go "new-name.txt" 5)) nil))
      (should (looking-at-p ".*new-name.txt")))))

(ert-deftest pr-review-goto-test-nearby-deletions ()
  "Each block of deleted lines has its own place, even if they are close."
  (with-temp-buffer
    (pr-review-tests--draw nil "\
diff --git a.txt a.txt
index 111..222 100644
--- a.txt
+++ a.txt
@@ -1,9 +1,4 @@
-line 1
 line 2
-line 3
 line 4
-line 5
-line 6
-line 7
 line 8
-line 9
+line 9 changed
")
    (dolist (case '((1 . "-line 1") (2 . "-line 5") (3 . "-line 9")))
      (pr-review--goto-nearest-line
       (pr-review--find-diff-file-section "a.txt") (car case) t)
      (should (equal (buffer-substring-no-properties (point) (line-end-position))
                     (cdr case))))))

(ert-deftest pr-review-goto-test-find-buffer ()
  (let (buffers)
    (cl-flet ((make (name repo head branch)
                (let ((buffer (generate-new-buffer name)))
                  (push buffer buffers)
                  (with-current-buffer buffer
                    (pr-review-tests--draw nil)
                    (setq pr-review--pr-path (list "owner" repo 1)
                          pr-review--pr-info `((headRefOid . ,head)
                                               (headRefName . ,branch))))
                  buffer)))
      (unwind-protect
          (let ((other-repo (make "other-repo" "other" "zzz" "mine"))
                (recent (make "recent" "repo" "aaa" "x"))
                (branch (make "branch" "repo" "bbb" "mine"))
                (exact (make "exact" "renamed" "ccc" "y")))
            (cl-letf* ((head "ccc")
                       (current-branch "mine")
                       ((symbol-function 'magit-rev-parse) (lambda (&rest _) head))
                       ((symbol-function 'magit-get-current-branch) (lambda () current-branch))
                       ((symbol-function 'magit-git-lines)
                        (lambda (&rest _)
                          (list "origin\tgit@github.com:me/repo.git (fetch)"
                                "up\thttps://github.com/owner/repo (fetch)")))
                       ((symbol-function 'buffer-list)
                        (lambda (&rest _) (list other-repo recent branch exact))))
              (should (equal (pr-review--find-buffer-for-file "a.txt") (cons exact t)))
              (setq head "ddd")
              (should (equal (pr-review--find-buffer-for-file "a.txt") (cons branch nil)))
              (setq current-branch nil)  ;; detached
              (should (equal (pr-review--find-buffer-for-file "a.txt") (cons recent nil)))
              (should-not (pr-review--find-buffer-for-file "not-changed.txt"))))
        (mapc (lambda (buffer)
                (with-current-buffer buffer
                  (let ((kill-buffer-query-functions nil))
                    (kill-buffer buffer))))
              buffers)))))

(ert-deftest pr-review-goto-test-file-line-at-point ()
  (with-temp-buffer
    (pr-review-tests--draw '(("ten" "a.txt" "RIGHT" 10)
                             ("ten-b" "a.txt" "RIGHT" 10)
                             ("twenty" "a.txt" "RIGHT" 20)
                             ("whole" "a.txt" nil nil)))
    (pcase-dolist (`(,regexp . ,expected)
                   '(("^ line 10" "a.txt" . 10)
                     ("^\\+new 30" "a.txt" . 30)
                     ("^-old 11" "a.txt" . 11)  ; next line
                     ("^-old 13" "a.txt" . 11)  ; none after it in the hunk
                     ("^@@ -31" "a.txt" . 29)
                     ("^> ten " "a.txt" . 10)
                     ("^> ten-b " "a.txt" . 10)
                     ("^\\[line 20" "a.txt" . 20)
                     ("^> twenty " "a.txt" . 20)
                     ("^> whole " "a.txt")
                     ("^-old$" "b.txt" . 1)
                     ("^.*new-name.txt" "new-name.txt")))
      (goto-char pr-review--diff-begin-point)
      (re-search-forward regexp)
      (should (equal (cons regexp (pr-review--file-line-at-point))
                     (cons regexp expected))))
    (goto-char (point-min))
    (should-not (pr-review--file-line-at-point))))

(ert-deftest pr-review-goto-test-xref-history ()
  (let* ((history (cons nil nil))
         (xref-history-storage (lambda (&optional new) (if new (setq history new) history)))
         (directory (make-temp-file "pr-review-test" t))
         (file (expand-file-name "a.txt" directory))
         (pr-review-checkout-directory directory)
         (buffer (generate-new-buffer "pr"))
         (kill-buffer-query-functions nil)
         file-buffer)
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (write-region (pr-review-tests--lines '(1 . 40)) nil file nil 'silent)
          (switch-to-buffer buffer)
          (pr-review-tests--draw nil)
          (setq pr-review--pr-path '("owner" "repo" 1)
                pr-review--pr-info '((headRefOid . "aaa")))
          (cl-letf (((symbol-function 'magit-rev-parse) (lambda (&rest _) "aaa"))
                    ((symbol-function 'magit-get-current-branch) #'ignore)
                    ((symbol-function 'magit-git-lines) #'ignore)
                    ((symbol-function 'magit-toplevel) (lambda (&rest _) directory)))
            (let ((back (lambda (from-buffer position)
                          (should (= (length (car history)) 1))
                          (xref-go-back)
                          (should (eq (current-buffer) from-buffer))
                          (should (= (point) position))
                          (should-not (car history)))))
              ;; one window
              (goto-char 3)
              (should (pr-review--jump (lambda () (goto-char pr-review--diff-begin-point))))
              (funcall back buffer 3)
              ;; failed jump, with point not moved
              (should-not (pr-review--jump #'ignore))
              (should-not (car history))
              ;; to a file's section
              (pr-review-goto-file "b.txt")
              (funcall back buffer 3)
              ;; another window is moved instead
              (let ((window (split-window)))
                (should (pr-review--jump (lambda () (goto-char pr-review--diff-begin-point))))
                (should (= (window-point window) pr-review--diff-begin-point))
                (should (= (point) 3))
                (should-not (car history))
                (delete-window window))
              ;; to the file
              (goto-char pr-review--diff-begin-point)
              (re-search-forward "^ line 30")
              (let ((position (point)))
                (pr-review-goto-line-in-file)
                (setq file-buffer (current-buffer))
                (should (equal buffer-file-name file))
                (should (= (line-number-at-pos) 29))
                (funcall back buffer position))
              ;; to the diff
              (delete-other-windows)
              (switch-to-buffer file-buffer)
              (goto-char 5)
              (pr-review-goto-line-in-diff)
              (should (eq (current-buffer) buffer))
              (funcall back file-buffer 5)
              ;; commands that fail before moving
              (switch-to-buffer buffer)
              (goto-char 3)
              (should-error (pr-review-goto-line-in-file) :type 'user-error)
              (should-not (car history)))))
      (when file-buffer
        (kill-buffer file-buffer))
      (kill-buffer buffer)
      (delete-directory directory t))))

(provide 'pr-review-outdated-tests)
;;; pr-review-outdated-tests.el ends here
