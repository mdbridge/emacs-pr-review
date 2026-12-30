;;; pr-review-outdated.el --- Work out where review threads go in the current diff  -*- lexical-binding: t; -*-

;; Keywords: tools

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

;; GitHub usually gives no current line for outdated review threads.
;; This file works one out, by comparing the version of the file that was
;; commented on with the version at the head of the PR.
;;
;; Call `pr-review-outdated-prepare' after fetching a PR and before
;; drawing it, then `pr-review-outdated-lookup' for each thread.  All
;; state is local to the PR's buffer.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'let-alist)
(require 'pr-review-common)
(require 'pr-review-api)

(cl-defstruct pr-review-placement
  "Where a review thread belongs.
This is a position in the file, which may not be shown in the diff."
  (path nil :documentation "File name.")
  (side nil :documentation "\"LEFT\" or \"RIGHT\", or nil if LINE is nil.")
  (line nil :documentation "Line number the thread goes right after.
0 means just before the first line of the file.  Nil means the file as a
whole, or that we do not know where.")
  (label "" :documentation "What we saw, for the user to read; may be empty."))

(defconst pr-review-outdated--fetch-batch-size 20
  "Maximum number of file versions to fetch in one request.")

(defvar-local pr-review-outdated--placements nil
  "Hash table from thread id to `pr-review-placement'.")

(defvar-local pr-review-outdated--files nil
  "Hash table from (COMMIT . PATH) to a fetched file version.
The value is the file's text, nil if there is no such file, or the symbol
`unreadable'.  Files at a given commit never change, so this is kept when
the PR is refreshed.")

(defvar-local pr-review-outdated--head nil
  "Commit that the RIGHT side of the placements refers to.")

(defvar pr-review-outdated--hunks-cache nil
  "List of (OLD NEW HUNKS), bound while computing placements.")

;;; Fetching

(defun pr-review-outdated--store-large-file (key)
  "Fetch the file version for KEY, a (COMMIT . PATH), in a request of its own.
Store it in `pr-review-outdated--files', unless that fails.  This is for
files over 512000 bytes, which GraphQL does not return in full."
  (condition-case err
      (puthash key
               (or (pr-review--fetch-file (cdr key) (car key)) 'unreadable)
               pr-review-outdated--files)
    (error (message "Failed to fetch %s for review threads: %s"
                    (cdr key) (error-message-string err)))))

(defun pr-review-outdated--fetch-batch (keys)
  "Fetch file versions for KEYS, a short list of (COMMIT . PATH).
Store the results in `pr-review-outdated--files'."
  (let* ((names (seq-map-indexed (lambda (_key i) (format "f%d" i)) keys))
         (query (concat
                 "query($owner: String!, $name: String!"
                 (mapconcat (lambda (name) (format ", $%s: String!" name)) names "")
                 ") { repository(owner: $owner, name: $name) {"
                 (mapconcat
                  (lambda (name)
                    (format " %s: object(expression: $%s) { __typename ... on Blob { text isTruncated } }"
                            name name))
                  names "")
                 " } }"))
         (variables `((owner . ,(car pr-review--pr-path))
                      (name . ,(cadr pr-review--pr-path))
                      ,@(cl-mapcar (lambda (name key)
                                     (cons (intern name) (concat (car key) ":" (cdr key))))
                                   names keys)))
         (repository (alist-get 'repository
                                (pr-review--execute-graphql-raw query variables))))
    (unless repository
      (error "No data returned for repository"))
    (cl-mapc (lambda (name key)
               (let-alist (alist-get (intern name) repository)
                 (if (and (stringp .text) (eq t .isTruncated))
                     (pr-review-outdated--store-large-file key)
                   (puthash key
                            (cond ((stringp .text) .text)
                                  (.__typename 'unreadable))
                            pr-review-outdated--files))))
             names keys)))

(defun pr-review-outdated--fetch-files (keys)
  "Fetch the file versions for KEYS that we do not have yet.
KEYS is a list of (COMMIT . PATH).  Versions that fail to be fetched are
not stored, so that they will be tried again next time."
  (let ((missing (seq-remove (lambda (key)
                               (not (eq 'none (gethash key pr-review-outdated--files 'none))))
                             (delete-dups (copy-sequence keys)))))
    (when missing
      (message "Fetching %d file versions for outdated threads..." (length missing)))
    (dolist (batch (seq-partition missing pr-review-outdated--fetch-batch-size))
      (condition-case err
          (pr-review-outdated--fetch-batch batch)
        (error (message "Failed to fetch files for outdated threads: %s"
                        (error-message-string err)))))))

;;; Following a line from one version of a file to another

(defun pr-review-outdated--diff-hunks (old new)
  "Return the changes from text OLD to text NEW, in order.
Each is a list (OLD-START OLD-COUNT NEW-START NEW-COUNT), as in the hunk
headers of a diff with no context lines.  In particular, if a count is 0,
the corresponding start is the line before the change."
  (let ((dir (make-temp-file "pr-review-" t))
        (coding-system-for-write 'utf-8-unix)
        (coding-system-for-read 'utf-8-unix)
        hunks)
    (unwind-protect
        (with-temp-buffer
          ;; the inherited directory may be remote, or gone
          (setq default-directory (file-name-as-directory dir))
          (write-region old nil "old" nil 'silent)
          (write-region new nil "new" nil 'silent)
          (let ((status (call-process "git" nil '(t nil) nil
                                      ;; do not depend on the user's settings
                                      "-c" "core.autocrlf=false"
                                      "diff" "--no-index" "--no-ext-diff" "--no-textconv"
                                      "--no-color" "--text" "--histogram"
                                      "--unified=0" "--inter-hunk-context=0"
                                      "--" "old" "new")))
            (unless (memq status '(0 1))
              (error "Command git diff failed: %s" status)))
          (goto-char (point-min))
          (while (re-search-forward
                  (rx line-start "@@ -" (group (+ digit)) (? "," (group (+ digit)))
                      " +" (group (+ digit)) (? "," (group (+ digit))) " @@")
                  nil t)
            (push (mapcar (lambda (i)
                            (if-let* ((str (match-string i)))
                                (string-to-number str)
                              1))
                          '(1 2 3 4))
                  hunks))
          (nreverse hunks))
      (delete-directory dir t))))

(defun pr-review-outdated--diff-hunks-cached (old new)
  "Same as `pr-review-outdated--diff-hunks' for OLD and NEW, but cached."
  (let ((entry (seq-find (lambda (entry)
                           (and (eq old (car entry)) (eq new (cadr entry))))
                         pr-review-outdated--hunks-cache)))
    (unless entry
      (setq entry (list old new (pr-review-outdated--diff-hunks old new)))
      (push entry pr-review-outdated--hunks-cache))
    (nth 2 entry)))

(defun pr-review-outdated--split-lines (text)
  "Return the lines of TEXT, without a last empty one."
  (let ((lines (split-string text "\n")))
    (if (equal (car (last lines)) "")
        (butlast lines)
      lines)))

(defun pr-review-outdated--map-line (old new line &optional _start-line)
  "Find where LINE of text OLD went in text NEW.
Return (NEW-LINE . LABEL), as in `pr-review-placement'.  If no matching
line is found, NEW-LINE is the last line before where it would be.
_START-LINE is the first line of a multi-line comment; it is not used yet."
  (if (not (and line (<= 1 line (length (pr-review-outdated--split-lines old)))))
      (cons nil "original line not found")
    (let ((hunks (pr-review-outdated--diff-hunks-cached old new))
          (shift 0)
          result)
      (while (and hunks (not result))
        (pcase-let ((`(,old-start ,old-count ,new-start ,new-count) (pop hunks)))
          (cond
           ;; the change is below LINE; if OLD-COUNT is 0, it is after OLD-START
           ((if (zerop old-count) (<= line old-start) (< line old-start))
            (setq hunks nil))
           ((< line (+ old-start old-count))
            (setq result
                  (if (zerop new-count)
                      (cons new-start "no match; code here was removed")
                    (cons (+ new-start new-count -1)
                          "no match; code here was rewritten"))))
           (t
            (setq shift (+ shift (- new-count old-count)))))))
      (or result
          (cons (+ line shift) "same line")))))

;;; Placements

(defun pr-review-outdated--thread-commit (thread)
  "Return the commit that THREAD was originally made on, or nil."
  (let-alist (car (let-alist thread .comments.nodes))
    .originalCommit.oid))

(defun pr-review-outdated--needs-files-p (thread)
  "Return non-nil if placing THREAD needs the contents of its file."
  (let-alist thread
    (and (eq t .isOutdated)
         (not (equal .subjectType "FILE"))
         (not (equal .diffSide "LEFT")))))

(defun pr-review-outdated--place-thread (thread)
  "Return the `pr-review-placement' for THREAD.
All needed files must have been fetched already."
  (let-alist thread
    (cl-flet ((place (side line label)
                (make-pr-review-placement
                 :path .path :side (and line side) :line line :label label)))
      (cond
       ;; GitHub gives a side and line for these too, but they mean nothing
       ((equal .subjectType "FILE")
        (place nil nil "comment on whole file"))
       ((not (eq t .isOutdated))
        (place .diffSide .line ""))
       ((equal .diffSide "LEFT")
        (if .line
            (place "LEFT" .line "GitHub's line")
          (place nil nil "left side not handled yet")))
       (t
        (let* ((commit (pr-review-outdated--thread-commit thread))
               (old (and commit
                         (gethash (cons commit .path) pr-review-outdated--files 'unreadable)))
               (new (gethash (cons pr-review-outdated--head .path)
                             pr-review-outdated--files 'unreadable)))
          (cond
           ((null new) (place nil nil "file deleted or renamed"))
           ((null old) (place nil nil "original version not available"))
           ((not (and (stringp old) (stringp new)))
            (place nil nil "file not readable"))
           (t
            (condition-case nil
                (pcase-let ((`(,line . ,label)
                             (pr-review-outdated--map-line old new .originalLine)))
                  (place "RIGHT" line label))
              (error (place nil nil "could not compare versions")))))))))))

(defun pr-review-outdated-prepare (threads head &optional paths)
  "Work out the placements of THREADS, for use while drawing the PR.
THREADS are all the review threads of the PR, and HEAD is its head commit.
Fetch any file versions needed that we do not have yet.  Also fetch the
files at HEAD that are in PATHS and have threads, even if they are not
needed for the placements, for `pr-review-outdated-file-lines'.  Must be
called in the PR's buffer, each time the PR is fetched."
  (unless pr-review-outdated--files
    (setq pr-review-outdated--files (make-hash-table :test 'equal)))
  (setq pr-review-outdated--placements (make-hash-table :test 'equal)
        pr-review-outdated--head head)
  (let (keys)
    (dolist (thread threads)
      (when (member (alist-get 'path thread) paths)
        (push (cons head (alist-get 'path thread)) keys))
      (when (pr-review-outdated--needs-files-p thread)
        (let ((path (alist-get 'path thread)))
          (push (cons head path) keys)
          (when-let* ((commit (pr-review-outdated--thread-commit thread)))
            (push (cons commit path) keys)))))
    (pr-review-outdated--fetch-files (nreverse keys)))
  (let ((pr-review-outdated--hunks-cache nil))
    (dolist (thread threads)
      (puthash (alist-get 'id thread)
               (pr-review-outdated--place-thread thread)
               pr-review-outdated--placements))))

(defun pr-review-outdated-lookup (thread-id)
  "Return the `pr-review-placement' for the thread with THREAD-ID.
`pr-review-outdated-prepare' must have been called in this buffer."
  (gethash thread-id pr-review-outdated--placements))

(defun pr-review-outdated-status (thread placement)
  "Return text saying how THREAD's PLACEMENT was found; may be empty.
For example, \"ADJUSTED (same line)\".  ADJUSTED means that the thread is
outdated and that we worked out its line; other outdated threads are
OUTDATED."
  (let-alist thread
    (let ((line (pr-review-placement-line placement))
          (label (pr-review-placement-label placement)))
      (string-join
       (delq nil (list (cond
                        ((not (eq t .isOutdated)) nil)
                        ;; otherwise, any line is just what GitHub gave
                        ((and line (pr-review-outdated--needs-files-p thread)) "ADJUSTED")
                        (t "OUTDATED"))
                       (unless (string-empty-p label)
                         (format "(%s)" label))))
       " "))))

(defun pr-review-outdated-file-lines (path)
  "Return the lines of PATH in the head of the PR, or nil if not known."
  (let ((text (and pr-review-outdated--files
                   (gethash (cons pr-review-outdated--head path)
                            pr-review-outdated--files))))
    (when (stringp text)
      (pr-review-outdated--split-lines text))))

(defun pr-review-outdated-line-text (placement)
  "Return the text of the line that PLACEMENT refers to, or nil if not known."
  (when-let* (((equal (pr-review-placement-side placement) "RIGHT"))
              (line (nth (1- (pr-review-placement-line placement))
                         (pr-review-outdated-file-lines
                          (pr-review-placement-path placement)))))
    (string-trim-right line "\r")))

(provide 'pr-review-outdated)
;;; pr-review-outdated.el ends here
