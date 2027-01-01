;;; pr-review-comment-line.el --- Find where GitHub accepts a comment on a line  -*- lexical-binding: t; -*-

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

;; GitHub only accepts comments on lines that are in the full diff of the PR,
;; i.e., from its base to the commit commented on.  One comment on any other
;; line makes it refuse the whole review.  When only some commits are
;; selected, the diff shown is another one: it can have lines that are not in
;; the full diff, and its left side is not the base of the PR, so that the
;; line numbers there are different.
;;
;; This file finds the corresponding line of the full diff, or says that
;; there is none.  It compares the hashes of the file versions given in the
;; diffs, so that a wrong line is never returned, even if, e.g., the base
;; branch was merged into the PR.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(cl-defstruct pr-review-comment-line--file
  "The part of a diff that is about one file."
  (path nil :documentation "File name; the new one for renames.")
  (old-path nil :documentation "The name on the left side.")
  (left-hash nil :documentation "Abbreviated hash of the left version, or nil.")
  (right-hash nil :documentation "Abbreviated hash of the right version, or nil.")
  (lines nil :documentation "List of (LEFT RIGHT HUNK), in order.
LEFT and RIGHT are line numbers, or nil if the line is not on that side;
HUNK is the number of the hunk that it is in."))

(defun pr-review-comment-line--parse (diff)
  "Return a list of `pr-review-comment-line--file' for DIFF.
DIFF is the output of git diff --no-prefix, or nil if there are no changes."
  (let ((lines (split-string (or diff "") "\n"))
        (hunk 0)
        files file)
    (while lines
      (let ((line (pop lines)))
        (cond
         ((string-prefix-p "diff --git " line)
          (setq file (make-pr-review-comment-line--file))
          (push file files)
          ;; not a rename
          (when (string-match (rx bos "diff --git " (group (+ nonl)) " " (backref 1) eos) line)
            (setf (pr-review-comment-line--file-path file) (match-string 1 line)
                  (pr-review-comment-line--file-old-path file) (match-string 1 line))))
         ((null file))
         ((string-match (rx bos (or "rename" "copy") " from " (group (+ nonl))) line)
          (setf (pr-review-comment-line--file-old-path file) (match-string 1 line)))
         ((string-match (rx bos (or "rename" "copy") " to " (group (+ nonl))) line)
          (setf (pr-review-comment-line--file-path file) (match-string 1 line)))
         ((string-match (rx bos "index " (group (+ xdigit)) ".." (group (+ xdigit))) line)
          (setf (pr-review-comment-line--file-left-hash file) (match-string 1 line)
                (pr-review-comment-line--file-right-hash file) (match-string 2 line)))
         ((string-match (rx bos "@@ -" (group (+ digit)) (? "," (group (+ digit)))
                            " +" (group (+ digit)) (? "," (group (+ digit))) " @@")
                        line)
          (cl-flet ((number (group)
                      (string-to-number (or (match-string group line) "1"))))
            (let ((left (number 1)) (left-count (number 2))
                  (right (number 3)) (right-count (number 4)))
              (setq hunk (1+ hunk))
              (while (and lines (or (> left-count 0) (> right-count 0)))
                (let* ((content (pop lines))
                       (type (if (string-empty-p content) ?\s (aref content 0)))
                       (on-left (memq type '(?\s ?-)))
                       (on-right (memq type '(?\s ?+))))
                  (when (or on-left on-right)
                    (push (list (and on-left left) (and on-right right) hunk)
                          (pr-review-comment-line--file-lines file)))
                  (when on-left
                    (setq left (1+ left) left-count (1- left-count)))
                  (when on-right
                    (setq right (1+ right) right-count (1- right-count)))))))))))
    (dolist (file files)
      (cl-callf nreverse (pr-review-comment-line--file-lines file)))
    (nreverse files)))

(defun pr-review-comment-line--find-file (diff path)
  "Return the `pr-review-comment-line--file' for PATH in DIFF, or nil."
  (seq-find (lambda (file) (equal path (pr-review-comment-line--file-path file)))
            (pr-review-comment-line--parse diff)))

(defun pr-review-comment-line--same-hash-p (a b)
  "Return non-nil if A and B are abbreviations of the same hash."
  (and a b
       (or (string-prefix-p a b) (string-prefix-p b a))))

(defun pr-review-comment-line--map-to-left (file line)
  "Return the left-side number for right-side LINE of FILE.
Return nil if LINE was added."
  (let ((shift 0)
        (result 'unknown))
    (pcase-dolist (`(,left ,right ,_) (pr-review-comment-line--file-lines file))
      (when (eq result 'unknown)
        (cond
         ((null right) (setq shift (1+ shift)))
         ((= right line) (setq result left))
         ((> right line) (setq result (+ line shift)))
         ((null left) (setq shift (1- shift))))))
    ;; SHIFT also counted the deleted lines between the last line of a hunk
    ;; and LINE, which is right, since those are before LINE
    (if (eq result 'unknown) (+ line shift) result)))

(defun pr-review-comment-line-find (path left right shown-diff full-diff earlier-diff-function)
  "Find where to comment on a line of SHOWN-DIFF in FULL-DIFF.
PATH is the file.  LEFT and RIGHT are the numbers of the line on each side
of SHOWN-DIFF, or nil if it is not there.  Both diffs must have the same
right side.  EARLIER-DIFF-FUNCTION is called with no arguments if needed,
and should return the diff from the left side of FULL-DIFF to that of
SHOWN-DIFF.

Return (SIDE LINE HUNK POSITION), or a string saying why it is not possible.
HUNK identifies the hunk of FULL-DIFF, and POSITION is the number of the line
among all those shown for the file there, which tells which of two lines is
first."
  (let ((full (pr-review-comment-line--find-file full-diff path)))
    (cond
     ((null full)
      "the PR as a whole does not change this file")
     (right
      (if-let* ((position (seq-position (pr-review-comment-line--file-lines full) right
                                        (lambda (entry right) (eql right (nth 1 entry))))))
          (list "RIGHT" right
                (nth 2 (nth position (pr-review-comment-line--file-lines full)))
                position)
        "the PR as a whole does not change this part of the file"))
     (t
      (let* ((shown (pr-review-comment-line--find-file shown-diff path))
             (earlier (and shown
                           (pr-review-comment-line--find-file
                            (funcall earlier-diff-function)
                            (pr-review-comment-line--file-old-path shown))))
             ;; a file that was only renamed, or got another mode, has no hashes
             (earlier (and earlier
                           (pr-review-comment-line--file-left-hash earlier)
                           earlier))
             (shown-hash (and shown (pr-review-comment-line--file-left-hash shown)))
             (line (if earlier
                       (pr-review-comment-line--map-to-left earlier left)
                     left)))
        (cond
         ;; make sure that each diff starts with the version that the
         ;; previous one ends with
         ((not (if earlier
                   (and (pr-review-comment-line--same-hash-p
                         shown-hash (pr-review-comment-line--file-right-hash earlier))
                        (pr-review-comment-line--same-hash-p
                         (pr-review-comment-line--file-left-hash earlier)
                         (pr-review-comment-line--file-left-hash full)))
                 (pr-review-comment-line--same-hash-p
                  shown-hash (pr-review-comment-line--file-left-hash full))))
          "cannot tell which line of the PR's base this is")
         ((null line)
          "this deleted line was added by the PR itself, so it is not in the PR's base")
         (t
          (if-let* ((position (seq-position (pr-review-comment-line--file-lines full) line
                                            (lambda (entry line) (eql line (nth 0 entry))))))
              (list "LEFT" line
                    (nth 2 (nth position (pr-review-comment-line--file-lines full)))
                    position)
            "the PR as a whole does not change this part of the file"))))))))

(provide 'pr-review-comment-line)
;;; pr-review-comment-line.el ends here
