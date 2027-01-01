;;; pr-review-expand.el --- Show more context in diffs  -*- lexical-binding: t; -*-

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

;; Add unchanged lines to a diff, before it is inserted in the buffer.
;; They become hunks of their own, so that the original ones are kept as
;; they are.  The forge does not accept comments on these lines; their text
;; property `pr-review-expanded' tells them apart.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defconst pr-review-expand--header-note "(not part of the PR's changes)"
  "Text shown in the header of added hunks.")

(defconst pr-review-expand--header-regexp
  (rx bos "@@ -" (group (+ digit)) (? "," (group (+ digit)))
      " +" (group (+ digit)) (? "," (group (+ digit))) " @@")
  "Regexp matching the header of a hunk.")

(defun pr-review-expand--merge (ranges from to context)
  "Return the parts of RANGES between lines FROM and TO, sorted and merged.
RANGES is a list of (FROM . TO).  Add up to CONTEXT lines around each part,
but none outside FROM and TO."
  (let (result)
    (dolist (range (sort (copy-sequence ranges)
                         (lambda (a b) (< (car a) (car b)))))
      (let ((beg (max from (car range)))
            (end (min to (cdr range))))
        (when (<= beg end)
          (setq beg (max from (- beg context))
                end (min to (+ end context)))
          (if (and result (<= beg (1+ (cdar result))))
              (setcdr (car result) (max end (cdar result)))
            (push (cons beg end) result)))))
    (nreverse result)))

(defun pr-review-expand--hunk (from to offset file-lines note)
  "Return a hunk, as a list of lines, showing lines FROM to TO unchanged.
These are right-side numbers; adding OFFSET gives the left-side ones.
FILE-LINES is a vector with all lines of the right-side file.  NOTE is
shown in the header."
  (let ((count (1+ (- to from))))
    (cons (format "@@ -%d,%d +%d,%d @@ %s"
                  (+ from offset) count from count note)
          (mapcar (lambda (line)
                    (propertize (concat " " line) 'pr-review-expanded t))
                  (seq-subseq file-lines (1- from) to)))))

(defun pr-review-expand-diff (diff ranges file-lines-function &optional context note)
  "Return DIFF with more unchanged lines, or DIFF itself if there are none.
DIFF is the output of git diff --no-prefix.  RANGES is a list of (PATH
FROM TO), where FROM and TO are right-side line numbers.  Lines that are
in DIFF already, or not in the file, are ignored.  For the others, also add
up to CONTEXT lines before and after them.

FILE-LINES-FUNCTION is called with a PATH, and should return the lines of
the right-side version of that file, or nil if they are not known.
NOTE is shown in the headers of the added hunks."
  (let ((lines (split-string diff "\n"))
        result added
        path file-lines file-ranges
        (next-left 1) (next-right 1))  ;; after the last hunk
    (cl-labels
        ((fill-gap (to)
           ;; add what is wanted between the last hunk and line TO
           (pcase-dolist (`(,beg . ,end)
                          (pr-review-expand--merge file-ranges next-right
                                                   (min to (length file-lines))
                                                   (or context 0)))
             (setq added t)
             (dolist (line (pr-review-expand--hunk
                            beg end (- next-left next-right) file-lines
                            (or note pr-review-expand--header-note)))
               (push line result))))
         (finish-file ()
           (when file-ranges
             ;; the end of the diff has an empty string, for the last newline
             (let ((last-empty (and (null lines) (equal (car result) ""))))
               (when last-empty
                 (pop result))
               (fill-gap (length file-lines))
               (when last-empty
                 (push "" result))))
           (setq path nil file-lines nil file-ranges nil
                 next-left 1 next-right 1)))
      (while lines
        (let ((line (pop lines)))
          (cond
           ((string-prefix-p "diff --git " line)
            (finish-file)
            (push line result))
           ((and (not path) (string-prefix-p "+++ " line))
            ;; git adds a tab if there are spaces in the path
            (setq path (string-remove-suffix "\t" (substring line 4)))
            (when-let* ((wanted (seq-filter (lambda (range) (equal (car range) path))
                                            ranges))
                        (known (funcall file-lines-function path)))
              (setq file-lines (vconcat known)
                    file-ranges (mapcar (lambda (range)
                                          (cons (nth 1 range) (nth 2 range)))
                                        wanted)))
            (push line result))
           ((string-match pr-review-expand--header-regexp line)
            (let* ((number (lambda (group default)
                             (if-let* ((text (match-string group line)))
                                 (string-to-number text)
                               default)))
                   (left (funcall number 1 nil))
                   (left-count (funcall number 2 1))
                   (right (funcall number 3 nil))
                   (right-count (funcall number 4 1)))
              ;; for empty ranges, git gives the line before
              (when (= left-count 0) (setq left (1+ left)))
              (when (= right-count 0) (setq right (1+ right)))
              (fill-gap (1- right))
              (push line result)
              (setq next-left (+ left left-count)
                    next-right (+ right right-count))
              ;; skip the contents, which could look like anything
              (while (and lines (or (> left-count 0) (> right-count 0)))
                (let ((content (pop lines)))
                  (pcase (and (not (string-empty-p content)) (aref content 0))
                    (?- (setq left-count (1- left-count)))
                    (?+ (setq right-count (1- right-count)))
                    (?\\)
                    (_ (setq left-count (1- left-count)
                             right-count (1- right-count))))
                  (push content result)))))
           (t
            (push line result)))))
      (finish-file))
    (if added
        (string-join (nreverse result) "\n")
      diff)))

(provide 'pr-review-expand)
;;; pr-review-expand.el ends here
