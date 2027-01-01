;;; pr-review-render.el --- Render part for pr-review  -*- lexical-binding: t; -*-

;; Copyright (C) 2021  Yikai Zhao

;; Author: Yikai Zhao <yikai@z1k.dev>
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

;;

;;; Code:

(require 'pr-review-common)
(require 'pr-review-action)
(require 'pr-review-outdated)
(require 'pr-review-expand)
(require 'magit-section)
(require 'magit-diff)
(require 'markdown-mode)
(require 'shr)
(require 'xref)

(defvar-local pr-review--diff-begin-point 0)
(defvar-local pr-review--char-pixel-width 0)
(defvar pr-review--last-read-time nil)  ;; dynamically bound. only assigned temporarily. see pr-review-open

(defvar-local pr-review--in-diff-review-thread-links nil
  "(Only used during rendering) list of in-diff review thread links.
This can be populated during rendering threads, and will be inserted into diffs at end of rendering.
Format: list of (placement  title  details  href-id  resolved),
where placement is a `pr-review-placement'.")

(defcustom pr-review-default-hide-commenter nil
  "List of names whose comments are hidden by default (not expanded)."
  :type '(repeat :tag "Hide comments from" :type string)
  :group 'pr-review)

(defcustom pr-review-section-indent-width 2
  "Indent width for nested sections."
  :type 'integer
  :group 'pr-review)

(defcustom pr-review-fringe-icons t
  "Display icons in the fringe indicating PR-review comments."
  :type 'boolean
  :group 'pr-review)

(defun pr-review--format-timestamp (str)
  "Convert and format timestamp STR from json."
  (concat
   (propertize (format-time-string "%b %d, %Y, %H:%M" (date-to-time str))
               'face 'pr-review-timestamp-face)
   (when (and pr-review--last-read-time (string> str pr-review--last-read-time))
     (concat " " (propertize "UNREAD"
                             'face 'pr-review-state-face
                             'pr-review-unread t)))))

(defun pr-review--propertize-username (username)
  "Format and propertize USERNAME."
  (propertize (concat "@" username) 'face 'pr-review-author-face))

(defun pr-review--propertize-keyword (str)
  "Propertize keyword STR with optional face."
  (let* ((trim-pattern "[][ \t\n\r]+")
         (trimmed-str (string-trim str trim-pattern trim-pattern)))
    (propertize str 'face
                (cond
                 ((member trimmed-str '("MERGED" "SUCCESS" "COMPLETED" "APPROVED" "REJECTED"))
                  'pr-review-success-state-face)
                 ((member trimmed-str '("FAILURE" "TIMED_OUT" "ERROR" "CHANGES_REQUESTED" "CLOSED" "CONFLICTING" "UNKNOWN" "NOT_MERGEABLE" "FAILED"))
                  'pr-review-error-state-face)
                 ((member trimmed-str '("RESOLVED" "OUTDATED" "WARNING" "PREPARING" "PENDING" "CREATED" "RUNNING" "SKIPPED"))
                  'pr-review-info-state-face)
                 (t
                  'pr-review-state-face)))))

(defun pr-review--insert-link (title url)
  "Insert a link URL with TITLE."
  (insert-button title 'face 'pr-review-link-face
                 'action (lambda (_) (browse-url url))))

(defun pr-review--make-link (title url)
  "Make a link (as string) of URL with TITLE."
  (button-buttonize (propertize title 'face 'pr-review-link-face)
                    (lambda (_) (browse-url url))))

(defun pr-review--dom-string (dom)
  "Return string of DOM."
  (mapconcat (lambda (sub)
               (if (stringp sub)
                   sub
                 (pr-review--dom-string sub)))
             (dom-children dom) ""))

(defun pr-review--shr-tag-div (dom)
  "Rendering div tag as DOM in shr, with special handle for suggested-changes."
  (if (not (string-match-p ".*suggested-changes.*" (or (dom-attr dom 'class) "")))
      (shr-tag-div dom)
    (let ((tbody (dom-by-tag dom 'tbody)))
      (let ((shr-current-font 'pr-review-info-state-face))
        (shr-insert "* Suggested change:")
        (insert "\n"))
      (dolist (tr (dom-non-text-children tbody))
        (dolist (td (dom-non-text-children tr))
          (let ((classes (split-string (or (dom-attr td 'class) ""))))
            (cond
             ((member "blob-num" classes) t)
             ((member "blob-code-deletion" classes)
              (let ((shr-current-font 'diff-indicator-removed))
                (shr-insert "-"))
              (insert (propertize (concat (pr-review--dom-string td)
                                          "\n")
                                  'face 'diff-removed)))
             ((member "blob-code-addition" classes)
              (let ((shr-current-font 'diff-indicator-added))
                (shr-insert "+"))
              (insert (propertize (concat (pr-review--dom-string td)
                                          "\n")
                                  'face 'diff-added)))
             (t
              (shr-generic td)))))))))

(defun pr-review--insert-html (body &optional indent extra-face)
  "Insert html content BODY.
INDENT is an optional number, if provided,
INDENT count of spaces are added at the start of every line.
If EXTRA-FACE is given, it is added to the inserted text
in addition to other faces."
  (let ((shr-indentation (* (or indent 0) pr-review--char-pixel-width))
        (shr-external-rendering-functions '((div . pr-review--shr-tag-div)))
        (start (point))
        end
        dom)
    (with-temp-buffer
      (insert body)
      (setq dom (libxml-parse-html-region (point-min) (point-max))))
    ;; narrow the buffer and insert dom. otherwise there would be an extra new line at start
    (save-restriction
      (insert " ")
      (narrow-to-region start (1+ start))
      (goto-char start)
      (shr-insert-document dom)
      ;; delete the inserted " "
      (delete-char 1)
      (setq end (point)))
    (when (> shr-indentation 0)
      ;; shr-indentation does not work for images and code block
      ;; let's fix it: prepend space for any lines that does not starts with a space
      ;; (but we still need to use shr-indentation because otherwise the line will be too long)
      (save-excursion
        (goto-char start)
        (while (not (eobp))
          (unless (or (looking-at-p "\n")
                      (eq 'space (car-safe (get-text-property (point) 'display))))
            (beginning-of-line)
            (insert (propertize " " 'display `(space :width (,shr-indentation)))))
          (forward-line))))
    ;; additional face for the inserted region
    (when extra-face
      (add-face-text-property start end extra-face))))

(defun pr-review--maybe-insert-reactions (reaction-group &optional indent)
  "Insert REACTION-GROUP if not nil.
INDENT is an optional number of extra spaces at the start of the line."
  (let (s)
    (dolist (group reaction-group)
      (let-alist group
        (when (and (> .reactors.totalCount 0) .content)
          (when s
            (setq s (concat s "  ")))
          (setq s (concat
                   s
                   (format "%s%d"
                           (alist-get .content pr-review-reaction-emojis .content nil 'equal)
                           .reactors.totalCount)
                   (when .viewerHasReacted
                     "#"))))))
    (when s
      (when indent
        (insert (propertize " " 'display `(space :width (,(* indent pr-review--char-pixel-width))))))
      (insert (propertize s 'face 'pr-review-reaction-face) "\n"))))

(defun pr-review--fontify (body lang-mode &optional margin)
  "Fontify content BODY as LANG-MODE, return propertized string.
MARGIN is an optional number, if provided,
MARGIN count of spaces are added at the start of every line."
  (with-current-buffer
      (get-buffer-create (format " *pr-review-fontification:%s*" lang-mode))
    (let ((inhibit-modification-hooks nil)
          (diff-font-lock-syntax pr-review-diff-font-lock-syntax))
      (erase-buffer)
      (insert "\n"  ;; insert a newline at first line (and ignore later)
                    ;; to workaround markdown metadata syntax: https://github.com/jrblevin/markdown-mode/issues/328
              (replace-regexp-in-string "\r\n" "\n" body nil t))
      (unless (string-suffix-p "\n" body)
        (insert "\n"))
      (unless (eq major-mode lang-mode)
        (funcall lang-mode))
      (condition-case-unless-debug nil
          (font-lock-ensure)
        (error nil)))

    ;; delete invisible texts
    (let (match)
      (goto-char (point-min))
      (while (setq match (text-property-search-forward 'invisible))
        (let ((beg (prop-match-beginning match))
              (end (prop-match-end match)))
          (remove-text-properties beg end '(invisible nil)))))

    (when (eq lang-mode 'diff-mode)
      (save-excursion
        (dolist (ol (overlays-in (point-min) (point-max)))
          (when (eq (overlay-get ol 'diff-mode) 'syntax)
            (when-let ((face (overlay-get ol 'face)))
              (add-face-text-property (overlay-start ol)
                                      (overlay-end ol)
                                      face))))
        (goto-char (point-min))
        (remove-overlays (point-min) (point-max) 'diff-mode 'syntax)))

    (let ((res (buffer-substring 2 (point-max))))  ;; start at 2: skip first newline
      (when margin
        (setq res (replace-regexp-in-string (rx bol) (make-string margin ?\s) res)))
      res)))

(defun pr-review--insert-fontified (body lang-mode &optional margin extra-face)
  "Fontify BODY as LANG-MODE with MARGIN and insert it, see `pr-review--fontify'."
  (let ((start (point))
        end)
    (insert (pr-review--fontify body lang-mode margin))
    (setq end (point))
    (when extra-face
      (add-face-text-property start end extra-face))))

(defun pr-review--insert-diff (diff &optional no-fontify)
  "Insert pull request diff DIFF, wash it using magit."
  (let ((beg (point)))
    (setq-local pr-review--diff-begin-point beg)

    (if (not diff)
        (insert (propertize "Diff not available\n" 'face 'pr-review-error-state-face))
      (if no-fontify
          (insert diff)
        (pr-review--insert-fontified diff 'diff-mode))
      (goto-char beg)
      (magit-wash-sequence (apply-partially #'magit-diff-wash-diff '())))

    (goto-char beg)
    (forward-line -1)
    (let (filename filename-orig left right current-left-right)
      (while (zerop (forward-line))
        (let ((section-data (get-text-property (point) 'magit-section)))
          (when (magit-file-section-p section-data)
            (setq filename (oref section-data value)
                  filename-orig (or (oref section-data source) filename))
            (set-text-properties 0 (length filename) nil filename)
            (set-text-properties 0 (length filename-orig) nil filename-orig))
          (when (and (magit-hunk-section-p section-data)
                     (magit-section-position-in-heading-p))
            (setq left (car (oref section-data from-range))
                  right (car (oref section-data to-range))))
          (pcase (char-after)
            ('?\s (setq current-left-right (cons left right)
                        left (1+ left)
                        right (1+ right)))
            ('?- (setq current-left-right (cons left nil)
                       left (1+ left)))
            ('?+ (setq current-left-right (cons nil right)
                       right (1+ right)))
            (_ (setq current-left-right nil)))
          (when (car current-left-right)
            (add-text-properties
             (point) (1+ (point))
             `(pr-review-diff-line-left
               ((path . ,filename)
                (path-orig . ,filename-orig)
                (line . ,(car current-left-right))))))
          (when (cdr current-left-right)
            (add-text-properties
             (point) (1+ (point))
             `(pr-review-diff-line-right
               ((path . ,filename)
                (path-orig . ,filename-orig)
                (line . ,(cdr current-left-right)))))))))))

(defun pr-review--hide-generated-files ()
  "Hide file sections for generated files."
  (mapc (lambda (section)
          (when (string-match-p pr-review-generated-file-regexp (oref section value))
            (magit-section-hide section)))
        (pr-review--find-all-file-sections magit-root-section)))

(defun pr-review--find-section-with-value (value)
  "Find and return the magit section object matching VALUE."
  (save-excursion
    (goto-char (point-min))
    (when-let ((match (text-property-search-forward
                       'magit-section value
                       (lambda (target prop-value)
                         (and prop-value
                              (equal (oref prop-value value) target))))))
      (get-text-property (prop-match-beginning match) 'magit-section))))

(defun pr-review--goto-section-with-value (value)
  "Go to the magit section object matching VALUE."
  (when-let ((section (pr-review--find-section-with-value value)))
    (goto-char (oref section start))))

(defun pr-review--goto-diff-line (filepath diffside line)
  "Goto diff line for FILEPATH, DIFFSIDE (string, left or right) and LINE.
return t on success."
  (goto-char pr-review--diff-begin-point)
  (when-let ((match (text-property-search-forward
                     (if (equal diffside "LEFT")
                         'pr-review-diff-line-left
                       'pr-review-diff-line-right)
                     (cons filepath line)
                     (lambda (target val)  ;; line may be null, in which case, match any line
                       (let-alist val
                         (and (equal (car target) .path)
                              (or (null (cdr target))
                                  (equal (cdr target) .line))))))))
    (goto-char (prop-match-beginning match))
    t))

(defun pr-review--find-jump-window ()
  "Return another visible window showing the current buffer, or nil if none.
Windows on the selected frame are preferred over those on other frames."
  (let ((other-window-p (lambda (window) (not (eq window (selected-window))))))
    (or (seq-find other-window-p (get-buffer-window-list nil 'no-minibuf))
        (seq-find other-window-p (get-buffer-window-list nil 'no-minibuf 'visible)))))

(defun pr-review--goto-and-show (goto-function)
  "Call GOTO-FUNCTION to move point to a target, and expand the target.
See `pr-review--jump' for GOTO-FUNCTION.  Return t if the target was
found, and nil otherwise."
  (when-let* ((target (funcall goto-function)))
    (let ((section (if (eieio-object-p target)
                       target
                     (magit-current-section))))
      (while section
        (when (oref section hidden)
          (magit-section-show section))
        (setq section (oref section parent))))
    t))

(defun pr-review--jump (goto-function &optional at-top)
  "Jump to the place that GOTO-FUNCTION moves point to, and recenter.
GOTO-FUNCTION is called with no arguments; it should return non-nil if
it found its target.  In that case, the target is also expanded if it is
inside collapsed sections.  If the value returned is a section, then that
section is expanded instead of the one at the target.

If the current buffer is also shown in another window, the jump happens
in that window, leaving the selected window and its point alone.  In that
case, if AT-TOP is non-nil, scroll the target to the top of the window
instead of its center.  Otherwise, the old position is added to the xref
history, so that `xref-go-back' returns to it.

Return non-nil if the target was found."
  (let* ((window (pr-review--find-jump-window))
         (jump (lambda ()
                 (prog1 (pr-review--goto-and-show goto-function)
                   (recenter (and window at-top 0)))))
         found)
    (if window
        (with-selected-window window
          (setq found (funcall jump)))
      (push-mark)
      (let ((origin (point-marker)))
        (setq found (funcall jump))
        (unless (= origin (point))
          (xref-push-marker-stack origin))))
    found))

(defun pr-review--find-diff-file-section (path)
  "Return the file section for PATH in the diff, or nil if there is none."
  (let ((pos pr-review--diff-begin-point)
        found)
    (while (and pos (not found))
      (let ((section (get-text-property pos 'magit-section)))
        (when (and section
                   (magit-file-section-p section)
                   (equal (oref section value) path))
          (setq found section)))
      (setq pos (next-single-property-change pos 'magit-section)))
    found))

(defun pr-review--find-line-in-file-section (section side line)
  "Find where text about LINE on SIDE should go in file SECTION of the diff.
Return (POSITION . SHOWN).  If LINE is in the diff or has a stand-in,
SHOWN is t and POSITION is right after it.  Otherwise SHOWN is nil and
POSITION is where LINE would be; if that is between hunks, it is before
the header of the next one."
  (save-excursion
    (let ((line-prop (if (equal side "LEFT")
                         'pr-review-diff-line-left
                       'pr-review-diff-line-right))
          (end (oref section end))
          result)
      (goto-char (oref section start))
      (forward-line)  ;; skip the file heading
      (while (and (not result) (< (point) end))
        (let* ((hunk (and (looking-at-p "@@ ")
                          (get-text-property (point) 'magit-section)))
               (range (and hunk
                           (magit-hunk-section-p hunk)
                           (if (equal side "LEFT")
                               (oref hunk from-range)
                             (oref hunk to-range))))
               (stand-in (get-text-property (point) 'pr-review-stand-in-line))
               ;; the number of this line, or for headers, of the next line
               (number (cond
                        ((car range)
                         ;; for empty ranges, git gives the line before
                         (if (eql 0 (cadr range)) (1+ (car range)) (car range)))
                        ((equal (car stand-in) side)
                         (cdr stand-in))
                        (t
                         (alist-get 'line (get-text-property (point) line-prop))))))
          (cond
           ((null number))
           ((> number line)
            (setq result (cons (point) nil)))
           ((and (= number line) (not range))
            (setq result (cons (line-beginning-position 2) t)))))
        (forward-line))
      (or result (cons (marker-position end) nil)))))

(defun pr-review--goto-nearest-line (section line deleted)
  "Go to the line nearest to right-side LINE in file SECTION of the diff.
If DELETED is non-nil, go to the first of the deleted lines next to LINE
instead, if there are any: those after it or, for line 1, before it.

Return the number of the right-side line used, the symbol `deleted', or
nil if the file has no lines in the diff, in which case go to its heading."
  (let ((end (oref section end))
        (previous 0)  ;; number of the last right-side line seen
        nearest nearest-position deleted-position)
    (goto-char (oref section start))
    (while (< (point) end)
      (let ((right (alist-get 'line (get-text-property (point) 'pr-review-diff-line-right)))
            (left (alist-get 'line (get-text-property (point) 'pr-review-diff-line-left))))
        (cond
         (right
          (setq previous right)
          (when (or (null nearest)
                    (< (abs (- right line)) (abs (- nearest line))))
            (setq nearest right
                  nearest-position (point))))
         ((and left
               deleted
               (not deleted-position)
               (or (= previous line)
                   (and (= line 1) (= previous 0) (= left 1))))
          (setq deleted-position (point)))))
      (forward-line))
    (goto-char (or deleted-position nearest-position (oref section start)))
    (if deleted-position 'deleted nearest)))

(defun pr-review--goto-thread-link (thread-id)
  "Go to the link to the thread with THREAD-ID in the diff, if there is one."
  (when-let* ((match (save-excursion
                       (goto-char pr-review--diff-begin-point)
                       (text-property-search-forward 'pr-review-thread-link thread-id #'equal))))
    (goto-char (prop-match-beginning match))))

(defun pr-review--goto-placement (placement)
  "Go to the line for PLACEMENT, a `pr-review-placement', in the diff.
If it has no line, go to the heading of its file.  Return the section to
be shown, or nil if the file is not in the diff, in which case go to the
beginning of the diff."
  (let ((section (pr-review--find-diff-file-section (pr-review-placement-path placement)))
        (line (pr-review-placement-line placement)))
    (cond
     ((null section)
      (goto-char pr-review--diff-begin-point)
      nil)
     ((null line)
      (goto-char (oref section start))
      section)
     (t
      (goto-char (car (pr-review--find-line-in-file-section
                       section (pr-review-placement-side placement) line)))
      (forward-line -1)
      (or (get-text-property (point) 'magit-section)
          section)))))

(defun pr-review--jump-to-placement (placement thread-id &optional status)
  "Jump to the link to thread THREAD-ID in the diff, see `pr-review--jump'.
If there is no link, jump to the line for PLACEMENT instead.  STATUS is
shown as a message, if it is not nil or empty."
  (cond
   ((not (pr-review--jump (lambda ()
                            (prog1 (pr-review--goto-placement placement)
                              (pr-review--goto-thread-link thread-id)))))
    (message "%s is not in the diff; showing the start of the diff"
             (pr-review-placement-path placement)))
   ((not (string-empty-p (or status "")))
    (message "%s" status))))


(define-fringe-bitmap 'pr-review-comment
  [#b0000000000000000
   #b0000000000000000
   #b0000000000000000
   #b0000000000000000
   #b0000000000000000
   #b0111111111111100
   #b1111111111111110
   #b1111111111111110
   #b1110000000011110
   #b1111111111111110
   #b1111111111111110
   #b1110000011111110
   #b1111111111111110
   #b1111111111111110
   #b1111111111111110
   #b0111111111111100
   #b0000000011111000
   #b0000000001111000
   #b0000000000111000
   #b0000000000011000]
  nil 16 'center)

(defun pr-review--pending-review-thread-position (thread)
  "Return where pending review THREAD goes in the diff shown, or nil if unknown.
The result has the same form as THREAD itself."
  (let-alist thread
    (cond
     (.-gh-compat-info)
     ((and .-view
           (equal .-view.base (pr-review--current-commit-base))
           (equal .-view.head (pr-review--current-commit-head)))
      .-view)
     ;; otherwise, the thread has line numbers of the PR's full diff; the
     ;; left side is different if commits are selected
     ((and .-commit (not (equal .-commit (pr-review--current-commit-head))))
      nil)
     ((or (not pr-review--selected-commits) (equal .side "RIGHT"))
      thread))))

(defun pr-review--insert-in-diff-pending-review-thread (pending-review-thread &optional allow-fallback)
  "Insert a pending review thread inside the diff for PENDING-REVIEW-THREAD.
If ALLOW-FALLBACK is non-nil, when the line for the thread cannot be found.
It will be inserted at the beginning."
  (save-excursion
    (let ((body (alist-get 'body pending-review-thread))
          (position (pr-review--pending-review-thread-position pending-review-thread))
          found beg end)
      (let-alist (or position pending-review-thread)
        (when (or (setq found (and position
                                   (pr-review--goto-diff-line .path .side .line)))
                  allow-fallback)
          (unless found
            (goto-char pr-review--diff-begin-point))
          (forward-line)
          (setq beg (point))
          (insert (apply #'propertize
                         (concat "> PENDING comment for "
                                 (if .startLine
                                     (format "%s:%s to %s:%s" .startSide .startLine .side .line)
                                   (format "%s:%s" .side .line))
                                 (unless found
                                   (format " of %s (line not shown here)" .path))
                                 "\n")
                         'face 'pr-review-in-diff-pending-begin-face
                         (when pr-review-fringe-icons
                           (list 'line-prefix
                                 (propertize " " 'display '(left-fringe
                                                            pr-review-comment
                                                            pr-review-fringe-comment-pending))))))
          (pr-review--insert-fontified body 'gfm-mode nil
                                       'pr-review-in-diff-pending-body-face)
          (insert (propertize " \n" 'face 'pr-review-in-diff-pending-end-face))
          (setq end (point))))
      (when beg
        (add-text-properties
         beg end
         (list 'pr-review-pending-review-thread pending-review-thread))))))


(defun pr-review--insert-in-file-section (section position insert-function)
  "Call INSERT-FUNCTION at POSITION, which is in file SECTION of the diff.
Text inserted at the very end becomes part of SECTION, so that it is
hidden when SECTION is collapsed."
  (save-excursion
    (let (ending-here)
      ;; sections that are still being inserted have no end yet
      (while (and section (oref section end) (= position (oref section end)))
        (push section ending-here)
        (setq section (oref section parent)))
      (goto-char position)
      (funcall insert-function)
      (dolist (sec ending-here)
        (set-marker (oref sec end) (point))))))

(defun pr-review--insert-in-diff-stand-in-line (placement)
  "Insert a stand-in for the line of PLACEMENT, unless it is in the diff.
It does not have the properties of a diff line, so that it cannot be
commented on."
  (when-let* ((section (pr-review--find-diff-file-section (pr-review-placement-path placement)))
              (side (pr-review-placement-side placement))
              (line (pr-review-placement-line placement)))
    (pcase-let ((`(,position . ,shown)
                 (pr-review--find-line-in-file-section section side line)))
      (unless shown
        (pr-review--insert-in-file-section
         section position
         (lambda ()
           (insert (propertize
                    (concat (format "[%s %s, not part of the diff]"
                                    (if (equal side "LEFT") "old line" "line")
                                    line)
                            (when-let* ((text (pr-review-outdated-line-text placement)))
                              (concat "  " text))
                            "\n")
                    'face 'pr-review-in-diff-thread-title-face
                    'pr-review-stand-in-line (cons side line)))))))))

(defun pr-review--insert-in-diff-review-thread-link (placement title details id resolved)
  "Insert a link to the review thread with ID in the diff at PLACEMENT.
TITLE, DETAILS, and RESOLVED describe the thread.  Do nothing if the file
is not in the diff."
  (when-let* ((section (pr-review--find-diff-file-section (pr-review-placement-path placement))))
    (pr-review--insert-in-file-section
     section
     (if-let* ((line (pr-review-placement-line placement)))
         (car (pr-review--find-line-in-file-section
               section (pr-review-placement-side placement) line))
       (save-excursion
         (goto-char (oref section start))
         (line-beginning-position 2)))
     (lambda ()
       (let ((start (point)))
         (insert
          (apply
           #'propertize
           title
           'face 'pr-review-in-diff-thread-title-face
           'pr-review-eldoc-content details
           'pr-review-thread-link id
           (when pr-review-fringe-icons
             (list 'line-prefix
                   (propertize " " 'display (list 'left-fringe 'pr-review-comment
                                                  (if resolved
                                                      'pr-review-fringe-comment-resolved
                                                    'pr-review-fringe-comment-open))))))
          (propertize "Go to thread" 'face 'pr-review-button-face)
          (propertize "\n" 'face 'pr-review-in-diff-thread-title-face))
         ;; the whole line is a button, although only the last part looks like it
         (make-text-button
          start (point)
          'help-echo "Click to go to the thread."
          'action (lambda (_)
                    (unless (pr-review--jump
                             (lambda () (pr-review--goto-section-with-value id))
                             'at-top)
                      (message "Thread not found")))))))))

(defun pr-review--diff-stats (diff)
  "Return (FILES ADDITIONS DELETIONS), the numbers of each in DIFF."
  (let ((files 0) (additions 0) (deletions 0)
        in-hunk)
    (dolist (line (split-string (or diff "") "\n"))
      (cond
       ((string-prefix-p "diff --git " line)
        (setq files (1+ files)
              in-hunk nil))
       ((string-prefix-p "@@ " line) (setq in-hunk t))
       ;; before the first hunk, these are the lines with the file names
       ((not in-hunk))
       ((string-prefix-p "+" line) (setq additions (1+ additions)))
       ((string-prefix-p "-" line) (setq deletions (1+ deletions)))))
    (list files additions deletions)))

(defun pr-review--diff-paths (diff)
  "Return the paths of the files in DIFF, with the new ones for renames."
  (let (paths in-hunk)
    (dolist (line (split-string (or diff "") "\n"))
      (cond
       ((string-prefix-p "diff --git " line)
        (setq in-hunk nil)
        ;; not a rename
        (when (string-match (rx bos "diff --git " (group (+ nonl)) " " (backref 1) eos) line)
          (push (match-string 1 line) paths)))
       ((string-prefix-p "@@ " line) (setq in-hunk t))
       ((and (not in-hunk) (string-match (rx bos (or "rename" "copy") " to " (group (+ nonl))) line))
        (push (match-string 1 line) paths))))
    (nreverse paths)))

(defun pr-review--threads-not-shown-note (diff)
  "Return a line about threads in files that are not in DIFF, or nil if none."
  (let* ((paths (pr-review--diff-paths diff))
         (items (seq-remove (lambda (item)
                              (member (pr-review-placement-path (car item)) paths))
                            pr-review--in-diff-review-thread-links))
         ;; the last element says whether the thread is resolved
         (unresolved (seq-count (lambda (item) (not (eq t (nth 4 item)))) items)))
    (when items
      (format "[not shown: %d review %s (%d unresolved) in files that the selected commits do not change]\n"
              (length items) (if (= 1 (length items)) "thread" "threads") unresolved))))

(defun pr-review--expand-diff-for-threads (diff)
  "Return DIFF with lines added so that review threads can be shown there.
Show `pr-review-thread-context-lines' lines around each thread that is about
a line not in DIFF, if we have the contents of the file."
  (when diff
    (let (ranges)
      (dolist (item pr-review--in-diff-review-thread-links)
        (let ((line (pr-review-placement-line (car item))))
          (when (and line
                     (< 0 line)
                     (equal (pr-review-placement-side (car item)) "RIGHT"))
            (push (list (pr-review-placement-path (car item)) line line) ranges))))
      (pr-review-expand-diff diff ranges #'pr-review-outdated-file-lines
                             pr-review-thread-context-lines
                             (format "(%s)" (pr-review--unchanged-lines-note))))))

(defun pr-review--insert-in-diff-review-thread-links ()
  "Insert `pr-review--in-diff-review-thread-links' inside the diff section."
  ;; Sort by line, then by order in the conversation.
  (let ((items (seq-sort-by (lambda (item)
                              (or (pr-review-placement-line (car item)) -1))
                            #'<
                            (reverse pr-review--in-diff-review-thread-links))))
    (dolist (item items)
      (when (< 0 (or (pr-review-placement-line (car item)) 0))
        (pr-review--insert-in-diff-stand-in-line (car item))))
    ;; Links for the same line are all inserted right after it, so the
    ;; last one must be inserted first.
    (dolist (item (reverse items))
      (apply #'pr-review--insert-in-diff-review-thread-link item))))

(defun pr-review--insert-in-diff-checkrun-annotation (annotation)
  "Insert CheckRun ANNOTATION inside the diff section."
  (let-alist annotation
    (save-excursion
      (when (pr-review--goto-diff-line .path "RIGHT" .location.end.line)
        (forward-line)
        (insert
         (concat
          (propertize "> " 'face 'pr-review-in-diff-thread-title-face)
          (pr-review--propertize-keyword (format "[%s]" .annotationLevel))
          (propertize (format " %s: %s" .title .message) 'face 'pr-review-in-diff-thread-title-face)
          "\n")
         )))))

(defun pr-review--mark-diff-lines-unhighlighted (beg end margin)
  "Keep the diff between BEG and END readable in the current section.
Mark its lines so that the current section highlight skips them, except
for the first MARGIN columns, which still show the highlight."
  (save-excursion
    (goto-char beg)
    (while (< (point) end)
      (put-text-property (min end (+ (point) margin))
                         (min end (line-beginning-position 2))
                         'pr-review-no-section-highlight t)
      (forward-line))))

(cl-defmethod magit-section-highlight :after ((_section magit-section)
                                              &context (major-mode pr-review-mode))
  "Remove the highlight from text marked `pr-review-no-section-highlight'."
  (dolist (ov magit-section-highlight-overlays)
    (let ((pos (overlay-start ov))
          (end (overlay-end ov))
          ranges)
      ;; collect the parts of the overlay that should remain highlighted
      (while (and pos (< pos end))
        (let ((next (next-single-property-change
                     pos 'pr-review-no-section-highlight nil end)))
          (unless (get-text-property pos 'pr-review-no-section-highlight)
            (push (cons pos next) ranges))
          (setq pos next)))
      (cond
       ((null ranges)
        (when pos (delete-overlay ov)))
       (t
        (move-overlay ov (caar ranges) (cdar ranges))
        (dolist (range (cdr ranges))
          (let ((new (copy-overlay ov)))
            (move-overlay new (car range) (cdr range))
            (push new magit-section-highlight-overlays))))))))

(defun pr-review--diff-hunk-excerpt (diff-hunk side start-line)
  "Return the last lines of DIFF-HUNK, as a list of strings.
Return `pr-review-diff-hunk-limit' lines, or more if that is needed to
include START-LINE, a line number on SIDE (\"LEFT\" or \"RIGHT\").
START-LINE may be nil."
  (let* ((lines (split-string diff-hunk "\n"))
         (count (min (length lines) pr-review-diff-hunk-limit)))
    (when (and start-line
               (string-match (rx bos "@@ -" (group (+ digit)) (? "," (+ digit))
                                 " +" (group (+ digit)))
                             (car lines)))
      (let* ((left (equal side "LEFT"))
             (number (string-to-number (match-string (if left 1 2) (car lines))))
             (other-side (if left ?+ ?-))
             (rest (cdr lines)))
        ;; find the line, or the first one if the range starts before the hunk
        (while (and rest
                    (or (< number start-line)
                        (string-prefix-p (string other-side) (car rest))))
          (unless (memq (string-to-char (car rest)) (list other-side ?\\))
            (setq number (1+ number)))
          (setq rest (cdr rest)))
        (setq count (max count (length rest)))))
    (last lines count)))

(defun pr-review--diff-hunk-right-lines (diff-hunk)
  "Return the right-side line number for each line of DIFF-HUNK, as a list.
For deleted lines and the header, that is the number of the next line
that has one.  Return nil if DIFF-HUNK has no valid header."
  (let ((lines (split-string diff-hunk "\n")))
    (when (string-match (rx bos "@@ -" (+ (any digit ",")) " +" (group (+ digit)))
                        (car lines))
      (let ((number (string-to-number (match-string 1 (car lines)))))
        (cons number
              (mapcar (lambda (line)
                        (prog1 number
                          (unless (memq (string-to-char line) '(?- ?\\))
                            (setq number (1+ number)))))
                      (cdr lines)))))))

(defun pr-review--insert-review-thread-section (top-comment review-thread)
  "Insert review thread section with TOP-COMMENT and REVIEW-THREAD."
  (let (placement status diff-placement diff-status)
    ;; append to pr-review--in-diff-review-thread-links first
    (let-alist review-thread
      (setq placement (pr-review-outdated-lookup .id)
            status (pr-review-outdated-status review-thread placement)
            diff-placement placement
            diff-status status)
      ;; when only some commits are selected, the left side is no longer the
      ;; base of the PR, so its line numbers mean nothing
      (when (and pr-review--selected-commits
                 (equal (pr-review-placement-side placement) "LEFT"))
        (setq diff-placement (copy-pr-review-placement placement)
              diff-status (format "on line %s of the PR's base"
                                  (pr-review-placement-line placement)))
        (setf (pr-review-placement-side diff-placement) nil
              (pr-review-placement-line diff-placement) nil))
      (when (pr-review--threads-in-diff-p)
        (push (list diff-placement
                    ;; title
                    (concat (format "> %s comments from " (length .comments.nodes))
                            (string-join
                             (seq-uniq
                              (mapcar (lambda (cmt)
                                        (concat "@" (alist-get 'login (alist-get 'author cmt))))
                                      .comments.nodes))
                             ", ")
                            (when .isResolved " - RESOLVED")
                            (unless (string-empty-p diff-status) (concat " - " diff-status))
                            "  ")
                    ;; details
                    (let-alist (car .comments.nodes)
                      (concat (pr-review--propertize-username .author.login)
                              ": " .body))
                    ;; href section id
                    .id
                    .isResolved)
              pr-review--in-diff-review-thread-links)))

    (magit-insert-section section (pr-review--review-thread-section
                                   (alist-get 'id review-thread)
                                   (eq t (alist-get 'isCollapsed review-thread)))
      (oset section reply-id (alist-get 'id top-comment))
      (oset section is-resolved (eq t (alist-get 'isResolved review-thread)))
      (let-alist review-thread
        (magit-insert-heading
          (make-string pr-review-section-indent-width ?\s)
          (propertize
           (concat
            .path
            (let ((line (pr-review-placement-line placement)))
              (cond
               ((memq line '(nil 0)) nil)
               ;; we only know the range if the thread is not outdated
               ((and .startLine (not (eq t .isOutdated)))
                (format ":%s-%s" .startLine line))
               (t
                (format ":%s" line)))))
           'face 'pr-review-thread-item-title-face)
          (when (eq t .isResolved)
            (concat " - " (propertize "RESOLVED" 'face 'pr-review-info-state-face)))
          (unless (string-empty-p status)
            (concat " - " (propertize status 'face 'pr-review-info-state-face)))))
      (insert
       (make-string pr-review-section-indent-width ?\s)
       (propertize " \n" 'face 'pr-review-thread-diff-begin-face))
      ;; diffHunk may be very long, only keep the last lines
      (let ((diffhunk-lines (let-alist review-thread
                              (pr-review--diff-hunk-excerpt
                               (alist-get 'diffHunk top-comment)
                               (or .startDiffSide .diffSide)
                               .originalStartLine)))
            (block-beg (line-beginning-position 0))  ;; including the border
            (beg (point))
            end)
        (pr-review--insert-fontified (string-join diffhunk-lines "\n") 'diff-mode
                                     pr-review-section-indent-width
                                     'pr-review-thread-diff-body-face)
        (setq end (point))
        (pr-review--mark-diff-lines-unhighlighted beg end pr-review-section-indent-width)
        (make-button beg end
                     'face nil
                     'help-echo "Click to go to the line in diff."
                     'action (lambda (_)
                               (pr-review--jump-to-placement
                                diff-placement (alist-get 'id review-thread) diff-status)))
        (insert (propertize " \n" 'face 'pr-review-thread-diff-end-face))
        ;; for `pr-review-view-file'
        (when-let* ((commit (pr-review-outdated--thread-commit review-thread)))
          (let* ((numbers (last (pr-review--diff-hunk-right-lines
                                 (alist-get 'diffHunk top-comment))
                                (length diffhunk-lines)))
                 (number (car numbers)))  ;; nil if on the whole file
            (save-excursion
              (goto-char block-beg)
              (while (not (eobp))
                (when (and numbers (>= (point) beg))
                  (setq number (pop numbers)))
                (put-text-property (point) (line-beginning-position 2)
                                   'pr-review-original-line
                                   (list commit (alist-get 'path review-thread) number))
                (forward-line))))))
      (mapc (lambda (cmt)
              (let-alist cmt
                (magit-insert-section item-section (pr-review--review-thread-item-section .id)
                  (oset item-section databaseId .databaseId)
                  (oset item-section updatable .viewerCanUpdate)
                  (oset item-section body .body)
                  (oset item-section reaction-groups .reactionGroups)
                  (magit-insert-heading
                    (make-string (* 2 pr-review-section-indent-width) ?\s)
                    (pr-review--propertize-username .author.login)
                    " - "
                    (pr-review--format-timestamp .createdAt))
                  (pr-review--insert-html .bodyHTML (* 2 pr-review-section-indent-width)
                                          'pr-review-thread-comment-face)
                  (pr-review--maybe-insert-reactions .reactionGroups (* 2 pr-review-section-indent-width))
                  (insert "\n"))))
            (let-alist review-thread .comments.nodes))

      (insert (make-string (* 2 pr-review-section-indent-width) ?\s))
      (insert-button "Reply to thread"
                     'face 'pr-review-button-face
                     'action 'pr-review-reply-to-thread)
      (insert "  ")
      (let ((resolved (eq t (alist-get 'isResolved review-thread))))
        (insert-button (if resolved "Unresolve" "Resolve")
                       'face 'pr-review-button-face
                       'action 'pr-review-resolve-thread))
      (insert "\n\n"))))

(defun pr-review--insert-review-section (review top-comment-id-to-review-thread)
  "Insert review section for REVIEW and mapping TOP-COMMENT-ID-TO-REVIEW-THREAD."
  (let* ((review-comments (let-alist review .comments.nodes))
         (top-comment-and-review-thread-list
          (delq nil (mapcar (lambda (cmt)
                              (when-let* ((id (alist-get 'id cmt))
                                          (review-thread (gethash id top-comment-id-to-review-thread)))
                                (list cmt review-thread)))
                            review-comments))))
    (let-alist review
      (when (or top-comment-and-review-thread-list
                (not (equal .state "COMMENTED"))
                (not (string-empty-p .body)))
        (magit-insert-section section (pr-review--review-section .id)
          (oset section databaseId .databaseId)
          (oset section updatable .viewerCanUpdate)
          (oset section body .body)
          (oset section reaction-groups .reactionGroups)
          (magit-insert-heading
            (propertize "Reviewed by " 'face 'magit-section-heading)
            (pr-review--propertize-username .author.login)
            " - "
            (pr-review--propertize-keyword .state)
            " - "
            (pr-review--format-timestamp .createdAt))
          (unless (string-empty-p .body)
            (pr-review--insert-html .bodyHTML))
          (pr-review--maybe-insert-reactions .reactionGroups)
          (insert "\n")
          (dolist (top-comment-and-review-thread top-comment-and-review-thread-list)
            (apply #'pr-review--insert-review-thread-section top-comment-and-review-thread))
          (when top-comment-and-review-thread-list
            (insert "\n")))))))

(defun pr-review--insert-comment-section (cmt)
  "Insert comment section with comment CMT."
  (let-alist cmt
    (magit-insert-section section (pr-review--comment-section .id)
      (oset section databaseId .databaseId)
      (oset section updatable .viewerCanUpdate)
      (oset section body .body)
      (oset section reaction-groups .reactionGroups)
      (magit-insert-heading
        (propertize "Commented by " 'face 'magit-section-heading)
        (pr-review--propertize-username .author.login)
        " - "
        (pr-review--format-timestamp .createdAt))
      (pr-review--insert-html .bodyHTML)
      (pr-review--maybe-insert-reactions .reactionGroups)
      (insert "\n"))))

(defun pr-review--insert-misc-event-section (event)
  "Insert event section with EVENT."
  (let-alist event
    (magit-insert-section (pr-review--event-section .id 'hide)
      (magit-insert-heading
        (propertize "* " 'face 'magit-section-heading)
        (apply #'concat
               (pcase .__typename
                 ("AssignedEvent"
                  (list
                   (propertize "Assigned to " 'face 'magit-section-heading)
                   (mapconcat (lambda (item)
                                (let-alist item
                                  (pr-review--propertize-username .assignee.login)))
                              .groupedItems ", ")
                   (propertize " by " 'face 'magit-section-heading)
                   (pr-review--propertize-username .actor.login)))
                 ("UnassignedEvent"
                  (list
                   (propertize "Unassigned to " 'face 'magit-section-heading)
                   (mapconcat (lambda (item)
                                (let-alist item
                                  (pr-review--propertize-username .assignee.login)))
                              .groupedItems ", ")
                   (propertize " by " 'face 'magit-section-heading)
                   (pr-review--propertize-username .actor.login)))
                 ("ReviewRequestedEvent"
                  (list
                   (propertize "Requested review from " 'face 'magit-section-heading)
                   (mapconcat (lambda (item)
                                (let-alist item
                                  (pr-review--propertize-username .requestedReviewer.login)))
                              .groupedItems ", ")
                   (propertize " by " 'face 'magit-section-heading)
                   (pr-review--propertize-username .actor.login)))
                 ("ReviewRequestRemovedEvent"
                  (list
                   (propertize "Removed review request from " 'face 'magit-section-heading)
                   (mapconcat (lambda (item)
                                (let-alist item
                                  (pr-review--propertize-username .requestedReviewer.login)))
                              .groupedItems ", ")
                   (propertize " by " 'face 'magit-section-heading)
                   (pr-review--propertize-username .actor.login)))
                 ("MergedEvent"
                  (list
                   (propertize "Merged" 'face 'pr-review-success-state-face)
                   (propertize " into " 'face 'magit-section-heading)
                   (propertize .mergeRefName 'face 'pr-review-branch-face)
                   (propertize " by " 'face 'magit-section-heading)
                   (pr-review--propertize-username .actor.login)))
                 ("ClosedEvent"
                  (list
                   (propertize "Closed" 'face 'pr-review-error-state-face)
                   (propertize " by " 'face 'magit-section-heading)
                   (pr-review--propertize-username .actor.login)))
                 ("ReopenedEvent"
                  (list
                   (propertize "Reopened" 'face 'pr-review-success-state-face)
                   (propertize " by " 'face 'magit-section-heading)
                   (pr-review--propertize-username .actor.login)))
                 ("PullRequestCommit"
                  (list
                   (propertize (format "Pushed %d commits" (length .groupedItems))
                               'face 'magit-section-heading)))
                 ("HeadRefForcePushedEvent"
                  (list
                   (propertize (format "Force pushed %d times" (length .groupedItems))
                               'face 'magit-section-heading)
                   (propertize " by " 'face 'magit-section-heading)
                   (pr-review--propertize-username .actor.login)
                   " - "
                   (propertize
                    (let-alist (car .groupedItems)
                      (or .beforeCommit.abbreviatedOid "?"))
                    'face 'pr-review-hash-face)
                   " -> "
                   (propertize
                    (let-alist (car (last .groupedItems))
                      (or .afterCommit.abbreviatedOid "?"))
                    'face 'pr-review-hash-face)))
                 ("CrossReferencedEvent"
                  (list
                   (propertize "Mentioned by " 'face 'magit-section-heading)
                   (pr-review--propertize-username .actor.login)
                   (propertize " in " 'face 'magit-section-heading)
                   (pr-review--make-link .source.title .source.url)))))
        (when .createdAt
          (concat
           " - "
           (pr-review--format-timestamp .createdAt))))
      ;; body
      (pcase .__typename
        ("PullRequestCommit"
         (dolist (commit .groupedItems)
           (let-alist commit
             (insert "- "
                     (propertize .commit.abbreviatedOid 'face 'pr-review-hash-face)
                     " "
                     .commit.messageHeadline
                     "\n"))))))
    (insert "\n")))

(defun pr-review--insert-reviewers-info (pr-info)
  "Insert reviewers info for PR-INFO."
  (let ((groups (make-hash-table :test 'equal)))
    (let ((review-requests (let-alist pr-info .reviewRequests.nodes)))
      (puthash "PENDING" (mapcar (lambda (review-request)
                                   (let-alist review-request .requestedReviewer.login))
                                 review-requests)
               groups))
    (mapc (lambda (opinionated-review)
            (let-alist opinionated-review
              (push .author.login (gethash .state groups))))
          (let-alist pr-info .latestOpinionatedReviews.nodes))
    (maphash (lambda (status users)
               (insert (pr-review--propertize-keyword status)
                       ": "
                       (mapconcat #'pr-review--propertize-username users ", "))
               (when (equal status "PENDING")
                 (insert " ")
                 (insert-button
                  "Request Review"
                  'face 'pr-review-button-face
                  'action (lambda (_) (call-interactively #'pr-review-request-reviews))))
               (insert "\n"))
             groups)))

(defun pr-review--insert-assignees-info (pr-info)
  "Insert assignees info for PR-INFO."
  (let-alist pr-info
    (when .assignees.nodes
      (insert (pr-review--propertize-keyword "ASSIGNED")
              ": "
              (mapconcat (lambda (assignee) (pr-review--propertize-username (alist-get 'login assignee)))
                         .assignees.nodes ", ")
              "\n"))))

(defun pr-review--insert-subscription-info (pr-info)
  "Insert subscription info and actions for PR-INFO."
  (let-alist pr-info
    (when .viewerCanSubscribe
      (insert-button .viewerSubscription
                     'face 'pr-review-button-face
                     'action (lambda (_) (call-interactively #'pr-review-update-subscription))))))

(defun pr-review--format-commit-date (str)
  "Format timestamp STR from json, leaving out the year if it is this year."
  (let ((time (date-to-time str)))
    (propertize (format-time-string (if (equal (format-time-string "%Y" time)
                                               (format-time-string "%Y"))
                                        "%b %d, %H:%M"
                                      "%b %d, %Y, %H:%M")
                                    time)
                'face 'pr-review-timestamp-face)))

(defun pr-review--format-commit-dates (authored committed)
  "Format the dates of a commit, given as timestamps from json.
AUTHORED is when it was first written, and COMMITTED is when it was last
rewritten, e.g., by a rebase.  Show COMMITTED only if it is later than
AUTHORED by more than a minute."
  (concat (pr-review--format-commit-date authored)
          (when (and committed
                     (> (- (float-time (date-to-time committed))
                           (float-time (date-to-time authored)))
                        60))
            (concat "  (rewritten " (pr-review--format-commit-date committed) ")"))))

(defun pr-review--insert-commit-section (commits &optional note)
  "Insert commit section for COMMITS, with NOTE at the end of its heading.
COMMITS is a list of (abbrev-sha full-sha title authored committed), where
the last two are timestamps from json, or nil if not known; see
`pr-review--format-commit-dates'.  Dates are lined up in a column."
  (magit-insert-section (pr-review--commit-section 'commit-section-id 'hide)
    (magit-insert-heading (concat (format "Total %d commits" (length commits))
                                  (when note (concat " " note))))
    (let ((title-width (apply #'max 0 (mapcar (lambda (commit) (string-width (nth 2 commit)))
                                              commits))))
      (pcase-dolist (`(,abbrev-sha ,full-sha ,title ,authored ,committed) commits)
        (let ((start (point)))
          (insert (if (or (null pr-review--selected-commits)
                          (member full-sha pr-review--selected-commits))
                      "* "
                    "- ")
                  (propertize abbrev-sha 'face '(pr-review-hash-face pr-review-link-face))
                  " " title)
          (when authored
            (insert (make-string (- title-width (string-width title)) ?\s)
                    "  "
                    (pr-review--format-commit-dates authored committed)))
          (insert "\n")
          ;; the whole line is a button, although only the hash looks like it;
          ;; without a face of its own, text would get the one for buttons
          (add-face-text-property start (point) 'default 'append)
          (make-text-button
           start (point)
           'pr-review-commit full-sha
           'help-echo (if (eq pr-review--forge 'gitlab)
                          "Click to select this commit."
                        "Click to view only this commit, or it and later ones.")
           'action (lambda (_)
                     (if (eq pr-review--forge 'gitlab)
                         (pr-review-select-commit abbrev-sha)
                       (pr-review--select-commit-at full-sha)))))))))

(defun pr-review--insert-check-section (status-check-rollup required-contexts)
  "Insert check section for STATUS-CHECK-ROLLUP and REQUIRED-CONTEXTS."
  (magit-insert-section (pr-review--check-section 'check-section-id)
    (magit-insert-heading (concat (propertize "Check status - " 'face 'magit-section-heading)
                                  (pr-review--propertize-keyword
                                   (or (alist-get 'state status-check-rollup) "UNKNOWN"))))
    ;; for REQUIRED: show "*" instead of "-"
    (let ((required-item-bullet-point (propertize "* " 'pr-review-eldoc-content "Required"))
          (valid-context-or-names (mapcar (lambda (node) (or (alist-get 'context node)
                                                             (alist-get 'name node)))
                                          (let-alist status-check-rollup .contexts.nodes))))
      (mapc (lambda (required-context)
              (unless (member required-context valid-context-or-names)
                (insert required-item-bullet-point
                        (propertize required-context 'face 'pr-review-check-face)
                        ": "
                        (propertize "EXPECTED" 'face 'pr-review-error-state-face)
                        "\n")))
            required-contexts)
      (mapc (lambda (node)
              (let-alist node
                (pcase .__typename
                  ("CheckRun"
                   (insert (concat (if (member .name required-contexts)
                                       required-item-bullet-point
                                     "- ")
                                   (propertize .name 'face 'pr-review-check-face)
                                   ": "
                                   (pr-review--propertize-keyword .status)
                                   (when .conclusion
                                     (concat " - "
                                             (pr-review--propertize-keyword .conclusion)))
                                   (when .title
                                     (concat " - " .title))
                                   "\n")))
                  ("StatusContext"
                   (insert (concat (if (member .context required-contexts)
                                       required-item-bullet-point
                                     "- ")
                                   (propertize .context 'face 'pr-review-check-face)
                                   ": "
                                   (pr-review--propertize-keyword .state)
                                   (when .description
                                     (concat " - " .description))
                                   " "))
                   (when .targetUrl
                     (pr-review--insert-link "Details" .targetUrl))
                   (insert "\n")))))
            (let-alist status-check-rollup .contexts.nodes)))
    (insert "\n")))

(defun pr-review--build-top-comment-id-to-review-thread-map (pr)
  "Build mapping top-comment-id -> review-thread for PR."
  (let ((res (make-hash-table :test 'equal)))
    (mapc (lambda (review-thread)
            (let* ((comments (let-alist review-thread .comments.nodes))
                   (top-comment (elt comments 0))
                   (top-comment-id (alist-get 'id top-comment)))
              (puthash top-comment-id review-thread res)))
          (let-alist pr .reviewThreads.nodes))
    res))

(defun pr-review--get-label-foreground (background-hex)
  "Get the foreground color hex for label based on its BACKGROUND-HEX."
  (when (string-match (rx bol
                          (group (= 2 (any xdigit)))
                          (group (= 2 (any xdigit)))
                          (group (= 2 (any xdigit)))
                          eol)
                      background-hex)
    (let* ((r (string-to-number (match-string 1 background-hex) 16))
           (g (string-to-number (match-string 2 background-hex) 16))
           (b (string-to-number (match-string 3 background-hex) 16)))
      (if (> (+ r g b) 384)
          "#000000"
        "#ffffff"))))

(defun pr-review--insert-labels-info (pr-info)
  "Insert labels and action for PR-INFO."
  (let-alist pr-info
    (when .labels.nodes
      (insert
       "  "
       (mapconcat (lambda (label)
                    (propertize (alist-get 'name label)
                                'face
                                `(:background ,(concat "#" (alist-get 'color label))
                                              :foreground ,(pr-review--get-label-foreground (alist-get 'color label))
                                              :inherit pr-review-label-face)))
                  .labels.nodes " ")))
    (insert "  ")
    (insert-button
     "Edit Labels"
     'face 'pr-review-button-face
     'action (lambda (_) (call-interactively #'pr-review-set-labels)))))

(defun pr-review--insert-review-action-buttons ()
  "Insert text and buttons for review actions."
  (insert "Submit review with action:")
  (dolist (event pr-review--review-actions)
    (insert " ")
    (insert-button event 'face 'pr-review-button-face
                   'action (lambda (_) (pr-review-submit-review event))))
  (insert ", or ")
  (insert-button "COMMENT ONLY" 'face 'pr-review-button-face
                 'action (lambda (_) (pr-review-comment)))
  (insert "\n"))

(defun pr-review--insert-misc-action-buttons ()
  "Insert misc action buttons at the end of page."
  (when (equal (alist-get 'state pr-review--pr-info) "OPEN")
    (insert-button (if (eq t (alist-get 'isDraft pr-review--pr-info))
                       "MARK READY FOR REVIEW"
                     "CONVERT TO DRAFT")
                   'face 'pr-review-button-face
                   'action (lambda (_) (pr-review-toggle-draft)))
    (insert "\n\n")))

(defun pr-review--insert-merge-close-reopen-action-buttons ()
  "Insert text and buttons for merge, close or reopen."
  (insert "Merge pull request with method:")
  (dolist (method pr-review--merge-methods)
    (insert " ")
    (insert-button method 'face 'pr-review-button-face
                   'action (lambda (_) (pr-review-merge method))))
  (when-let ((close-or-reopen-action (pr-review--close-or-reopen-action)))
    (insert ", or ")
    (insert-button (upcase (symbol-name close-or-reopen-action))
                   'face 'pr-review-button-face
                   'action (lambda (_) (pr-review-close-or-reopen))))
  (insert "\n"))

(defun pr-review--is-timeline-items-groupable (item-a item-b)
  "Check if timelineItems ITEM-A and ITEM-B should be grouped."
  (and (equal (alist-get '__typename item-a) (alist-get '__typename item-b))
       (pcase (alist-get '__typename item-a)
         ("PullRequestCommit" t)
         ((or "AssignedEvent"
              "UnassignedEvent"
              "HeadRefForcePushedEvent"
              "ReviewRequestedEvent"
              "ReviewRequestRemovedEvent")
          (and (equal (let-alist item-a .actor.login)
                      (let-alist item-b .actor.login))
               (> 300 (abs (- (float-time (date-to-time (let-alist item-a .createdAt)))
                              (float-time (date-to-time (let-alist item-b .createdAt)))))))))))

(defun pr-review--normalize-group-timeline-items (items)
  "Normalize and group .timelineItems.nodes ITEMS.
Some events can be merged into one item so that
it can be displayed in a single line."
  (let (groups current-group)
    (dolist (item items)
      ;; end current group if:
      ;; current group is not empty and it's not groupable with current item
      (when (and current-group
                 (not (pr-review--is-timeline-items-groupable (car current-group) item)))
        (push (nreverse current-group) groups)
        (setq current-group nil))
      (push item current-group))
    (when current-group
      (push (nreverse current-group) groups)
      (setq current-group nil))

    ;; process each group
    (mapcar (lambda (group)
              ;; use the last item of the group as the result item,
              ;; with additional property groupedItems
              (let (res)
                (setq res (cons `(groupedItems . ,group)
                                (car (last group))))
                res))
            (nreverse groups))))

(defun pr-review--insert-timeline-heading (&optional shown total)
  "Insert the heading of the timeline.
SHOWN is the number of events we have, of the TOTAL number in the PR; if
they are nil, show no numbers.  This is a section of its own, next to the
ones of the events rather than around them.  It is always present, and is
the only line we add that starts with \"Timeline\", so that it can be
searched for."
  (magit-insert-section (pr-review--timeline-section 'timeline-section-id)
    (magit-insert-heading
      (cond ((null shown) "Timeline")
            ((< shown total) (format "Timeline (last %d of %d events)" shown total))
            (t (format "Timeline (%d %s)" shown (if (= 1 shown) "event" "events")))))))

(defun pr-review--insert-pr-body (pr diff)
  "Insert main body of PR with DIFF."
  (let ((top-comment-id-to-review-thread
         (pr-review--build-top-comment-id-to-review-thread-map pr))
        (timeline-items
         (pr-review--normalize-group-timeline-items (let-alist pr .timelineItems.nodes)))
        (status-check-rollup (let-alist
                                 (nth 0 (let-alist pr .latestCommits.nodes))
                               .commit.statusCheckRollup)))
    (let-alist pr
      (pr-review--insert-link .url .url)
      (insert "\n"
              (propertize .baseRefName 'face 'pr-review-branch-face)
              " <- "
              (propertize .headRefName 'face 'pr-review-branch-face))
      (pr-review--insert-labels-info pr)
      (insert "\n")
      (when (eq t .isDraft)
        (insert-button "DRAFT" 'face '(pr-review-error-state-face pr-review-link-face)
                       'action (lambda (_) (pr-review-toggle-draft)))
        (insert " - "))
      (insert (pr-review--propertize-keyword .state)
              (if (equal .state "OPEN")
                  (concat " - " (pr-review--propertize-keyword .mergeable))
                "")
              " - "
              (propertize (concat "@" .author.login) 'face 'pr-review-author-face)
              " - "
              (pr-review--format-timestamp .createdAt)
              " - ")
      (pr-review--insert-subscription-info pr)
      (insert "\n\n")
      (pr-review--insert-reviewers-info pr)
      (pr-review--insert-assignees-info pr)
      (insert "\n")
      (magit-insert-section section (pr-review--description-section .id)
        (oset section body .body)
        (oset section updatable .viewerCanUpdate)
        (oset section reaction-groups .reactionGroups)
        (magit-insert-heading "Description")
        (pr-review--insert-html .bodyHTML)
        (pr-review--maybe-insert-reactions .reactionGroups))
      (insert "\n")
      (pr-review--insert-timeline-heading (length .timelineItems.nodes)
                                          .timelineItems.filteredCount)
      ;; normally everything is fetched, but that can fail
      (when (eq t .timelineItems.pageInfo.hasPreviousPage)
        (insert (propertize "[older events could not be loaded; refresh to try again]\n"
                            'face 'pr-review-error-state-face)))
      (when (eq t .reviewThreads.pageInfo.hasNextPage)
        (insert (propertize (format "[only the first %d of %d review threads could be loaded; refresh to try again]\n"
                                    (length .reviewThreads.nodes) .reviewThreads.totalCount)
                            'face 'pr-review-error-state-face))))
    (dolist (timeline-item timeline-items)
      (pcase (alist-get '__typename timeline-item)
        ("PullRequestReview"
         (pr-review--insert-review-section timeline-item top-comment-id-to-review-thread))
        ("IssueComment"
         (pr-review--insert-comment-section timeline-item))
        (_ (pr-review--insert-misc-event-section timeline-item))))
    (insert "\n")
    (let ((required-contexts (let-alist pr .baseRef.refUpdateRule.requiredStatusCheckContexts)))
      (when (or status-check-rollup required-contexts)
        (pr-review--insert-check-section status-check-rollup required-contexts)
        (insert "\n")))
    (let-alist pr
      (when .commits.nodes
        (pr-review--insert-commit-section
         (mapcar (lambda (n) (let-alist n (list .commit.abbreviatedOid .commit.oid
                                               .commit.messageHeadline
                                               .commit.authoredDate .commit.committedDate)))
                 .commits.nodes)
         "(oldest first)")
        (insert "\n")))
    (magit-insert-section (pr-review--diff-section)
      (magit-insert-heading
        (let-alist pr
          (concat (apply #'format "Files changed (%s files; %s additions, %s deletions)"
                         (if pr-review--selected-commits
                             (pr-review--diff-stats diff)
                           (list (length .files.nodes)
                                 (apply #'+ (mapcar (lambda (x) (alist-get 'additions x)) .files.nodes))
                                 (apply #'+ (mapcar (lambda (x) (alist-get 'deletions x)) .files.nodes)))))
                  (when pr-review--selected-commits
                    (format " - Only viewing selected %d commits (refresh to view all)"
                            (length pr-review--selected-commits))))))
      (when pr-review--selected-commits
        (when-let* ((note (pr-review--threads-not-shown-note diff)))
          (insert (propertize note 'face 'pr-review-info-state-face))))
      (pr-review--insert-diff (pr-review--expand-diff-for-threads diff)))
    (insert "\n")
    (pr-review--insert-misc-action-buttons)
    (pr-review--insert-review-action-buttons)
    (pr-review--insert-merge-close-reopen-action-buttons)
    (pr-review--insert-in-diff-review-thread-links)
    (dolist (context (let-alist status-check-rollup .contexts.nodes))
      (when (equal (alist-get '__typename context) "CheckRun")
        (mapc 'pr-review--insert-in-diff-checkrun-annotation
              (let-alist context .annotations.nodes))))))

(cl-defmethod pr-review--insert-pr (pr diff)
  "Insert pr buffer with PR and DIFF."
  (magit-insert-section section (pr-review--root-section)
    (let-alist pr
      (oset section title .title)
      (oset section updatable .viewerCanUpdate)
      (magit-insert-heading
        (propertize (alist-get 'title pr) 'face 'pr-review-title-face)))
    (insert "\n")
    (pr-review--insert-pr-body pr diff)))


(provide 'pr-review-render)
;;; pr-review-render.el ends here
