;;; org-learn.el --- Org-based learning helper -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Khalid

;; Author: Khalid
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (org "9.0") (org-roadmap "0.1"))
;; Keywords: org, learning
;; URL: https://github.com/khaalidrafi/org-learn.el

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; org-learn.el is an Org-based learning helper: learning material lives
;; in Org files and the package helps you capture, review and grow it.
;;
;; STATUS: the capture -> review -> grow loop is complete (capture,
;; review, drill, AI tutor, dashboard, mastery growth areas, roadmap
;; bridge, one keymap, quickstart, evidence study techniques,
;; discipline, notifications/widgets, goal import); the team layer
;; runs on the agent-team kit -- see BOOTSTRAP-PROMPT.org, README.org
;; and agent-team/.
;;
;; DEPENDENCY: org-roadmap is a REAL dependency since spec 006
;; (Owner order 2026-11-01 18:28Z: "org-learn should depend on
;; org-roadmap for planning, progress etc." -- this supersedes the
;; old boundary law).  It is declared in Package-Requires, the bridge
;; commands are autoloaded at the end of this file, and the feature
;; itself is only required lazily inside those commands
;; (org-learn-roadmap.el), so this core file still loads under CI -Q
;; when org-roadmap is absent.

;;; Code:

;; Load-path bootstrap for direct loads.  Loading this file directly
;; (`emacs -Q -l org-learn.el', `M-x load-file', `eval-buffer' from a
;; checkout) puts no directory on `load-path', so the sibling feature
;; files (org-learn-review.el & co) required below are unfindable and
;; the load aborts with "Cannot open load file: org-learn-review".
;; Push this file's own directory once; package.el, `use-package :vc'
;; and `:load-path' installs already carry the identical directory on
;; `load-path', and `add-to-list' deduplicates those exact entries.
;; Restored 2026-11-23: a merge had dropped it and CI's Drop-in load
;; gate (added for the Owner's 2026-11-12 report) went red.
(add-to-list 'load-path
             (file-name-directory
              (or load-file-name buffer-file-name default-directory)))

(require 'org)
(require 'subr-x)
(require 'thingatpt)

(defgroup org-learn nil
  "Org-based learning helper."
  :group 'org
  :prefix "org-learn-")

(defcustom org-learn-file "learn.org"
  "Default Org file where org-learn keeps learning notes."
  :type 'file
  :group 'org-learn)

(defconst org-learn--title-max 60
  "Maximum capture title length before an ellipsis is appended.")

(defconst org-learn--file-header
  "#+TITLE: Learning notes\n\n"
  "Minimal Org header written when the notes file is created.")

;;;###autoload
(defun org-learn-open ()
  "Open the org-learn notes file."
  (interactive)
  (find-file org-learn-file))

;;; Spec 001 -- capture (specs/001-capture.org).

(defun org-learn--truncate-title (title)
  "Truncate TITLE to `org-learn--title-max' with an ellipsis.
TITLE is trimmed of surrounding whitespace; nil becomes the empty
string.  Long titles lose their tail and end with \"...\"."
  (let ((title (string-trim (or title ""))))
    (if (<= (length title) org-learn--title-max)
        title
      (concat (substring title 0 (- org-learn--title-max 3)) "..."))))

(defun org-learn--default-title ()
  "Return the default title for a new capture.
The active region wins over the thing at point; the result is
collapsed to a single line and truncated (see
`org-learn--truncate-title')."
  (let ((raw (if (use-region-p)
                 (buffer-substring-no-properties
                  (region-beginning) (region-end))
               (thing-at-point 'symbol t))))
    (org-learn--truncate-title
     (and raw (string-trim (replace-regexp-in-string "[ \t\n\r]+" " " raw))))))

(defun org-learn--iso8601-now ()
  "Return the current time as a sorting-safe ISO-8601 timestamp."
  (format-time-string "%Y-%m-%dT%H:%M:%S%:z"))

(defun org-learn--format-entry (title &optional body)
  "Return the Org text for a TODO heading TITLE with optional BODY.
BODY must already be indented as heading body text, without a
trailing newline; a CREATED property drawer is always included."
  (concat "* TODO " title
          "\n  :PROPERTIES:\n  :CREATED: " (org-learn--iso8601-now)
          "\n  :END:\n"
          (if (and body (not (string= body ""))) (concat body "\n") "")))

(defun org-learn--indent-block (text)
  "Return TEXT with every non-blank line indented two spaces.
Leading and trailing blank lines are removed, so the result fits
under a heading as its body."
  (with-temp-buffer
    (insert (string-trim text))
    (goto-char (point-min))
    (while (not (eobp))
      (unless (looking-at-p "[ \t]*$")
        (insert "  "))
      (forward-line 1))
    (string-trim-right (buffer-string))))

(defun org-learn--append-entry (entry)
  "Append ENTRY text to `org-learn-file'.
When the file is missing or empty it is created with the minimal
header from `org-learn--file-header', written exactly once.  The
file is never visited: the work happens in a temp buffer, so no
orphan buffer is left behind."
  (let ((file (expand-file-name org-learn-file))
        (exists (file-exists-p org-learn-file)))
    (with-temp-buffer
      (when exists
        (insert-file-contents file))
      (goto-char (point-max))
      (unless (bolp)
        (insert "\n"))
      (when (or (not exists) (bobp))
        (insert org-learn--file-header))
      (insert entry)
      (write-region (point-min) (point-max) file nil 'quiet))))

;;;###autoload
(defun org-learn-capture (&optional title)
  "Capture a learning note titled TITLE into `org-learn-file'.
Appends a TODO heading with a CREATED property; the notes file is
created with a minimal header when missing and the header is
never duplicated.  Interactively, TITLE is prompted for and
defaults to the region or the thing at point, truncated."
  (interactive
   (list (read-string "Learning note title: " nil nil
                      (org-learn--default-title))))
  (let ((title (string-trim (or title (org-learn--default-title) ""))))
    (when (string= title "")
      (setq title "Untitled"))
    (org-learn--append-entry
     (org-learn--format-entry (org-learn--truncate-title title)))))

;;;###autoload
(defun org-learn-capture-from-region (beg end &optional title)
  "Capture the region BEG..END as the body of a new learning note.
The region text is indented as the heading body below the TODO
heading.  Interactively this requires an active region and prompts
for TITLE (default: the region text, truncated)."
  (interactive
   (progn
     (unless (use-region-p)
       (user-error "No active region; mark the text to capture first"))
     (list (region-beginning) (region-end)
           (read-string "Learning note title: " nil nil
                        (org-learn--default-title)))))
  (let ((title (string-trim (or title (org-learn--default-title) ""))))
    (when (string= title "")
      (setq title "Untitled"))
    (org-learn--append-entry
     (org-learn--format-entry (org-learn--truncate-title title)
                              (org-learn--indent-block
                               (buffer-substring-no-properties beg end))))))

;;; Spec 006 -- roadmap bridge autoloads (specs/006-roadmap-bridge.org).

;; The bridge lives in org-learn-roadmap.el and requires org-roadmap
;; lazily inside its commands (dependency law: the core loads without
;; the feature present), so these autoloads are all org-learn.el
;; declares about it.

;;;###autoload
(autoload 'org-learn-plan-from-roadmap "org-learn-roadmap"
  "Ensure a :drill: review item per topic of the roadmap TODO tree." t)

;;;###autoload
(autoload 'org-learn-progress-report "org-learn-roadmap"
  "Write :LEARN_PROGRESS: per roadmap node and show the report." t)

;;;###autoload
(autoload 'org-learn-roadmap-import "org-learn-roadmap"
  "Import a roadmap.sh roadmap, then offer to plan review items." t)

;;;###autoload
(autoload 'org-learn-roadmap-refresh-list "org-learn-roadmap"
  "Refresh the roadmap.sh list cache of org-roadmap." t)

;;; Spec 008 -- one-keymap entry point autoloads (specs/008-learn-mode.org).

;; org-learn-mode.el is the single keymap over the whole loop; it binds
;; the sibling commands lazily (autoload-style), so this core file
;; never requires it.

;;;###autoload
(autoload 'org-learn-mode "org-learn-mode"
  "One keymap for the whole org-learn learning loop, in Org buffers." t)

;;;###autoload
(autoload 'global-org-learn-mode-everywhere "org-learn-mode"
  "Enable `org-learn-mode' in every Org buffer." t)

;;;###autoload
(autoload 'org-learn-mode-help "org-learn-mode"
  "Pop up a temporary window listing every key of `org-learn-mode-keymap-prefix'." t)

;;; Spec 010 -- quickstart wizard autoload (specs/010-quickstart.org).

;;;###autoload
(autoload 'org-learn-quickstart "org-learn-quickstart"
  "Walk a new user from zero to the full loop: file, capture, review, tour." t)

;;; The spec 019 goal-import lane was folded back (Owner order,
;;; Discord 2026-12-07): a web-AI plan is a roadmap file the
;;; EXISTING import reads (org-learn-roadmap-import, C-c l R); no
;;; separate goal feature exists.

(provide 'org-learn)
;; Spec 002 -- review scheduling lives in org-learn-review.el (one
;; feature per file, AGENTS.md).  org-learn is provided first so the
;; require below cannot recurse.
(require 'org-learn-review)
;;; org-learn.el ends here
