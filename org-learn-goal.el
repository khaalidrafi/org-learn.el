;;; org-learn-goal.el --- Initialize learning goals from plan files -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Khalid

;; Author: Khalid
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (org "9.0"))
;; Keywords: org, learning, goals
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

;; The goal-import lane (specs/019-goal-import.org): a web-based AI
;; and org-learn share ONE plan format -- the spec 015 shape (a
;; level-1 "Plan:" TODO root with a :GOAL: property, level-2
;; milestone headings, level-3 task headings).  The web AI generates
;; the plan file in a chat (the org-learn goal skill documents the
;; format for AI assistants); back in Emacs, `org-learn-goal-import'
;; reads it, saves it under `org-learn-goal-plans-directory' and
;; offers the drill flow over the saved tree.  The learning loop then
;; continues with the usual Learn keys: C-c l r reviews what is due,
;; C-c l P writes :LEARN_PROGRESS: progress back onto the goal plan.
;;
;; Re-imports never clobber progress: an existing plan file is only
;; overwritten after confirmation, so the DONE states and
;; :LEARN_PROGRESS: properties a continued goal carries survive a
;; fresh generation from the web AI.

;;; Code:

(require 'org)
(require 'subr-x)
(require 'org-learn)

(defgroup org-learn-goal nil
  "Initialize learning goals from plan files generated elsewhere."
  :group 'org-learn
  :prefix "org-learn-")

(defcustom org-learn-goal-download-directory "~/Downloads"
  "Default directory `org-learn-goal-import' reads plan files from.
This is where a browser saves the file a web-based AI generated.
It is only the starting directory of the interactive file prompt;
every readable location works."
  :type 'directory
  :group 'org-learn-goal)

(defcustom org-learn-goal-plans-directory "~/org/goals"
  "Directory `org-learn-goal-import' saves imported goal plans under.
Created on first import; one Org file per goal, named after the
goal's slug.  With `org-learn-review-scope' set to `directory',
plans saved under the `org-learn-file' directory tree roll up into
the dashboard and the discipline engine with the rest."
  :type 'directory
  :group 'org-learn-goal)

(defconst org-learn-goal--root-prefix "Plan: "
  "Root heading title prefix of the goal plan format (spec 015).")

(defconst org-learn-goal--default-source "web"
  "Default :SOURCE: label of an imported goal plan.")

(defun org-learn-goal--find-root ()
  "Return the position of the first level-1 \"Plan:\" heading.
The heading search runs over the current buffer; the title after
the TODO keyword decides, so a non-Plan level-1 heading is skipped
and the first \"Plan:\" root wins."
  (save-excursion
    (goto-char (point-min))
    (let ((found nil))
      (while (and (not found)
                  (re-search-forward "^\\* " nil t))
        (when (string-prefix-p org-learn-goal--root-prefix
                              (org-get-heading t t t t))
          (setq found (line-beginning-position))))
      found)))

(defun org-learn-goal--root-goal (root)
  "Return the goal of the plan root heading at position ROOT.
The root's :GOAL: property wins; otherwise the title text after
the \"Plan: \" prefix.  The result is trimmed, so a bare
\"Plan:\" root yields the empty string."
  (org-with-point-at root
    (let ((title (org-get-heading t t t t)))
      (string-trim
       (or (org-entry-get root "GOAL")
           (and (string-prefix-p org-learn-goal--root-prefix title)
                (substring title
                           (length org-learn-goal--root-prefix))))))))

(defun org-learn-goal--headings-at (level)
  "Return the TODO heading titles at LEVEL in the narrowed buffer.
Document order; headings without a TODO keyword are skipped (the
spec 015 format law: milestones and tasks are TODO headings).  The
caller narrows to the plan root's subtree."
  (let ((titles nil))
    (org-map-entries
     (lambda ()
       (when (and (org-get-todo-state)
                  (= (org-outline-level) level))
         (push (org-get-heading t t t t) titles))))
    (nreverse titles)))

(defun org-learn-goal--parse (file)
  "Parse the goal plan FILE and return a plist of its contents.
The plist carries :goal (the root's :GOAL: property, else the root
title after the \"Plan: \" prefix), :source (the root's :SOURCE:
property, else \"web\"), :milestones (the level-2 heading titles
in document order), :tasks (the level-3 heading titles) and :text
\(the file's full text) -- the spec 015 plan shape, parsed in a
temp buffer so FILE is never visited.  A missing FILE, a file with
no level-1 \"Plan:\" root, a bare root with no goal text or a root
with no level-2 milestone headings each signals a `user-error'
with the reason, so the import command stops before anything is
written."
  (unless (and file (file-exists-p file))
    (user-error "org-learn: Goal plan file not found: %s" file))
  (with-temp-buffer
    (insert-file-contents file)
    (let ((org-inhibit-startup t))
      (delay-mode-hooks (org-mode)))
    (let ((root (org-learn-goal--find-root)))
      (unless root
        (user-error
         "org-learn: No \"Plan:\" root heading in %s -- the goal plan format is a level-1 \"* TODO Plan: <goal>\" heading with level-2 milestones"
         file))
      (let ((goal (org-learn-goal--root-goal root))
            (text (buffer-string)))
        (when (string-empty-p goal)
          (user-error "org-learn: No goal in the plan root heading of %s"
                      file))
        (save-restriction
          (narrow-to-region
           root
           (org-with-point-at root (org-end-of-subtree t)))
          (let ((milestones (org-learn-goal--headings-at 2))
                (tasks (org-learn-goal--headings-at 3)))
            (unless milestones
              (user-error
               "org-learn: Plan for \"%s\" has no level-2 milestone headings"
               goal))
            (list :goal goal
                  :source (or (org-entry-get root "SOURCE")
                              org-learn-goal--default-source)
                  :milestones milestones
                  :tasks tasks
                  :text text)))))))

(defun org-learn-goal--slug (goal)
  "Return GOAL as a filename-safe slug.
Runs of characters that are neither letters nor digits collapse to
single dashes; the result is downcased, trimmed of edge dashes and
capped at 60 characters.  \"goal\" when nothing survives."
  (let* ((clean (downcase goal))
         (clean (replace-regexp-in-string "[^[:alnum:]]+" "-" clean))
         (clean (string-trim clean "-" "-")))
    (if (string-empty-p clean)
        "goal"
      (substring clean 0 (min (length clean) 60)))))

(defun org-learn-goal--plan-file (goal)
  "Return the default plan file path for GOAL.
`org-learn-goal-plans-directory' plus the goal's slug plus \".org\"."
  (expand-file-name (concat (org-learn-goal--slug goal) ".org")
                    org-learn-goal-plans-directory))

;; The autoload for this command lives in org-learn.el (spec 006
;; autoload precedent).
(defun org-learn-goal-import (file &optional output-file)
  "Initialize a new learning goal from the web-AI plan FILE.
FILE holds the plan format a web-based AI generates -- the spec
015 shape: a level-1 \"* TODO Plan: <goal>\" root with a :GOAL:
property, level-2 milestone headings and level-3 task headings.
The plan is saved under `org-learn-goal-plans-directory' (created
when missing) unless OUTPUT-FILE overrides the destination; an
existing plan file is only overwritten after confirmation, so the
progress a continued goal carries (:LEARN_PROGRESS: properties,
DONE states) survives re-imports from the web AI.  After saving,
the drill flow is offered over the saved tree
\(org-learn-plan-from-roadmap': one :drill: review item per
milestone).  The loop then continues with the usual Learn keys:
\\<org-learn-mode-map>\\[org-learn-review] reviews what is due,
\\<org-learn-mode-map>\\[org-learn-progress-report] writes progress
back onto the goal plan.  Return the plan file.  Interactively,
FILE is prompted
for starting in `org-learn-goal-download-directory'."
  (interactive
   (list (read-file-name
          "Import learning goal from file: "
          (when (file-directory-p org-learn-goal-download-directory)
            (expand-file-name org-learn-goal-download-directory)))))
  (let* ((parse (org-learn-goal--parse file))
         (goal (plist-get parse :goal))
         (dest (or output-file (org-learn-goal--plan-file goal)))
         (write (or (not (file-exists-p dest))
                    (y-or-n-p
                     (format "Overwrite the existing plan %s? " dest)))))
    (when write
      (make-directory (file-name-directory dest) t)
      (write-region (plist-get parse :text) nil dest nil 'quiet))
    (let ((buffer (find-file-noselect dest)))
      (unwind-protect
          (when (y-or-n-p "Plan :drill: review items from the goal now? ")
            (with-current-buffer buffer
              (goto-char (point-min))
              (org-learn-plan-from-roadmap))
            (when (called-interactively-p 'any)
              (pop-to-buffer buffer)))
        (unless (called-interactively-p 'any)
          (kill-buffer buffer))))
    (if write
        (message
         "org-learn: goal \"%s\" imported to %s (%d milestones, %d tasks) -- C-c l r reviews, C-c l P tracks progress"
         goal dest
         (length (plist-get parse :milestones))
         (length (plist-get parse :tasks)))
      (message
       "org-learn: kept the existing %s (progress preserved) -- C-c l r reviews, C-c l P tracks progress"
       dest))
    dest))

(provide 'org-learn-goal)
;;; org-learn-goal.el ends here
