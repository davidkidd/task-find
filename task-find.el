;;; task-find.el --- Project task search and highlighting -*- lexical-binding: t; -*-

;; Copyright (C) 2025  David Kidd
;; Author: David Kidd <david@backstrip.net>
;; Version: 1.0.0
;; Package-Requires: ((emacs "26.1") (rg "2.3.0") (transient "0.3.7"))
;; Keywords: tools, convenience
;; URL: https://github.com/davidkidd/task-find/

;; This file is NOT part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed WITHOUT ANY WARRANTY; without even the
;; implied warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
;; See the GNU General Public License for more details.

;;; Commentary:

;; task-find provides project-wide searching and highlighting of task
;; annotations using ripgrep. It supports multiple task categories (TODO,
;; FIXME, HACK, or custom), optional tag filters, AND/OR logic, saved
;; searches, and a transient UI.
;;
;; FEATURES
;;   • Ripgrep-based search across your project
;;   • Tag filtering with AND/OR
;;   • Saved searches
;;   • Transient UI for interactive searching
;;   • Minor mode for category/tag highlighting
;;
;; USAGE
;;   M-x task-find-menu
;;     Full-featured transient interface including tags, AND/OR mode,
;;     and saved searches.
;;
;;   M-x task-find-search
;;     Skip menu and quick search across project (choose category; no tags).
;;
;;   M-x task-find-search-saved
;;     Invoke a saved search.
;;
;;   M-x task-find-hl-mode
;;     Highlight task categories and their tags (scope is configurable).
;;
;;   M-x global-task-find-hl-mode
;;     Enable highlighting automatically in programming and text buffers.
;;
;; SYNTAX
;;   Categories must be uppercase:
;;       TODO, FIXME, HACK
;;
;;   Optional tags follow in square brackets, directly after category:
;;       TODO[urgent, Bob]
;;       HACK[bob,pathfinding]
;;
;;   Tags are case-insensitive.
;;
;; EXAMPLES
;;   TODO: refactor this function
;;   FIXME[performance]: optimise this query
;;   HACK[technical-debt,Alice]: remove before release

;;; Code:

(require 'project)
(require 'subr-x)
(require 'rg)
(require 'transient)

(defgroup task-find nil
  "Project-wide task annotation search and highlighting."
  :group 'tools
  :prefix "task-find-")

(defcustom task-find-saved-searches nil
  "List of saved task searches.

Each element has the form:

  (LABEL CATEGORY TAG-MODE TAGS)

- LABEL    : A human-readable name for completing-read.
- CATEGORY : A string matching one of `task-find-categories',
             or \"ALL\"/\"\" meaning all categories.
- TAG-MODE : Either `and' or `or'.
- TAGS     : Raw tag expression string as typed in the menu.

TAGS may be either:
  - comma-separated tags, e.g. \"urgent,bob,!alice,re:^BUG-[0-9]+\", OR
  - block-regex mode: \"blockre:<PCRE2>\" which matches the entire
    tag block content (inside [...]) as one string.

You can edit this via `M-x customize-group RET task-find RET'."
  :type '(repeat
          (list :tag "Saved search"
                (string :tag "Label")
                (string :tag "Category (empty or ALL = all categories)")
                (choice :tag "Tag mode"
                        (const :tag "AND (all tags must match)" and)
                        (const :tag "OR (any tag may match)" or))
                (string :tag "Tags (comma-separated, or blockre:<expr>)")))
  :group 'task-find)

(defun task-find--saved-search-labels ()
  "Return list of labels from `task-find-saved-searches'."
  (mapcar #'car task-find-saved-searches))

(defun task-find--find-saved-search (label)
  "Return saved search tuple (CATEGORY TAG-MODE TAGS) for LABEL.

Signals a `user-error' if LABEL is not found."
  (let ((entry (assoc label task-find-saved-searches)))
    (unless entry
      (user-error "No saved search named %S" label))
    (let ((cat  (nth 1 entry))
          (mode (nth 2 entry))
          (tags (nth 3 entry)))
      (list cat
            (if (memq mode '(and or)) mode 'and)
            (or tags "")))))

(defun task-find--normalise-saved-kind (category)
  "Convert saved CATEGORY string into a KIND understood by `task-find-search'."
  (let ((cat (string-trim (or category ""))))
    (if (or (string-empty-p cat)
            (string-equal cat "ALL"))
        'all
      cat)))

(defun task-find--negated-tag-p (s)
  "Return non-nil if tag S is negated with a leading !."
  (and (stringp s)
       (string-prefix-p "!" s)
       (> (length s) 1)))

(defun task-find--strip-negation (s)
  "Remove leading ! from tag S."
  (if (task-find--negated-tag-p s)
      (substring s 1)
    s))

(defun task-find--block-regex-p (s)
  "Return non-nil if S selects block-regex mode via a leading \"blockre:\"."
  (and (stringp s)
       (string-prefix-p "blockre:" (string-trim-left s))))

(defun task-find--extract-block-regex (s)
  "Extract the raw block regex from S after \"blockre:\"."
  (string-trim (substring (string-trim-left s) (length "blockre:"))))

(defun task-find--set-categories (sym value)
  "Setter for `task-find-categories' that also rebuilds the menu.
SYM is the custom variable and VALUE is its new value."
  (set-default sym value)
  (when (and (fboundp 'task-find-menu)
             (fboundp 'task-find--rebuild-menu-categories))
    (task-find--rebuild-menu-categories)))

(defcustom task-find-categories '("TODO" "FIXME" "HACK")
  "Task categories to search for.
Categories must be uppercase for syntax highlighting to work."
  :type '(repeat string)
  :group 'task-find
  :set #'task-find--set-categories)

(defcustom task-find-highlight-scope 'comments-only
  "Where `task-find-hl-mode' should apply highlighting."
  :type '(choice
          (const :tag "Comments and docstrings" comments-and-docstrings)
          (const :tag "Comments only"           comments-only)
          (const :tag "Everywhere"              everywhere)
          (const :tag "Custom predicate"        custom))
  :group 'task-find)

(defcustom task-find-highlight-custom-predicate nil
  "Predicate used when `task-find-highlight-scope' is `custom'."
  :type '(choice
          (const :tag "None (use default logic)" nil)
          (function :tag "Predicate function"))
  :group 'task-find)

(defface task-find-face-category
  '((t :weight bold))
  "Face for task categories (TODO, FIXME, HACK)."
  :group 'task-find)

(defface task-find-face-tag
  '((t :weight bold))
  "Face for tag content inside square brackets."
  :group 'task-find)

;;; ------------------------------------------------------------------
;;; Core search functionality
;;; ------------------------------------------------------------------

(defun task-find--check-rg ()
  "Ensure ripgrep is available, error if not."
  (unless (executable-find "rg")
    (error "Ripgrep (rg) not found. Install and ensure Emacs can find it.")))

(defun task-find--project-root ()
  "Return the current project root or default directory."
  (or (when (fboundp 'project-current)
        (when-let ((proj (project-current nil)))
          (project-root proj)))
      (locate-dominating-file default-directory ".git")
      default-directory))

(defun task-find--escape-tag (s)
  "Escape string S for literal matching in PCRE2 regex."
  (replace-regexp-in-string "[\\[\\](){}.+*?^$|\\\\]" "\\\\\\&" (string-trim s)))

(defun task-find--regex-tag-p (s)
  "Return non-nil if S should be treated as a regex tag.
Tags starting with \"re:\" are interpreted as regular expressions."
  (and (stringp s) (string-prefix-p "re:" s)))

(defun task-find--tag-to-regex (s)
  "Return a regex fragment for tag S.

Tags starting with \"re:\" are treated as raw regex (without the prefix).
Other tags are escaped literally and surrounded with word boundaries."
  (if (task-find--regex-tag-p s)
      (substring s 3)
    (format "\\b%s\\b" (task-find--escape-tag s))))

(defun task-find--regex (kind tags &optional and-mode)
  "Build PCRE2 regex for KIND with optional TAGS.

Modes:

1) Block-regex mode:
   If TAGS begins with \"blockre:\", the remainder is treated as a single
   PCRE2 regex that is matched against the *entire* tag block content
   (everything inside the square brackets) as one string.

2) Normal tag mode:
   - Comma-separated tags.
   - \"re:\" tags are treated as raw regex fragments.
   - \"!tag\" negates a tag (must not appear).
   - AND-MODE non-nil => all positive tags must match.
     AND-MODE nil     => any positive tag may match.

Negated-only tags (e.g. \"!bob\") match:
  - items with no tag list at all, AND
  - items with a tag list that does not contain the negated tag(s)."
  (let* ((cat (cond
               ((eq kind 'all)
                (format "(?:%s)" (string-join task-find-categories "|")))
               ((stringp kind) kind)
               ((numberp kind) (nth kind task-find-categories))
               (t (error "Unknown kind: %S" kind))))
         (tags (or tags "")))

    ;; BLOCK-REGEX MODE
    (if (task-find--block-regex-p tags)
        (let* ((user (task-find--extract-block-regex tags))
               (catword (format "\\b%s\\b" cat)))
          (when (string-empty-p user)
            (user-error "blockre: requires a non-empty regex"))
          ;; Apply user regex to the entire tag-block content.
          (format "%s\\[(?i:%s)\\]" catword user))

      ;; NORMAL TAG MODE
      (let* ((raw-tags (split-string tags "," t "[ \t\n\r]+"))
             (pos-tags nil)
             (neg-tags nil))

        (dolist (tag raw-tags)
          (if (task-find--negated-tag-p tag)
              (push (task-find--strip-negation tag) neg-tags)
            (push tag pos-tags)))

        (setq pos-tags (nreverse pos-tags)
              neg-tags (nreverse neg-tags))

        (cond
         ((and (null pos-tags) (null neg-tags))
          (format "\\b%s(?:\\[[^]]*\\])?" cat))

         (t
          (let* ((pos-frags (mapcar #'task-find--tag-to-regex pos-tags))
                 (neg-frags (mapcar #'task-find--tag-to-regex neg-tags))
                 (neg-lookaheads
                  (mapconcat
                   (lambda (frag)
                     (format "(?![^]]*(?i:%s))" frag))
                   neg-frags
                   "")))

            (cond
             (pos-tags
              (let ((pos-lookaheads
                     (if and-mode
                         (mapconcat
                          (lambda (frag)
                            (format "(?=[^]]*(?i:%s))" frag))
                          pos-frags
                          "")
                       (format "(?=[^]]*(?i:%s))"
                               (string-join pos-frags "|")))))
                (format "\\b%s\\[%s%s[^]]*\\]"
                        cat
                        pos-lookaheads
                        neg-lookaheads)))

             (neg-tags
              (let ((catword (format "\\b%s\\b" cat)))
                (format
                 "(?:%s(?!\\[)|%s\\[%s[^]]*\\])"
                 catword
                 catword
                 neg-lookaheads)))))))))))

(defun task-find--unknown-kind-p (kind)
  "Return non-nil if KIND refers to a category not present in `task-find-categories'."
  (cond
   ((eq kind 'all) nil)
   ((stringp kind)
    (and (not (string-equal kind "ALL"))
         (not (member kind task-find-categories))))
   ((numberp kind)
    (not (nth kind task-find-categories)))
   (t t)))

(defun task-find--run (kind tags and-mode)
  "Execute ripgrep search for KIND with TAGS using AND-MODE logic."
  (task-find--check-rg)
  (when (task-find--unknown-kind-p kind)
    (display-warning
     'task-find
     (format "Category %S is not present in `task-find-categories`; search still runs using this literal name."
             kind)
     :warning))
  (let* ((root  (task-find--project-root))
         (regex (task-find--regex kind tags and-mode)))
    (rg-run regex "everything" root nil nil '("--pcre2"))
    (run-with-timer
     0.1 nil
     (lambda ()
       (when-let ((buf (get-buffer "*rg*")))
         (pop-to-buffer buf))))))

;;;###autoload
(defun task-find-search (&optional kind tags and-mode)
  "Search project for task categories."
  (interactive
   (list
    (let* ((choices (cons "ALL" task-find-categories))
           (kind-str (completing-read "Category: " choices nil t nil nil "ALL")))
      (if (string= kind-str "ALL") 'all kind-str))
    nil
    t))
  (unless kind
    (setq kind 'all))
  (setq tags (or tags ""))
  (when (and (not (called-interactively-p 'interactive))
             (eq and-mode nil))
    (setq and-mode task-find--and-mode))
  (task-find--run kind tags and-mode))

;;;###autoload
(defun task-find-search-saved (label)
  "Run a saved task search selected by LABEL."
  (interactive
   (list
    (let ((labels (task-find--saved-search-labels)))
      (unless labels
        (user-error "No saved searches configured."))
      (completing-read "Saved search: " labels nil t))))
  (pcase-let* ((`(,cat ,mode ,tags) (task-find--find-saved-search label))
               (kind     (task-find--normalise-saved-kind cat))
               (and-mode (eq mode 'and)))
    (setq task-find--current-kind kind
          task-find--and-mode     and-mode)
    (task-find--set-tags-from-string tags)
    (task-find--run kind tags and-mode)))

;;; ------------------------------------------------------------------
;;; Syntax highlighting
;;; ------------------------------------------------------------------

(defvar-local task-find--font-lock-regex nil
  "Buffer-local regex matching categories with optional tags.")

(defun task-find--in-comment-or-doc-p ()
  "Return non-nil if point is in a comment or docstring."
  (let* ((ppss (syntax-ppss))
         (in-comment (nth 4 ppss))
         (in-string  (nth 3 ppss))
         (face (or (get-text-property (point) 'face)
                   (get-text-property (point) 'font-lock-face))))
    (or in-comment
        (and in-string
             (let ((faces (if (listp face) face (list face))))
               (memq 'font-lock-doc-face faces))))))

(defun task-find--in-comment-p ()
  "Return non-nil if point is in a comment."
  (nth 4 (syntax-ppss)))

(defun task-find--should-highlight-p ()
  "Return non-nil if `task-find-hl-mode' should highlight at point."
  (pcase task-find-highlight-scope
    ('comments-and-docstrings (task-find--in-comment-or-doc-p))
    ('comments-only           (task-find--in-comment-p))
    ('everywhere              t)
    ('custom
     (cond
      ((functionp task-find-highlight-custom-predicate)
       (funcall task-find-highlight-custom-predicate))
      (t
       (task-find--in-comment-or-doc-p))))
    (_ (task-find--in-comment-or-doc-p))))

(defun task-find--build-font-lock-regex ()
  "Build regex for font-lock highlighting."
  (let* ((cat-re (regexp-opt task-find-categories))
         (full (concat "\\(\\b" cat-re "\\b\\)\\(\\[\\([^]]+\\)\\]\\)?")))
    (setq-local task-find--font-lock-regex full)))

(defun task-find--font-lock-keywords ()
  "Return font-lock keywords for task highlighting."
  `((,task-find--font-lock-regex
     (1 (when (task-find--should-highlight-p)
          'task-find-face-category)
        prepend)
     (3 (when (task-find--should-highlight-p)
          'task-find-face-tag)
        prepend t))))

(defun task-find-fontify ()
  "Enable task category and tag highlighting."
  (task-find--build-font-lock-regex)
  (font-lock-add-keywords nil (task-find--font-lock-keywords) 'append))

(defun task-find-defontify ()
  "Disable task category and tag highlighting."
  (font-lock-remove-keywords nil (task-find--font-lock-keywords))
  (setq-local task-find--font-lock-regex nil))

;;;###autoload
(define-minor-mode task-find-hl-mode
  "Highlight task categories and their tags."
  :lighter " TaskFind"
  :group 'task-find
  (if task-find-hl-mode
      (task-find-fontify)
    (task-find-defontify))
  (when font-lock-mode
    (if task-find-hl-mode
        (font-lock-fontify-buffer)
      (font-lock-flush))))

;;;###autoload
(define-globalized-minor-mode global-task-find-hl-mode task-find-hl-mode
  (lambda ()
    (when (or (derived-mode-p 'prog-mode)
              (derived-mode-p 'text-mode))
      (task-find-hl-mode 1)))
  :group 'task-find)

;;; ------------------------------------------------------------------
;;; Transient state + helpers
;;; ------------------------------------------------------------------

(defun task-find--kind-to-saved-category (kind)
  "Convert KIND into a string for saving."
  (cond
   ((eq kind 'all) "ALL")
   ((stringp kind) kind)
   ((and (numberp kind) (nth kind task-find-categories))
    (nth kind task-find-categories))
   (t "ALL")))

(defvar task-find--current-kind 'all
  "Last task kind used in `task-find-menu'.")

(defvar task-find--current-tags nil
  "Current tag list used by `task-find-menu' (tag mode only).")

(defvar task-find--and-mode t
  "Non-nil means tags are combined with AND, nil means OR.")

(defvar task-find--tag-input-mode 'tag
  "Tag UI mode for the transient: `tag' or `block'.")

(defvar task-find--block-expr ""
  "Raw PCRE2 expression used when in block mode (matches inside [...]).")

(defun task-find--transient-kind-display ()
  "Return human-readable KIND summary for transient header."
  (let ((k task-find--current-kind))
    (cond
     ((eq k 'all) "ALL")
     ((numberp k)
      (let ((name (nth k task-find-categories)))
        (if name name (format "#%d (unknown)" k))))
     ((stringp k)
      (if (task-find--unknown-kind-p k)
          (format "%s (unknown)" k)
        k))
     (t "ALL"))))

(defun task-find--transient-tags-string ()
  "Return the effective TAGS expression for current transient state."
  (if (eq task-find--tag-input-mode 'block)
      (if (string-empty-p (string-trim (or task-find--block-expr "")))
          ""
        (concat "blockre:" (string-trim task-find--block-expr)))
    (if task-find--current-tags
        (mapconcat #'identity task-find--current-tags ",")
      "")))

(defun task-find--transient-tags-display ()
  "Return human-readable summary for the transient Tags header."
  (if (eq task-find--tag-input-mode 'block)
      (if (string-empty-p (string-trim (or task-find--block-expr "")))
          "[BLOCK] (none)"
        (format "[BLOCK] %s" (string-trim task-find--block-expr)))
    (if task-find--current-tags
        (mapconcat #'identity task-find--current-tags
                   (if task-find--and-mode " AND " " OR "))
      "none")))

(defun task-find--set-tags-from-string (tags)
  "Parse TAGS string into transient state.

If TAGS begins with \"blockre:\", switch to block mode and store the expression.
Otherwise switch to tag mode and parse comma-separated tags."
  (let ((raw (string-trim (or tags ""))))
    (if (task-find--block-regex-p raw)
        (progn
          (setq task-find--tag-input-mode 'block)
          (setq task-find--block-expr (task-find--extract-block-regex raw))
          (setq task-find--current-tags nil))
      (setq task-find--tag-input-mode 'tag)
      (setq task-find--block-expr "")
      (let ((parts (split-string raw "," t "[ \t\n\r]+")))
        (setq task-find--current-tags (and parts parts))))))

(defun task-find--search (kind)
  "Run `task-find-search' for KIND using transient state."
  (when (and (numberp kind)
             (not (nth kind task-find-categories)))
    (user-error "No category configured at index %d" kind))
  (setq task-find--current-kind kind)
  (task-find-search kind (task-find--transient-tags-string) task-find--and-mode))

(defun task-find--truncate (s max)
  "Return S truncated to MAX chars, adding … if needed."
  (if (and s (> (length s) max))
      (concat (substring s 0 max) "…")
    s))

;;; ------------------------------------------------------------------
;;; Transient suffix commands
;;; ------------------------------------------------------------------

(defun task-find-transient-select-all ()
  "Select ALL categories."
  (interactive)
  (setq task-find--current-kind 'all)
  (transient-setup 'task-find-menu))

(defun task-find-transient-set-tags ()
  "Set tag list (tag mode). C-g returns to menu."
  (interactive)
  (setq task-find--tag-input-mode 'tag)
  (setq task-find--block-expr "")
  (let* ((current (task-find--transient-tags-string))
         (input
          (condition-case nil
              (read-string
	       "Tags (comma-separated):
  re:foo   match using regex
  !bar     negate tag
  !re:foo  negate regex tag
"
               current)
            (quit
             (transient-setup 'task-find-menu)
             nil))))
    (when input
      (task-find--set-tags-from-string input)
      (transient-setup 'task-find-menu))))

(defun task-find-transient-toggle-and-or ()
  "Toggle AND/OR (tag mode only)."
  (interactive)
  (if (eq task-find--tag-input-mode 'block)
      (transient-setup 'task-find-menu)
    (setq task-find--and-mode (not task-find--and-mode))
    (transient-setup 'task-find-menu)))

(defun task-find-transient-toggle-tag-mode ()
  "Toggle between Tag mode and Block mode."
  (interactive)
  (setq task-find--tag-input-mode
        (if (eq task-find--tag-input-mode 'tag) 'block 'tag))
  (transient-setup 'task-find-menu))

(defun task-find-transient-set-block-expr ()
  "Edit block regex expression (block mode). C-g returns to menu."
  (interactive)
  (setq task-find--tag-input-mode 'block)
  (let* ((current (string-trim (or task-find--block-expr "")))
         (input
          (condition-case nil
              (read-string "Block expression:
  - PCRE2 regex
  - matches inside [...]
" current)
            (quit
             (transient-setup 'task-find-menu)
             nil))))
    (when input
      (setq task-find--block-expr (string-trim input))
      (transient-setup 'task-find-menu))))

(defun task-find-transient-run ()
  "Run search using current category and current tag settings."
  (interactive)
  (task-find--search (or task-find--current-kind 'all)))

(defun task-find-transient-load-saved ()
  "Load a saved search into transient state (does not run)."
  (interactive)
  (let ((labels (task-find--saved-search-labels)))
    (unless labels
      (transient-setup 'task-find-menu)
      (user-error "No saved searches configured."))
    (let* ((label (completing-read "Saved search: " labels nil t))
           (data  (task-find--find-saved-search label)))
      (pcase-let ((`(,cat ,mode ,tags) data))
        (setq task-find--current-kind (task-find--normalise-saved-kind cat)
              task-find--and-mode     (eq mode 'and))
        (task-find--set-tags-from-string tags)
        (transient-setup 'task-find-menu)))))

(defun task-find-transient-save-search (label)
  "Save the current transient state as a named search."
  (interactive
   (list (read-string "Save search as label: ")))
  (setq label (string-trim (or label "")))
  (when (string-empty-p label)
    (user-error "Label cannot be empty"))
  (let* ((existing     (assoc label task-find-saved-searches))
         (category-str (task-find--kind-to-saved-category task-find--current-kind))
         (mode         (if task-find--and-mode 'and 'or))
         (tags         (task-find--transient-tags-string))
         (should-save  t))
    (when (and existing
               (not (yes-or-no-p (format "Saved search \"%s\" exists. Overwrite? " label))))
      (setq should-save nil))
    (when should-save
      (setq task-find-saved-searches
            (cons (list label category-str mode tags)
                  (assoc-delete-all label task-find-saved-searches)))
      (customize-save-variable 'task-find-saved-searches task-find-saved-searches)))
  (transient-setup 'task-find-menu))

(defun task-find-transient-delete-saved-search ()
  "Delete a saved search chosen by label."
  (interactive)
  (let ((labels (task-find--saved-search-labels)))
    (unless labels
      (transient-setup 'task-find-menu)
      (user-error "No saved searches to delete"))
    (let* ((label (completing-read "Delete saved search: " labels nil t)))
      (when (yes-or-no-p (format "Really delete saved search \"%s\"? " label))
        (setq task-find-saved-searches
              (assoc-delete-all label task-find-saved-searches))
        (customize-save-variable 'task-find-saved-searches task-find-saved-searches))))
  (transient-setup 'task-find-menu))

;;; ------------------------------------------------------------------
;;; Category menu dynamic entries (1–9 and optional More…)
;;; ------------------------------------------------------------------

(defun task-find--select-index (i)
  "Select category index I in `task-find-menu' and redisplay the menu."
  (when (nth i task-find-categories)
    (setq task-find--current-kind i))
  (transient-setup 'task-find-menu))

(eval-and-compile
  (defmacro task-find--define-select-functions ()
    "Define numeric selector commands for `task-find-menu'."
    `(progn
       ,@(let (forms)
           (dotimes (i 9)
             (let* ((fname (intern (format "task-find-transient-select-%d" i)))
                    (doc   (format "Select category #%d for `task-find-menu'." i)))
               (push
                `(defun ,fname ()
                   ,doc
                   (interactive)
                   (task-find--select-index ,i))
                forms)))
           (nreverse forms))))
  (task-find--define-select-functions))

(defun task-find-transient-select-custom-category ()
  "Select a category from `task-find-categories'."
  (interactive)
  (if (null task-find-categories)
      (user-error "No category configured in `task-find-categories'")
    (let* ((default
             (when (and (stringp task-find--current-kind)
                        (member task-find--current-kind task-find-categories))
               task-find--current-kind))
           (choice
            (condition-case nil
                (completing-read "Category: " task-find-categories nil t nil nil default)
              (quit
               (transient-setup 'task-find-menu)
               nil))))
      (when (and choice (not (string-empty-p choice)))
        (setq task-find--current-kind choice)
        (transient-setup 'task-find-menu)))))

(defun task-find--rebuild-menu-categories ()
  "Rebuild numeric category bindings (1–9) for `task-find-menu'.

Also adds/removes the \"More…\" entry depending on how many categories exist.

Important: the \"More…\" key is \"M\" (capital) so it does not collide with
the Tags mode toggle key \"m\"."
  (dolist (key '("1" "2" "3" "4" "5" "6" "7" "8" "9"))
    (transient-remove-suffix 'task-find-menu key))
  (transient-remove-suffix 'task-find-menu "M")

  (let ((max (min 9 (length task-find-categories)))
        (anchor "0"))
    (dotimes (i max)
      (let* ((key (number-to-string (1+ i))) ; "1".."9"
             (cmd (intern (format "task-find-transient-select-%d" i))))
        (transient-append-suffix 'task-find-menu anchor
          `(,key
            ""
            ,cmd
            :if (lambda () (nth ,i task-find-categories))
            :description (lambda () (nth ,i task-find-categories))))
        (setq anchor key)))

    (when (> (length task-find-categories) 9)
      (transient-append-suffix 'task-find-menu anchor
        '("M" "More…" task-find-transient-select-custom-category)))))

;;; ------------------------------------------------------------------
;;; Category add/remove
;;; ------------------------------------------------------------------

(defun task-find-transient-add-category ()
  "Add a new task category to `task-find-categories' and return to the menu."
  (interactive)
  (let ((input
         (condition-case nil
             (read-string "New category (UPPERCASE, e.g. TODO): ")
           (quit
            (transient-setup 'task-find-menu)
            nil))))
    (when input
      (let ((name (upcase (string-trim input))))
        (cond
         ((string-empty-p name)
          (message "Category name cannot be empty"))
         ((string-equal name "ALL")
          (message "\"ALL\" is reserved and cannot be used as a category"))
         ((member name task-find-categories)
          (message "Category \"%s\" already exists" name))
         (t
          (let ((new-list (append task-find-categories (list name))))
            (task-find--set-categories 'task-find-categories new-list)
            (customize-save-variable 'task-find-categories new-list)
            (task-find--rebuild-menu-categories)))))))
  (transient-setup 'task-find-menu))

(defun task-find-transient-remove-category ()
  "Remove an existing category from `task-find-categories' and return to the menu."
  (interactive)
  (if (null task-find-categories)
      (progn
        (transient-setup 'task-find-menu)
        (message "No categories to remove"))
    (let* ((default (when (and (stringp task-find--current-kind)
                               (member task-find--current-kind task-find-categories))
                      task-find--current-kind))
           (choice
            (condition-case nil
                (completing-read "Remove category: " task-find-categories nil t nil nil default)
              (quit
               (transient-setup 'task-find-menu)
               nil))))
      (when (and choice (not (string-empty-p choice)))
        (let ((name (string-trim choice)))
          (when (yes-or-no-p (format "Really delete category \"%s\"? " name))
            (let ((new-list (delete name (copy-sequence task-find-categories))))
              (task-find--set-categories 'task-find-categories new-list)
              (customize-save-variable 'task-find-categories new-list)
              (when (or (and (stringp task-find--current-kind)
                             (string-equal task-find--current-kind name))
                        (and (numberp task-find--current-kind)
                             (>= task-find--current-kind (length new-list))))
                (setq task-find--current-kind 'all))
              (task-find--rebuild-menu-categories))))))
    (transient-setup 'task-find-menu)))

;;; ------------------------------------------------------------------
;;; Transient UI
;;; ------------------------------------------------------------------

;;;###autoload
(transient-define-prefix task-find-menu ()
  "Project task search using task-find and transient.

0/1/2/... select which category scope to use.
RET runs the search with the selected category and current tag settings."
  ["Category"
   :description (lambda () (format "Category: %s" (task-find--transient-kind-display)))
   ("0" "ALL"             task-find-transient-select-all)
   ;; 1–9 and optional "M More…" added dynamically by rebuild
   ("n" "New category"    task-find-transient-add-category)
   ("r" "Remove category" task-find-transient-remove-category)]

  ["Tags"
   :description
   (lambda ()
     (format "Tags: %s"
             (task-find--truncate (task-find--transient-tags-display) 40)))

   ;; TAG MODE entries
   ("t" "Add/remove tags" task-find-transient-set-tags
    :if (lambda () (eq task-find--tag-input-mode 'tag)))
   ("&" "Toggle AND/OR"   task-find-transient-toggle-and-or
    :if (lambda () (eq task-find--tag-input-mode 'tag)))
   ("m" "Change to block mode" task-find-transient-toggle-tag-mode
    :if (lambda () (eq task-find--tag-input-mode 'tag)))

   ;; BLOCK MODE entries
   ("b" "Edit block expression" task-find-transient-set-block-expr
    :if (lambda () (eq task-find--tag-input-mode 'block)))
   ("m" "Change to tag mode" task-find-transient-toggle-tag-mode
    :if (lambda () (eq task-find--tag-input-mode 'block)))]

  ["Save/load"
   ("s" "Save current search" task-find-transient-save-search)
   ("l" "Load saved search"   task-find-transient-load-saved)
   ("d" "Delete saved search" task-find-transient-delete-saved-search)]

  ["Run"
   ("RET"   "Run search" task-find-transient-run)
   ("M-RET" "Ignore and find all"
    (lambda ()
      (interactive)
      (task-find-search 'all "" t)))])

;; Always rebuild numeric category shortcuts when opening the menu.
(advice-add 'task-find-menu :before #'task-find--rebuild-menu-categories)

(provide 'task-find)

;;; task-find.el ends here
