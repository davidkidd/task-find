# task-find

Project-wide task annotation search and highlighting for Emacs, powered by ripgrep and a transient UI.

`task-find` lets you search TODO-style annotations across your project with category filters, tag filters, AND/OR logic, saved searches, and an interactive transient menu. It also provides a minor mode for highlighting task keywords in buffers.

---

## Features

- Ripgrep-based project search (fast, precise)
- Customisable task **categories** (default: `TODO`, `FIXME`, `HACK`)
- **Tags** inside brackets, e.g. `TODO[urgent,Alice]`
- **AND / OR** tag filtering
- **Saved searches** (named presets)
- **Transient menu** for interactive searching and tweaking query parameters
- **Highlight mode** for categories and their tags, configurable by scope:
  - comments only
  - comments + docstrings
  - everywhere
  - custom predicate

---

## Installation

Clone the repo somewhere or copy the file, then:

```elisp
(add-to-list 'load-path "/path/to/task-find/")
(use-package task-find :ensure nil)
```

---

## Usage

### Task annotations

An annotation has:

- An uppercase category: 
  - Examples: `TODO`, `FIXME`, `HACK`
- Optional comma-separated tags, in square brackets, after category (no space): 
  - `TODO[bob, urgent]`
  - `HACK[pathfinding]`
- Tags are case insensitive.

### Searching

- M-x `task-find-menu`
Full transient interface: choose category, tags, AND/OR mode, saved searches, and run.

- M-x `task-find-search`
Quick search (select category only).

- M-x `task-find-search-saved`
Run a saved search by name.

- `task-find-run-this`
Programmatic API for running searches from Lisp.

---

## Highlighting

Enable highlighting everywhere:

```elisp
(global-task-find-hl-mode 1)
```

Customise scope:

```elisp
(setq task-find-highlight-scope 'comments-only)
```

Or define a custom predicate:

```elisp
(setq task-find-highlight-scope 'custom
      task-find-highlight-custom-predicate #'my/predicate)
```

## Saved searches

You can store frequently used searches:
- with the transient menu (`s`)
- or via Customize:
```elisp
M-x customize-group RET task-find RET
```

A saved search stores:
- category
- tag mode (AND/OR)
- tags string

---

## Example: programmatic search

```elisp
(task-find-run-this
 "TODO"
 '("urgent" "re:^BUG-[0-9]+")   ;; tags
 'and)
 ```
 
Note the `re:` prefix on the second tag. This indicates that the tag should be treated as a regular expression.

---

## Requirements

- Emacs 26.1+
- ripgrep (`rg` executable)
- `rg.el`
- transient

---

## License

GPL-3.0-or-later.
See the LICENSE file for details.
