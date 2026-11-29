;;; neocaml-common.el --- Shared helpers for neocaml's modes -*- lexical-binding: t; -*-

;; Copyright © 2025-2026 Bozhidar Batsov
;;
;; Author: Bozhidar Batsov <bozhidar@batsov.dev>
;; Maintainer: Bozhidar Batsov <bozhidar@batsov.dev>
;; URL: http://github.com/bbatsov/neocaml
;; Keywords: languages ocaml

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Small, dependency-free helpers shared by neocaml's modes:
;; completion-at-point result construction, dune project-root
;; detection, opam local-switch detection, a per-key memoization
;; helper, running an external program from a given directory, and
;; replacing a buffer's text with a formatter's output.

;;; License:

;; This program is free software; you can redistribute it and/or
;; modify it under the terms of the GNU General Public License
;; as published by the Free Software Foundation; either version 3
;; of the License, or (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs; see the file COPYING.  If not, write to the
;; Free Software Foundation, Inc., 51 Franklin Street, Fifth Floor,
;; Boston, MA 02110-1301, USA.

;;; Code:

(require 'seq)

(defun neocaml-common-capf (start end candidates annotation kind)
  "Build a `completion-at-point' result for CANDIDATES over START..END.
ANNOTATION is appended after each candidate and KIND is the
`:company-kind' symbol.  The result is non-exclusive so other
completion functions still run."
  (list start end candidates
        :annotation-function (lambda (_) (concat " " annotation))
        :company-kind (lambda (_) kind)
        :exclusive 'no))

(defcustom neocaml-dune-project-root-files '("dune-project")
  "Files that indicate a dune project root.
The nearest ancestor directory containing any of these files is used
as the project root for dune commands, completion and REPL sessions."
  :type '(repeat string)
  :group 'neocaml-dune-interaction
  :package-version '(neocaml . "0.6.0"))

(defun neocaml-common-dune-project-root (&optional dir)
  "Return the dune project root for DIR, or nil when not in a dune project.
DIR defaults to `default-directory'.  The root is the nearest ancestor
directory containing one of `neocaml-dune-project-root-files'."
  (when-let* ((root (locate-dominating-file
                     (or dir default-directory)
                     (lambda (d)
                       (seq-some (lambda (file)
                                   (file-exists-p (expand-file-name file d)))
                                 neocaml-dune-project-root-files)))))
    (file-name-as-directory (expand-file-name root))))

(defun neocaml-common-local-switch-p (dir)
  "Non-nil when DIR is a project with a local opam switch (an `_opam').
DIR may be nil, in which case the result is nil."
  (and dir (file-directory-p (expand-file-name "_opam" dir))))

(defconst neocaml-common--cache-missing (make-symbol "neocaml-common--missing")
  "Sentinel distinguishing an absent cache entry from a cached nil.")

(defun neocaml-common-cache-get (table key compute)
  "Return the value for KEY in hash TABLE, computing it on a miss.
COMPUTE is a function of no arguments called only when KEY is
absent; its result (including nil) is cached and returned."
  (let ((cached (gethash key table neocaml-common--cache-missing)))
    (if (eq cached neocaml-common--cache-missing)
        (puthash key (funcall compute) table)
      cached)))

(defun neocaml-common-run (dir program args)
  "Run PROGRAM with ARGS in DIR and return its standard output as a string.
Standard error is discarded.  Return nil when DIR is remote, PROGRAM
is not found, or the command exits non-zero.  DIR may be nil, meaning
`default-directory'."
  (let ((directory (or dir default-directory)))
    (unless (file-remote-p directory)
      (when (executable-find program)
        (let ((default-directory directory))
          (with-temp-buffer
            (when (zerop (apply #'call-process program nil '(t nil) nil args))
              (buffer-string))))))))

(defconst neocaml-common--format-max-secs 1
  "Seconds `neocaml-common-format-buffer' may spend diffing the output.")

;; A primitive taking a buffer since Emacs 31.  Older versions only use the
;; `replace-buffer-contents' fallback below.
(declare-function replace-region-contents "editfns.c")

(defun neocaml-common--replace-text (source)
  "Replace the current buffer's text with that of buffer SOURCE.
Only the parts that differ are replaced, so point and markers stay on
the same text, and nothing happens when the texts are equal.  When
diffing takes longer than `neocaml-common--format-max-secs', the whole
text is replaced instead, and point and the window start are put back
at their old positions."
  (let ((case-fold-search nil)
        (pos (point))
        (start (window-start)))
    (unless (or (zerop (compare-buffer-substrings nil nil nil source nil nil))
                (if (>= emacs-major-version 31)
                    (replace-region-contents (point-min) (point-max) source
                                             neocaml-common--format-max-secs)
                  (with-suppressed-warnings ((obsolete replace-buffer-contents))
                    (replace-buffer-contents source
                                             neocaml-common--format-max-secs))))
      (goto-char (min pos (point-max)))
      (set-window-start nil start))))

(defun neocaml-common-format-buffer (name program args)
  "Replace the current buffer's text with the output of PROGRAM on it.
The buffer is piped to PROGRAM, called with ARGS, and only the text
that changed is replaced (see `neocaml-common--replace-text').
PROGRAM's stderr goes to a separate file, so its messages never end up
in the buffer.  When PROGRAM fails, signal a `user-error' with NAME
\(the command as the user knows it) and the error output.  What it
warns about when it succeeds is shown in the echo area."
  (let ((outbuf (generate-new-buffer " *neocaml-format*"))
        ;; dune 3.21+ prints `Entering directory' / `Leaving directory'
        ;; on stderr when run inside a project, which would otherwise end
        ;; up around the formatted text.
        (errfile (make-temp-file "neocaml-format-err")))
    (unwind-protect
        (let ((status (apply #'call-process-region (point-min) (point-max)
                             program nil (list outbuf errfile) nil args))
              (errors (with-temp-buffer
                        (insert-file-contents errfile)
                        (flush-lines "^\\(?:Entering\\|Leaving\\) directory ")
                        (string-trim (buffer-string)))))
          (unless (zerop status)
            (user-error "Running %s failed: %s" name errors))
          (prog1 (neocaml-common--replace-text outbuf)
            ;; ocamlformat succeeds without formatting anything when it
            ;; finds no .ocamlformat, and only says so here
            (unless (string-empty-p errors)
              (message "%s: %s" name errors))))
      (kill-buffer outbuf)
      (delete-file errfile))))

(declare-function treesit-node-start "treesit.c")

(defun neocaml-common-comment-text-column (comment)
  "Return the starting column of the text of COMMENT, a tree-sitter node.
That's past the opening delimiter and the blanks after it, or right past
the delimiter when nothing follows it on its line.  Both OCaml's `(*'
and C's `/*' delimiters work."
  (save-excursion
    (goto-char (treesit-node-start comment))
    (forward-char)
    (skip-chars-forward "*")
    (let ((column (current-column)))
      (skip-chars-forward " \t")
      (if (eolp) column (current-column)))))

(defun neocaml-common--comment-stars-p (comment bol)
  "Return non-nil if the lines of COMMENT before BOL start with a star.
That is, if the nearest of them starting with a star has it no further
in than the star of the opening delimiter, where indenting puts it."
  (let* ((start (treesit-node-start comment))
         (column (save-excursion (goto-char start) (1+ (current-column)))))
    (save-excursion
      (goto-char bol)
      (catch 'found
        (while (and (zerop (forward-line -1)) (> (point) start))
          (skip-chars-forward " \t")
          (when (eq (char-after) ?*)
            (throw 'found (<= (current-column) column))))))))

(defun neocaml-common-comment-line-offset (_node parent bol &rest _)
  "Return the offset of the line at BOL from the start of PARENT, a comment.
Much like ocp-indent, a line keeps its place relative to the comment, so
the comment moves as a whole, but a line starting with a star goes at
least as far in as the star of the opening delimiter, and other lines
at least as far as the text after it.  A closing delimiter starting a
line goes under that star when the lines above it start with stars,
and under the opening paren (or slash) otherwise."
  (save-excursion
    (let ((column (progn (goto-char (treesit-node-start parent))
                         (current-column))))
      (goto-char bol)
      (let ((offset (- (current-column) column)))
        (cond ((looking-at-p "\\*[)/]")
               (if (neocaml-common--comment-stars-p parent bol) 1 0))
              ((eq (char-after) ?*) (max 1 offset))
              (t (max offset (- (neocaml-common-comment-text-column parent)
                                column))))))))

(provide 'neocaml-common)

;;; neocaml-common.el ends here
