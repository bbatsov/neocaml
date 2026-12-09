;;; neocaml-neotop.el --- neotop toplevel integration over nREPL -*- lexical-binding: t; -*-

;; Copyright © 2025-2026 Bozhidar Batsov
;;
;; Author: Bozhidar Batsov <bozhidar@batsov.dev>
;; Maintainer: Bozhidar Batsov <bozhidar@batsov.dev>
;; URL: http://github.com/bbatsov/neocaml
;; Keywords: languages ocaml

;; This file is not part of GNU Emacs.

;;; Commentary:

;; An OCaml toplevel integration for neotop
;; (https://github.com/bbatsov/neotop), a toplevel that sits behind an
;; nREPL server.  Where `neocaml-repl' reads a stream and `neocaml-utop'
;; speaks utop's line protocol, this module is an nREPL client: requests
;; and responses are bencoded messages over a socket, and every response
;; says which request it answers.
;;
;; That gives the transcript and the source buffers a few things the
;; other backends can't have:
;;
;; - output, values and errors come apart on the wire, and each belongs
;;   to a known evaluation, so a result can be echoed and shown next to
;;   the code it came from without waiting for the output to settle;
;; - errors the compiler places come with offsets into the code that was
;;   sent, which get underlined in the source buffer;
;; - completion with types, the signature of the name at point and its
;;   doc comment come from the toplevel's own environment, in the
;;   transcript and in source buffers;
;; - an evaluation can be interrupted, and code that reads standard
;;   input gets a prompt for it;
;; - the server can be one that's shared: `neocaml-neotop-connect' joins
;;   a `neotop server' that a terminal REPL or a coding agent is using
;;   too, and they all see the same definitions.
;;
;; The module has no dependencies besides neocaml itself.  It carries a
;; small bencode codec and just enough of an nREPL client for neotop.
;; The transcript buffer is a `comint' derivative whose process is the
;; connection, so input editing, history and read-only prompts work as
;; they do in the other backends.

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

(require 'comint)
(require 'pulse)
(require 'subr-x)
(require 'neocaml)
(require 'neocaml-common)
;; Reused for the transport-agnostic helpers: project naming, phrase
;; bounds, error navigation and the fontification of responses.
(require 'neocaml-repl)

(defgroup neocaml-neotop nil
  "OCaml toplevel integration for neotop, over nREPL."
  :prefix "neocaml-neotop-"
  :group 'neocaml)

(defcustom neocaml-neotop-server-program "neotop-server"
  "Program that starts a neotop server.
neocaml adds `--no-port-file', as the server is the session's own, and
`--dune' for the `dune' flavor."
  :type 'string
  :package-version '(neocaml . "0.12.0"))

(defcustom neocaml-neotop-server-args nil
  "Extra command-line arguments for `neocaml-neotop-server-program'.
The server takes most of the flags of `ocaml', e.g. `-I', `-open',
`-init' and `-noinit', and `-require' for a findlib package."
  :type '(repeat string)
  :package-version '(neocaml . "0.12.0"))

(defcustom neocaml-neotop-flavor 'neotop
  "Which toplevel `neocaml-neotop' starts.
- `neotop': a plain toplevel, started in the buffer's directory.
- `dune': one with the libraries of the current dune project loaded, as
  `dune utop' has them, started at the project's root.

Set this globally or per project via a `.dir-locals.el' file."
  :type '(choice (const :tag "neotop" neotop)
                 (const :tag "neotop with the dune project's libraries" dune))
  :safe (lambda (v) (memq v '(neotop dune)))
  :package-version '(neocaml . "0.12.0"))

(defcustom neocaml-neotop-startup-timeout 120
  "Seconds to wait for a server to say which port it listens on.
The `dune' flavor builds the project first, which can take a while."
  :type 'integer
  :package-version '(neocaml . "0.12.0"))

(defcustom neocaml-neotop-buffer-name "*neotop*"
  "Base name of the neotop transcript buffer.
Per-project sessions derive their name from this (e.g. \"*neotop: proj*\")."
  :type 'string
  :package-version '(neocaml . "0.12.0"))

(defcustom neocaml-neotop-history-file
  (expand-file-name "neocaml-neotop-history" user-emacs-directory)
  "File to persist neotop input history across sessions.
Set to nil to disable history persistence."
  :type '(choice (file :tag "History file")
                 (const :tag "Disable" nil))
  :package-version '(neocaml . "0.12.0"))

(defcustom neocaml-neotop-history-size 1000
  "Maximum number of input history entries to persist."
  :type 'integer
  :package-version '(neocaml . "0.12.0"))

(defcustom neocaml-neotop-completion-at-point t
  "When non-nil, offer completion from the toplevel.
That's in the transcript and, with `neocaml-neotop-minor-mode', in source
buffers, where it comes after the other completion functions, so a
language server keeps answering first.  Candidates carry their types,
and go through `completion-at-point', so they work with any completion
UI built on it, such as corfu or company."
  :type 'boolean
  :package-version '(neocaml . "0.12.0"))

(defcustom neocaml-neotop-eldoc t
  "When non-nil, show the signature of the name at point with eldoc.
The signature is the toplevel's, so it covers what was defined at the
prompt as well.  In source buffers it comes after the other eldoc
sources."
  :type 'boolean
  :package-version '(neocaml . "0.12.0"))

(defcustom neocaml-neotop-request-timeout 1.0
  "Seconds to wait for the answer to a completion or a lookup."
  :type 'number
  :package-version '(neocaml . "0.12.0"))

(defcustom neocaml-neotop-echo-eval-result t
  "When non-nil, echo the result of a source evaluation in the minibuffer.
The full output still goes to the transcript buffer."
  :type 'boolean
  :package-version '(neocaml . "0.12.0"))

(defcustom neocaml-neotop-inline-eval-result t
  "When non-nil, show a source evaluation's value inline in the source buffer.
The value is shown as a `=> ...' overlay at the end of the evaluated
region; it is removed on the next evaluation or when the underlying text
is edited."
  :type 'boolean
  :package-version '(neocaml . "0.12.0"))

(defcustom neocaml-neotop-fontify-input t
  "When non-nil, fontify transcript input using tree-sitter via `neocaml-mode'."
  :type 'boolean
  :package-version '(neocaml . "0.12.0"))

(defcustom neocaml-neotop-fontify-output t
  "When non-nil, fontify the toplevel's responses using tree-sitter."
  :type 'boolean
  :package-version '(neocaml . "0.12.0"))

(defface neocaml-neotop-error-face
  '((((supports :underline (:style wave)))
     :underline (:style wave :color "red"))
    (t :inherit error))
  "Face used to underline the part of the code an error is in."
  :group 'neocaml-neotop)

(defface neocaml-neotop-result-face
  '((t :inherit shadow))
  "Face for the inline `=>' result overlay in the source buffer."
  :group 'neocaml-neotop)

(defconst neocaml-neotop--prompt "# "
  "The prompt of the transcript, which is the one `ocaml' has.")

(defconst neocaml-neotop--prompt-regexp "^# "
  "Regexp matching the prompt of the transcript.")

(defvar neocaml-neotop-font-lock-keywords
  '(;; the toplevel's responses, with tree-sitter (`neocaml-neotop-fontify-output')
    (neocaml-repl--fontify-responses)
    ("\\(val\\) \\([^:]*\\)\\( *:\\)"
     (1 font-lock-keyword-face) (2 font-lock-variable-name-face))
    ("\\(type\\) \\([^ =]*\\)"
     (1 font-lock-keyword-face) (2 font-lock-type-face)))
  "Font-lock keywords for result lines in the transcript buffer.")

;;;; Bencode
;;
;; nREPL's wire format: integers (i42e), strings with their length in
;; bytes (4:spam), lists (l...e) and dicts with sorted keys (d...e).
;; Dicts are alists with string keys here, on the way out and on the way
;; in, and lists are lists.

(defun neocaml-neotop--encode (object)
  "Return OBJECT as a unibyte bencode string.
OBJECT is an integer, a string, a list, or a dict as an alist with
string keys.  A list whose first element is a cons with a string in its
car is taken for a dict, so a list of lists can't be sent, which no
request needs."
  (cond
   ((integerp object) (format "i%de" object))
   ((stringp object)
    (let ((bytes (encode-coding-string object 'utf-8 t)))
      (concat (number-to-string (length bytes)) ":" bytes)))
   ((and (consp object) (consp (car object)) (stringp (caar object)))
    (concat "d"
            (mapconcat (lambda (pair)
                         (concat (neocaml-neotop--encode (car pair))
                                 (neocaml-neotop--encode (cdr pair))))
                       (sort (copy-sequence object)
                             (lambda (a b) (string< (car a) (car b))))
                       "")
            "e"))
   ((listp object)
    (concat "l" (mapconcat #'neocaml-neotop--encode object "") "e"))
   (t (error "Can't bencode %S" object))))

(defun neocaml-neotop--decode (bytes pos)
  "Decode the bencode value in the unibyte string BYTES at POS.
Return (VALUE . NEXT), with NEXT the position after the value.  Throw
`neocaml-neotop-incomplete' when BYTES ends before the value does."
  (let ((incomplete (lambda () (throw 'neocaml-neotop-incomplete nil))))
    (when (>= pos (length bytes))
      (funcall incomplete))
    (let ((c (aref bytes pos)))
      (cond
       ((eq c ?i)
        (let ((end (or (string-search "e" bytes pos) (funcall incomplete))))
          (cons (string-to-number (substring bytes (1+ pos) end)) (1+ end))))
       ((memq c '(?l ?d))
        (let ((items nil)
              (pos (1+ pos)))
          (while (progn (when (>= pos (length bytes))
                          (funcall incomplete))
                        (/= (aref bytes pos) ?e))
            (let ((item (neocaml-neotop--decode bytes pos)))
              (setq pos (cdr item))
              (if (eq c ?l)
                  (push (car item) items)
                (let ((value (neocaml-neotop--decode bytes pos)))
                  (setq pos (cdr value))
                  (push (cons (car item) (car value)) items)))))
          (cons (nreverse items) (1+ pos))))
       ((<= ?0 c ?9)
        (let* ((colon (or (string-search ":" bytes pos) (funcall incomplete)))
               (start (1+ colon))
               (end (+ start (string-to-number (substring bytes pos colon)))))
          (when (> end (length bytes))
            (funcall incomplete))
          (cons (decode-coding-string (substring bytes start end) 'utf-8) end)))
       (t (error "Malformed bencode at %d" pos))))))

(defun neocaml-neotop--get (message key)
  "Return the value of KEY in the decoded MESSAGE, or nil."
  (cdr (assoc key message)))

(defun neocaml-neotop--status-p (message status)
  "Return non-nil when MESSAGE has STATUS in its status list."
  (member status (neocaml-neotop--get message "status")))

;;;; Buffer-local state
;;
;; All of it lives in the transcript buffer, which is the connection's
;; process buffer, so the filter reads and writes it directly.

(defvar-local neocaml-neotop--unread ""
  "Bytes from the server that don't make a whole message yet.")

(defvar-local neocaml-neotop--requests nil
  "Hash table from the id of a request to the function its responses go to.")

(defvar-local neocaml-neotop--counter 0
  "The number the id of the last request was made from.")

(defvar-local neocaml-neotop--session nil
  "The nREPL session of this connection, once the server has made one.")

(defvar-local neocaml-neotop--evaluations nil
  "The ids of the evaluations that haven't finished, newest first.")

(defvar-local neocaml-neotop--server nil
  "The server process this session started, or nil for one it only joined.")

(defvar-local neocaml-neotop--fresh-prompt nil
  "Non-nil when the last thing put in the transcript was a prompt.")

(defvar-local neocaml-neotop--overlays nil
  "Error overlays currently shown, in the source or the transcript.")

(defvar-local neocaml-neotop--result-overlays nil
  "Inline result overlays currently shown in source buffers.")

(defvar-local neocaml-neotop--source-buffer nil
  "The source buffer `neocaml-neotop-switch-to-neotop' was last called from.")

(defvar-local neocaml-neotop--command-line nil
  "The (DIR PROGRAM ARG...) this session's server was started with.
Recorded so `neocaml-neotop-restart' brings the same toplevel back even
though it runs from the transcript buffer, which lacks the source's
directory-local `neocaml-neotop-flavor'.  For a session that joined a
server it's (DIR HOST PORT), with the port a number.")

(defun neocaml-neotop--buffer-name ()
  "Return the transcript buffer name for the current context.
In a transcript buffer that is the buffer itself; in a source buffer it
is the per-project session derived from `neocaml-neotop-buffer-name'."
  (cond
   ((derived-mode-p 'neocaml-neotop-mode) (buffer-name))
   ((when-let* ((id (neocaml-repl--project-id)))
      (let ((base (if (string-suffix-p "*" neocaml-neotop-buffer-name)
                      (substring neocaml-neotop-buffer-name 0 -1)
                    neocaml-neotop-buffer-name)))
        (format "%s: %s*" base id))))
   (t neocaml-neotop-buffer-name)))

(defun neocaml-neotop--command ()
  "Return (DIR PROGRAM ARG...) for the server of `neocaml-neotop-flavor'.
DIR is the directory to start it in, which for the `dune' flavor is the
root of the dune project."
  (let ((dune (and (eq neocaml-neotop-flavor 'dune)
                   (or (neocaml-common-dune-project-root)
                       (user-error "Not in a dune project")))))
    (append (list (or dune default-directory) neocaml-neotop-server-program)
            neocaml-neotop-server-args
            (list "--no-port-file")
            (and dune (list "--dune")))))

;;;; Requests and responses

(defun neocaml-neotop--connection (&optional buffer)
  "Return the live connection of the transcript BUFFER, or nil.
BUFFER defaults to the transcript of the current context."
  (when-let* ((buffer (get-buffer (or buffer (neocaml-neotop--buffer-name))))
              (proc (get-buffer-process buffer)))
    (and (process-live-p proc) proc)))

(defun neocaml-neotop--send (proc op fields &optional handler)
  "Send a request for OP with FIELDS over the connection PROC.
FIELDS is an alist with string keys.  HANDLER, if given, is called in
the transcript buffer with every response to the request.  Return the
id of the request."
  (with-current-buffer (process-buffer proc)
    (let ((id (number-to-string (setq neocaml-neotop--counter
                                      (1+ neocaml-neotop--counter)))))
      (when handler
        (puthash id handler neocaml-neotop--requests))
      (process-send-string
       proc
       (neocaml-neotop--encode
        (append `(("op" . ,op) ("id" . ,id))
                (and neocaml-neotop--session
                     `(("session" . ,neocaml-neotop--session)))
                fields)))
      id)))

(defun neocaml-neotop--request (proc op fields)
  "Send a request for OP with FIELDS over PROC and wait for its answer.
Return the response that ends it, or nil when none came within
`neocaml-neotop-request-timeout'.  For the ops that answer with one
message."
  (let* ((answer nil)
         (id (neocaml-neotop--send
              proc op fields
              (lambda (response)
                (when (neocaml-neotop--status-p response "done")
                  (setq answer response))))))
    (with-timeout (neocaml-neotop-request-timeout nil)
      (while (and (not answer) (process-live-p proc))
        (accept-process-output proc 0.05)))
    (unless answer
      (with-current-buffer (process-buffer proc)
        (remhash id neocaml-neotop--requests)))
    answer))

(defun neocaml-neotop--dispatch (message)
  "Hand the decoded MESSAGE to the handler of the request it answers."
  (when-let* ((id (neocaml-neotop--get message "id"))
              (handler (gethash id neocaml-neotop--requests)))
    (when (neocaml-neotop--status-p message "done")
      (remhash id neocaml-neotop--requests))
    (funcall handler message)))

(defun neocaml-neotop--filter (proc chunk)
  "Process filter of the connection PROC: decode CHUNK and what came before."
  (when (buffer-live-p (process-buffer proc))
    (with-current-buffer (process-buffer proc)
      (setq neocaml-neotop--unread (concat neocaml-neotop--unread chunk))
      (let ((message nil))
        (while (setq message
                     (catch 'neocaml-neotop-incomplete
                       (neocaml-neotop--decode neocaml-neotop--unread 0)))
          (setq neocaml-neotop--unread
                (substring neocaml-neotop--unread (cdr message)))
          (neocaml-neotop--dispatch (car message)))))))

(defun neocaml-neotop--sentinel (proc _event)
  "Process sentinel of the connection PROC: say so when it's gone."
  (when (and (not (process-live-p proc))
             (buffer-live-p (process-buffer proc)))
    (with-current-buffer (process-buffer proc)
      (setq neocaml-neotop--evaluations nil)
      (let ((inhibit-read-only t))
        (save-excursion
          (goto-char (point-max))
          (insert (if (bolp) "" "\n") "Connection closed.\n")))
      (neocaml-neotop--stop-server))))

;;;; The transcript

(defun neocaml-neotop--emit (proc text &optional face)
  "Put TEXT in the transcript of PROC, with FACE if given.
A prompt with nothing after it yet makes way for the text."
  (with-current-buffer (process-buffer proc)
    (when neocaml-neotop--fresh-prompt
      (setq neocaml-neotop--fresh-prompt nil)
      (let ((end (marker-position (process-mark proc)))
            (inhibit-read-only t))
        (save-excursion
          (goto-char end)
          (when (and (>= (- end (length neocaml-neotop--prompt)) (point-min))
                     (string= (buffer-substring-no-properties
                               (- end (length neocaml-neotop--prompt)) end)
                              neocaml-neotop--prompt))
            (delete-region (- end (length neocaml-neotop--prompt)) end)))))
    (comint-output-filter
     proc (if face (propertize text 'font-lock-face face) text))))

(defun neocaml-neotop--emit-prompt (proc)
  "Put a prompt in the transcript of PROC, on a line of its own."
  (with-current-buffer (process-buffer proc)
    (let ((mark (marker-position (process-mark proc))))
      (comint-output-filter
       proc (concat (if (or (= mark (point-min)) (eq (char-before mark) ?\n)) "" "\n")
                    neocaml-neotop--prompt)))
    (setq neocaml-neotop--fresh-prompt t)))

;;;; Error and result overlays

(defun neocaml-neotop--overlay-evaporate (ov after &rest _)
  "Delete OV when the text under it is edited.
Used as an overlay modification hook; AFTER is non-nil on the call made
after the change, which is when we remove the overlay."
  (when after (delete-overlay ov)))

(defun neocaml-neotop--clear-overlays ()
  "Remove the error overlays tracked in this transcript buffer."
  (mapc #'delete-overlay neocaml-neotop--overlays)
  (setq neocaml-neotop--overlays nil))

(defun neocaml-neotop--clear-result-overlays ()
  "Remove the inline result overlays tracked in this transcript buffer."
  (mapc #'delete-overlay neocaml-neotop--result-overlays)
  (setq neocaml-neotop--result-overlays nil))

(defun neocaml-neotop--char-offset (code bytes)
  "Return how many characters of CODE its first BYTES bytes of UTF-8 are.
The compiler counts in bytes, and Emacs in characters."
  (let ((encoded (encode-coding-string code 'utf-8 t)))
    (length (decode-coding-string
             (substring encoded 0 (min (max bytes 0) (length encoded)))
             'utf-8))))

(defun neocaml-neotop--mark-error (target code location message)
  "Underline the part of TARGET that LOCATION names, with MESSAGE as its tooltip.
TARGET is the (BUFFER START END) the CODE that was evaluated came from,
and LOCATION the `ocaml/location' of an error in it: an alist with the
`start' and `end' byte offsets into CODE.  Call this in the transcript
buffer, which tracks the overlay."
  (pcase-let ((`(,buffer ,start ,end) target))
    (when (and (buffer-live-p buffer) location)
      (let* ((from (neocaml-neotop--char-offset
                    code (neocaml-neotop--get location "start")))
             (to (neocaml-neotop--char-offset
                  code (neocaml-neotop--get location "end")))
             (ov (with-current-buffer buffer
                   (save-restriction
                    (widen)
                   (let* ((limit (min end (point-max)))
                          (beg (min (+ start from) limit))
                          ;; An error at the end of the input has no
                          ;; text of its own, so it gets the character
                          ;; before it.
                          (beg (if (and (= from to) (> beg start)) (1- beg) beg))
                          (ovend (max beg (min (+ start to) limit))))
                     (when (< beg ovend)
                       (let ((ov (make-overlay beg ovend)))
                         (overlay-put ov 'face 'neocaml-neotop-error-face)
                         (overlay-put ov 'help-echo (string-trim message))
                         (overlay-put ov 'modification-hooks
                                      (list #'neocaml-neotop--overlay-evaporate))
                         ov)))))))
        (when ov
          (push ov neocaml-neotop--overlays))))))

(defun neocaml-neotop--show-result (target values errors failed)
  "Show what evaluating the source in TARGET gave.
VALUES are what the toplevel printed for each phrase.  With FAILED the
evaluation ended in an error, which ERRORS has the text of.  ERRORS
alone says nothing: warnings, and what the code wrote to standard
error, arrive the same way.  Call this in the transcript buffer, which
tracks the overlay."
  (let ((text (string-join values "\n")))
    (when neocaml-neotop-echo-eval-result
      (cond
       (failed
        (message "%s" (propertize (string-trim errors)
                                  'face 'font-lock-warning-face)))
       ((not (string-empty-p text)) (message "%s" text))))
    (when (and neocaml-neotop-inline-eval-result
               (not failed)
               (not (string-empty-p text))
               (buffer-live-p (car target)))
      (push (with-current-buffer (car target)
              (save-excursion
               (save-restriction
                (widen)
                (goto-char (min (nth 2 target) (point-max)))
                (skip-chars-backward " \t\n")
                (let ((ov (make-overlay (line-end-position) (line-end-position))))
                  (overlay-put ov 'after-string
                               (propertize
                                (concat "  => " (string-join
                                                 (split-string text "\n" t "[ \t]+")
                                                 " "))
                                'face 'neocaml-neotop-result-face))
                  (overlay-put ov 'modification-hooks
                               (list #'neocaml-neotop--overlay-evaporate))
                  ov))))
            neocaml-neotop--result-overlays))))

;;;; Evaluation

(defun neocaml-neotop--need-input (proc response)
  "Ask for a line for the code that waits for standard input.
PROC is the connection and RESPONSE the one that asked.  \\`C-g'
interrupts the evaluation instead."
  (condition-case nil
      (let ((enable-recursive-minibuffers t))
        (neocaml-neotop--send
         proc "stdin" `(("stdin" . ,(concat (read-string "stdin: ") "\n")))))
    (quit (neocaml-neotop--send
           proc "interrupt"
           `(("interrupt-id" . ,(neocaml-neotop--get response "id")))))))

(defun neocaml-neotop--evaluate (proc op fields code target &optional from-source)
  "Send an evaluation over PROC and follow it in the transcript.
OP is `eval' or `load-file' and FIELDS what it takes.  CODE is the code
being evaluated and TARGET the (BUFFER START END) it came from, for
underlining errors, or nil.  With FROM-SOURCE the result is shown in
the source buffer and the echo area as well."
  (let ((values nil)
        (errors "")
        (id nil)
        ;; Markers, so an edit above the code while it's being evaluated
        ;; doesn't move the underline off it.
        (target (and target
                     (with-current-buffer (car target)
                       (list (car target)
                             (copy-marker (nth 1 target))
                             (copy-marker (nth 2 target)))))))
    (with-current-buffer (process-buffer proc)
      (neocaml-neotop--clear-overlays)
      (when from-source
        (neocaml-neotop--clear-result-overlays)))
    (setq id
          (neocaml-neotop--send
           proc op fields
           (lambda (response)
             (when-let* ((out (neocaml-neotop--get response "out")))
               (neocaml-neotop--emit proc out))
             (when-let* ((err (neocaml-neotop--get response "err")))
               (setq errors (concat errors err))
               (when target
                 (neocaml-neotop--mark-error
                  target code (neocaml-neotop--get response "ocaml/location") err))
               (neocaml-neotop--emit proc err 'font-lock-warning-face))
             (when-let* ((value (neocaml-neotop--get response "value")))
               (push value values)
               (neocaml-neotop--emit proc (concat value "\n")))
             (cond
              ((neocaml-neotop--status-p response "done")
               (setq neocaml-neotop--evaluations
                     (delete id neocaml-neotop--evaluations))
               (neocaml-neotop--emit-prompt proc)
               (when from-source
                 (neocaml-neotop--show-result
                  target (nreverse values) errors
                  (neocaml-neotop--status-p response "eval-error"))))
              ((neocaml-neotop--status-p response "need-input")
               (neocaml-neotop--need-input proc response))))))
    (with-current-buffer (process-buffer proc)
      (push id neocaml-neotop--evaluations))
    id))

(defun neocaml-neotop--input-sender (proc input)
  "Evaluate INPUT, which was typed in the transcript of PROC."
  (if (string-empty-p (string-trim input))
      (neocaml-neotop--emit-prompt proc)
    (let ((start (marker-position comint-last-input-start)))
      (setq neocaml-neotop--fresh-prompt nil)
      (neocaml-neotop--evaluate
       proc "eval" `(("code" . ,input)) input
       (list (current-buffer) start (+ start (length input)))))))

(defun neocaml-neotop--phrase-complete-p (input)
  "Return non-nil when INPUT is ready to submit.
True for empty input, a phrase terminated by `;;', or a toplevel
directive (beginning with `#')."
  (let ((trimmed (string-trim input)))
    (or (string-empty-p trimmed)
        (string-suffix-p ";;" trimmed)
        (string-prefix-p "#" trimmed))))

(defun neocaml-neotop-return ()
  "Submit the current input, or insert a newline if the phrase is incomplete.
Input is complete when it ends with `;;' or is a toplevel directive
\(begins with `#').  neotop doesn't need the `;;', so \\`RET' on a blank
line submits whatever is there."
  (interactive)
  (let* ((proc (get-buffer-process (current-buffer)))
         (input (and proc (buffer-substring-no-properties
                           (process-mark proc) (point-max)))))
    (if (or (null proc)
            (neocaml-neotop--phrase-complete-p input)
            (save-excursion (beginning-of-line) (looking-at-p "[ \t]*$")))
        (comint-send-input)
      (newline))))

;;;; Completion, signatures and docs

(defun neocaml-neotop--idle-connection ()
  "Return the connection of the current context when it can answer now.
The server answers lookups between evaluations, so one that's running
would keep a completion waiting."
  (when-let* ((proc (neocaml-neotop--connection)))
    (unless (buffer-local-value 'neocaml-neotop--evaluations
                                (process-buffer proc))
      proc)))

(defun neocaml-neotop--path-bounds ()
  "Return (START . END) of the name at point with its module path, or nil.
That's `List.map' as a whole, where `symbol' would only be `map'."
  (let ((start (save-excursion (skip-chars-backward "A-Za-z0-9_'.") (point)))
        (end (save-excursion (skip-chars-forward "A-Za-z0-9_'") (point))))
    (when (< start end)
      (cons start end))))

(defun neocaml-neotop--company-kind (kind)
  "Return the `:company-kind' symbol for a candidate of neotop's KIND."
  (pcase kind
    ("value" 'function)
    ("constructor" 'enum-member)
    ("field" 'field)
    ("label" 'property)
    ("type" 'class)
    ((or "module" "module type") 'module)
    ("keyword" 'keyword)
    (_ 'text)))

(defun neocaml-neotop-completion-at-point ()
  "Completion-at-point function backed by the toplevel's environment.
It answers in the transcript, on the input, and in source buffers with
`neocaml-neotop-minor-mode', when a session is running and idle."
  (when-let* ((neocaml-neotop-completion-at-point)
              (proc (neocaml-neotop--idle-connection))
              ((or (not (derived-mode-p 'neocaml-neotop-mode))
                   (>= (point) (marker-position (process-mark proc)))))
              (start (save-excursion
                       (skip-chars-backward "A-Za-z0-9_'.")
                       (point)))
              ((< start (point)))
              (response (neocaml-neotop--request
                         proc "completions"
                         `(("prefix" . ,(buffer-substring-no-properties
                                         start (point))))))
              (candidates (neocaml-neotop--get response "completions")))
    (let ((table (make-hash-table :test 'equal)))
      (dolist (candidate candidates)
        (puthash (neocaml-neotop--get candidate "candidate") candidate table))
      (list start (point) (hash-table-keys table)
            :annotation-function
            (lambda (name)
              (let ((candidate (gethash name table)))
                (concat " " (or (neocaml-neotop--get candidate "sig")
                                (neocaml-neotop--get candidate "type")))))
            :company-kind
            (lambda (name)
              (neocaml-neotop--company-kind
               (neocaml-neotop--get (gethash name table) "type")))
            :exclusive 'no))))

(defun neocaml-neotop--one-line (text)
  "Return TEXT, a signature of several lines, on one line."
  (string-join (split-string text "\n" t "[ \t]+") " "))

(defun neocaml-neotop-eldoc-function (callback &rest _)
  "Eldoc function showing the signature of the name at point.
CALLBACK gets it when the toplevel answers, so nothing waits for it."
  (when-let* ((neocaml-neotop-eldoc)
              (proc (neocaml-neotop--idle-connection))
              (bounds (neocaml-neotop--path-bounds))
              (name (buffer-substring-no-properties (car bounds) (cdr bounds)))
              ((string-match-p "\\`[A-Za-z_]" name)))
    (let ((buffer (current-buffer)))
      (neocaml-neotop--send
       proc "lookup" `(("sym" . ,name))
       (lambda (response)
         (let ((signature (neocaml-neotop--get
                           (neocaml-neotop--get response "info") "sig")))
           ;; The answer arrives in the transcript buffer, and eldoc
           ;; wants the one that asked.
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               (funcall callback
                        (and signature (neocaml-neotop--one-line signature))
                        :thing name)))))))
    t))

;;;###autoload
(defun neocaml-neotop-doc (name)
  "Show the signature and the doc comment of NAME, as the toplevel has them.
Interactively, NAME is the name at point, with its module path."
  (interactive
   (list (let ((bounds (neocaml-neotop--path-bounds)))
           (read-string "Doc for: "
                        (and bounds (buffer-substring-no-properties
                                     (car bounds) (cdr bounds)))))))
  (let* ((proc (or (neocaml-neotop--connection)
                   (user-error "No neotop session")))
         (info (neocaml-neotop--get
                (neocaml-neotop--request proc "lookup" `(("sym" . ,name)))
                "info")))
    (unless info
      (user-error "Nothing known about `%s'" name))
    (with-help-window (help-buffer)
      (princ (neocaml-neotop--get info "sig"))
      (when-let* ((doc (neocaml-neotop--get info "doc")))
        (princ (concat "\n\n" doc)))
      (when-let* ((file (neocaml-neotop--get info "file")))
        (princ (format "\n\nDefined at %s:%d"
                       file (or (neocaml-neotop--get info "line") 1)))))))

;;;###autoload
(defun neocaml-neotop-type-of-region (start end)
  "Show the type of the expression between START and END, without evaluating it.
Without an active region, that's the name at point."
  (interactive
   (if (use-region-p)
       (list (region-beginning) (region-end))
     (let ((bounds (or (neocaml-neotop--path-bounds)
                       (user-error "No expression at point"))))
       (list (car bounds) (cdr bounds)))))
  (let* ((proc (or (neocaml-neotop--connection)
                   (user-error "No neotop session")))
         (response (neocaml-neotop--request
                    proc "ocaml/type-of"
                    `(("code" . ,(buffer-substring-no-properties start end))))))
    (cond
     ((null response) (message "The toplevel is busy"))
     ((neocaml-neotop--get response "type")
      (message "%s" (neocaml-neotop--get response "type")))
     (t (message "%s" (propertize
                       (string-trim (or (neocaml-neotop--get response "err") ""))
                       'face 'font-lock-warning-face))))))

;;;; Mode

(defvar neocaml-neotop-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map comint-mode-map)
    (define-key map (kbd "RET") #'neocaml-neotop-return)
    (define-key map (kbd "TAB") #'completion-at-point)
    ;; comint's own would close the connection at an empty prompt
    (define-key map (kbd "C-d") #'delete-char)
    (define-key map (kbd "C-c C-c") #'neocaml-neotop-interrupt)
    (define-key map (kbd "C-c C-z") #'neocaml-neotop-switch-to-source)
    (easy-menu-define neocaml-neotop-mode-menu map "neotop Menu"
      '("neotop"
        ["Switch to Source" neocaml-neotop-switch-to-source
         :help "Switch back to the source buffer that last invoked neotop"]
        "--"
        ["Interrupt" neocaml-neotop-interrupt
         :help "Stop the evaluation that's running"]
        ["Restart" neocaml-neotop-restart
         :help "Start the toplevel again"]
        ["Clear Buffer" neocaml-neotop-clear-buffer
         :help "Erase the transcript buffer contents"]
        "--"
        ["Customize neotop..." (customize-group 'neocaml-neotop)
         :help "Customize the neocaml-neotop settings"]))
    map)
  "Keymap for `neocaml-neotop-mode'.")

(define-derived-mode neocaml-neotop-mode comint-mode "neotop"
  "Major mode for a neotop toplevel, talked to over nREPL.

\\{neocaml-neotop-mode-map}"
  (setq-local comint-prompt-regexp neocaml-neotop--prompt-regexp)
  (setq-local comint-prompt-read-only t)
  (setq-local comint-input-sender #'neocaml-neotop--input-sender)
  (setq-local comint-process-echoes nil)
  ;; What a program prints isn't a prompt of a process to answer: the
  ;; answer would go to the toplevel as code.
  (setq-local comint-output-filter-functions
              (remq #'comint-watch-for-password-prompt
                    (default-value 'comint-output-filter-functions)))
  (setq-local neocaml-neotop--requests (make-hash-table :test 'equal))
  (setq-local comment-start "(* ")
  (setq-local comment-end " *)")
  (setq-local comment-start-skip "(\\*+[ \t]*")
  (setq-local font-lock-defaults '(neocaml-neotop-font-lock-keywords t))
  ;; The files errors, warnings and backtraces name are clickable, as in
  ;; the other backends, without compilation's own highlighting, which
  ;; would paint over the warning face errors already have.
  (neocaml-repl--error-navigation-setup t)
  (add-hook 'completion-at-point-functions
            #'neocaml-neotop-completion-at-point nil t)
  (add-hook 'eldoc-documentation-functions
            #'neocaml-neotop-eldoc-function nil t)
  (setq-local prettify-symbols-alist (neocaml--prettify-symbols-alist))
  (add-hook 'kill-buffer-hook #'neocaml-neotop--cleanup nil t)
  (when neocaml-neotop-history-file
    (setq-local comint-input-ring-file-name neocaml-neotop-history-file)
    (setq-local comint-input-ring-size neocaml-neotop-history-size)
    (setq-local comint-input-ignoredups t)
    (comint-read-input-ring t)
    (add-hook 'kill-buffer-hook #'comint-write-input-ring nil t))
  (when neocaml-neotop-fontify-input
    (setq-local comint-indirect-setup-function #'neocaml-mode)
    (comint-fontify-input-mode))
  (when neocaml-neotop-fontify-output
    (neocaml-repl--fontify-output-setup)))

;;;; Lifecycle

(defun neocaml-neotop--stop-server ()
  "Stop the server this transcript buffer started, if it started one."
  (when (processp neocaml-neotop--server)
    (let ((buffer (process-buffer neocaml-neotop--server)))
      (when (process-live-p neocaml-neotop--server)
        (delete-process neocaml-neotop--server))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))))
  (setq neocaml-neotop--server nil))

(defun neocaml-neotop--cleanup ()
  "Leave nothing of this transcript buffer's session behind.
The overlays live in source buffers, and the server is a process of its
own."
  (neocaml-neotop--clear-overlays)
  (neocaml-neotop--clear-result-overlays)
  (when-let* ((proc (get-buffer-process (current-buffer))))
    (when (process-live-p proc)
      (when neocaml-neotop--session
        (ignore-errors (neocaml-neotop--send proc "close" nil)))
      (set-process-sentinel proc nil)
      (delete-process proc)))
  (neocaml-neotop--stop-server))

(defun neocaml-neotop--start-server (command)
  "Start the server COMMAND, a (DIR PROGRAM ARG...), and wait for its port.
Return (PROCESS . PORT)."
  (let* ((default-directory (car command))
         (buffer (generate-new-buffer " *neotop-server*"))
         (proc (condition-case err
                   (make-process :name "neotop-server"
                                 :buffer buffer
                                 :command (cdr command)
                                 :connection-type 'pipe
                                 :noquery t)
                 (file-missing
                  (kill-buffer buffer)
                  (user-error "Can't start %s: %s" (cadr command)
                              (error-message-string err)))))
         (port nil))
    ;; \\[keyboard-quit] during a long build mustn't leave the server behind.
    (unwind-protect
        (with-timeout (neocaml-neotop-startup-timeout nil)
          (while (and (not port) (process-live-p proc))
            (accept-process-output proc 0.1)
            (with-current-buffer buffer
              (save-excursion
                (goto-char (point-min))
                (when (re-search-forward
                       "nREPL server started on port \\([0-9]+\\)" nil t)
                  (setq port (string-to-number (match-string 1))))))))
      (unless port
        (let ((said (with-current-buffer buffer (string-trim (buffer-string)))))
          (when (process-live-p proc)
            (delete-process proc))
          (kill-buffer buffer)
          (setq proc said))))
    (when (stringp proc)
      (user-error "The neotop server didn't start%s"
                  (if (string-empty-p proc) "" (concat ": " proc))))
    (cons proc port)))

(defun neocaml-neotop--open (buffer host port)
  "Connect the transcript BUFFER to the nREPL server at HOST and PORT.
Return the connection, with a session of its own and a first prompt."
  (with-current-buffer buffer
    (let ((proc (make-network-process :name "neocaml-neotop"
                                      :buffer buffer
                                      :host host
                                      :service port
                                      :coding 'binary
                                      :noquery t
                                      :filter #'neocaml-neotop--filter
                                      :sentinel #'neocaml-neotop--sentinel)))
      (set-marker (process-mark proc) (point-max))
      (setq neocaml-neotop--unread ""
            neocaml-neotop--session nil
            neocaml-neotop--evaluations nil
            neocaml-neotop--fresh-prompt nil)
      (clrhash neocaml-neotop--requests)
      (let* ((neocaml-neotop-request-timeout 5)
             (cloned (neocaml-neotop--request proc "clone" nil))
             (described (and cloned (neocaml-neotop--request proc "describe" nil))))
        (unless (neocaml-neotop--get cloned "new-session")
          (set-process-sentinel proc nil)
          (delete-process proc)
          (neocaml-neotop--stop-server)
          (user-error "No nREPL server answers at %s:%s" host port))
        (setq neocaml-neotop--session
              (neocaml-neotop--get cloned "new-session"))
        (when-let* ((versions (neocaml-neotop--get described "versions")))
          (neocaml-neotop--emit
           proc (format "neotop %s, OCaml %s\n"
                        (or (neocaml-neotop--get versions "neotop") "?")
                        (or (neocaml-neotop--get versions "ocaml") "?")))))
      (neocaml-neotop--emit-prompt proc)
      proc)))

(defun neocaml-neotop--get-or-create (&optional command)
  "Return the transcript buffer for the current context, starting it if needed.
COMMAND, when given, is what to start or join (see
`neocaml-neotop--command-line').  Otherwise it is computed here, while
the current buffer is still the source one, so that directory-local
settings like `neocaml-neotop-flavor' are honored."
  (let ((bufname (neocaml-neotop--buffer-name)))
    (unless (neocaml-neotop--connection bufname)
      (let ((command (or command (neocaml-neotop--command))))
        (with-current-buffer (get-buffer-create bufname)
          ;; Set before the mode, so its hooks see the directory the
          ;; toplevel runs in.
          (setq default-directory (car command))
          (unless (derived-mode-p 'neocaml-neotop-mode)
            (neocaml-neotop-mode))
          (neocaml-neotop--stop-server)
          (setq neocaml-neotop--command-line command)
          (goto-char (point-max))
          (if (numberp (nth 2 command))
              (neocaml-neotop--open (current-buffer) (nth 1 command) (nth 2 command))
            (let ((server (neocaml-neotop--start-server command)))
              (setq neocaml-neotop--server (car server))
              (neocaml-neotop--open (current-buffer) "127.0.0.1" (cdr server)))))))
    (get-buffer bufname)))

(defun neocaml-neotop--ensure-connection ()
  "Return a live connection for the current context, starting a session if needed."
  (get-buffer-process (neocaml-neotop--get-or-create)))

;;;###autoload
(defun neocaml-neotop-run ()
  "Start a neotop session for the current buffer's project, or switch to it."
  (interactive)
  (pop-to-buffer (neocaml-neotop--get-or-create)))

(defun neocaml-neotop--port-file ()
  "Return the port in the nearest `.nrepl-port' file, or nil."
  (when-let* ((dir (locate-dominating-file default-directory ".nrepl-port")))
    (with-temp-buffer
      (insert-file-contents (expand-file-name ".nrepl-port" dir))
      (let ((port (string-to-number (buffer-string))))
        (and (> port 0) port)))))

;;;###autoload
(defun neocaml-neotop-connect (host port)
  "Join the neotop server at HOST and PORT.
That's one `neotop server' started, in a terminal say, which writes its
port to a `.nrepl-port' file that the prompt takes its default from.
Everyone on a server shares one toplevel, so what's defined here is
there for a REPL in a terminal or a coding agent too, and the other way
around.  Killing the transcript buffer leaves the server running."
  (interactive
   (list (read-string "Host: " "127.0.0.1")
         (read-number "Port: " (neocaml-neotop--port-file))))
  (when-let* ((buffer (get-buffer (neocaml-neotop--buffer-name))))
    (with-current-buffer buffer
      (neocaml-neotop--cleanup)))
  (pop-to-buffer
   (neocaml-neotop--get-or-create (list default-directory host port))))

;;;###autoload
(defun neocaml-neotop-switch-to-neotop ()
  "Switch to the neotop transcript, saving the current buffer as the source.
Use \\[neocaml-neotop-switch-to-source] in the transcript to return."
  (interactive)
  (let ((source (current-buffer))
        (buffer (neocaml-neotop--get-or-create)))
    (with-current-buffer buffer
      (setq neocaml-neotop--source-buffer source))
    (pop-to-buffer buffer)))

(defun neocaml-neotop-switch-to-source ()
  "Switch from the transcript back to the source buffer that invoked it."
  (interactive)
  (if (buffer-live-p neocaml-neotop--source-buffer)
      (pop-to-buffer neocaml-neotop--source-buffer)
    (message "No source buffer to return to")))

(defun neocaml-neotop-interrupt ()
  "Stop the evaluation that's running in the session of the current context."
  (interactive)
  (when-let* ((proc (neocaml-neotop--connection)))
    ;; The oldest is the one that's running: the others wait for it.
    (if-let* ((id (car (last (buffer-local-value 'neocaml-neotop--evaluations
                                                 (process-buffer proc))))))
        (neocaml-neotop--send proc "interrupt" `(("interrupt-id" . ,id)))
      (message "Nothing is running"))))

;;;###autoload
(defun neocaml-neotop-restart ()
  "Start the toplevel of the current buffer's project again.
The same command is reused, so a `dune' session comes back as one even
though restart runs from the transcript buffer.  A session that joined
a server connects to it again, and the server keeps what it has."
  (interactive)
  (let* ((bufname (neocaml-neotop--buffer-name))
         (buffer (get-buffer bufname))
         (command (and buffer (buffer-local-value 'neocaml-neotop--command-line
                                                  buffer))))
    (when buffer
      (with-current-buffer buffer
        (neocaml-neotop--cleanup)))
    (pop-to-buffer (neocaml-neotop--get-or-create command))))

(defun neocaml-neotop-clear-buffer ()
  "Erase the neotop transcript buffer for the current context."
  (interactive)
  (when-let* ((buffer (get-buffer (neocaml-neotop--buffer-name))))
    (with-current-buffer buffer
      (if (neocaml-neotop--connection buffer)
          (comint-clear-buffer)
        (let ((inhibit-read-only t))
          (erase-buffer))))))

(defun neocaml-neotop-quit ()
  "End the neotop session of the current context.
A server the session started goes with it, and one it joined stays."
  (interactive)
  (when-let* ((buffer (get-buffer (neocaml-neotop--buffer-name))))
    (with-current-buffer buffer
      (neocaml-neotop--cleanup)
      (let ((inhibit-read-only t))
        (goto-char (point-max))
        (insert (if (bolp) "" "\n") "Session ended.\n")))))

;;;; Sending source to neotop

;;;###autoload
(defun neocaml-neotop-send-region (start end)
  "Send the region between START and END to neotop for evaluation."
  (interactive "r")
  (let ((proc (neocaml-neotop--ensure-connection))
        (code (buffer-substring-no-properties start end)))
    (neocaml-neotop--evaluate proc "eval" `(("code" . ,code)) code
                              (list (current-buffer) start end) t)
    (pulse-momentary-highlight-region start end)))

;;;###autoload
(defun neocaml-neotop-send-buffer ()
  "Send the entire buffer to neotop."
  (interactive)
  (neocaml-neotop-send-region (point-min) (point-max)))

;;;###autoload
(defun neocaml-neotop-send-definition ()
  "Send the definition at point to neotop."
  (interactive)
  (if-let* ((node (neocaml--toplevel-item-at-point))
            (start (treesit-node-start node))
            (end (treesit-node-end node)))
      (neocaml-neotop-send-region start end)
    (user-error "No definition at point")))

;;;###autoload
(defun neocaml-neotop-send-phrase ()
  "Send the phrase at point (code between `;;') to neotop."
  (interactive)
  (let ((bounds (neocaml-repl--phrase-bounds)))
    (neocaml-neotop-send-region (car bounds) (cdr bounds))))

;;;###autoload
(defun neocaml-neotop-send-phrase-and-step ()
  "Send the phrase at point to neotop, then move to the next phrase."
  (interactive)
  (let ((bounds (neocaml-repl--phrase-bounds)))
    (neocaml-neotop-send-region (car bounds) (cdr bounds))
    (goto-char (cdr bounds))
    (skip-chars-forward " \t\n")))

;;;###autoload
(defun neocaml-neotop-load-file (file)
  "Load FILE into neotop, as `#use' would.
The file's contents are sent along, so the server doesn't have to see
the same files, and errors are reported against FILE."
  (interactive (list (buffer-file-name)))
  (unless file
    (user-error "Buffer is not visiting a file"))
  (let* ((proc (neocaml-neotop--ensure-connection))
         (visiting (find-buffer-visiting file))
         (code (if visiting
                   (with-current-buffer visiting
                     (save-restriction
                       (widen)
                       (buffer-substring-no-properties (point-min) (point-max))))
                 (with-temp-buffer
                   (insert-file-contents file)
                   (buffer-string)))))
    (neocaml-neotop--evaluate
     proc "load-file" `(("file" . ,code) ("file-path" . ,(expand-file-name file)))
     code (and visiting (list visiting 1 (1+ (length code)))) t)))

(defun neocaml-neotop--send-directive (directive)
  "Evaluate DIRECTIVE, which isn't code from any buffer."
  (let ((proc (neocaml-neotop--ensure-connection)))
    (neocaml-neotop--evaluate proc "eval" `(("code" . ,directive)) directive nil)))

;;;###autoload
(defun neocaml-neotop-require (package)
  "Load the findlib PACKAGE into neotop via the `#require' directive.
Interactively, complete over the installed findlib packages."
  (interactive (list (neocaml-repl--read-package)))
  (neocaml-neotop--send-directive (format "#require %S" package)))

;;;###autoload
(defun neocaml-neotop-reload ()
  "Build the dune project and load its libraries into neotop again.
For a session of the `dune' flavor, after the code of a library changed."
  (interactive)
  (neocaml-neotop--send-directive "#reload"))

;;;; Source-buffer minor mode

(defvar neocaml-neotop-minor-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-z") #'neocaml-neotop-switch-to-neotop)
    (define-key map (kbd "C-c C-c") #'neocaml-neotop-send-definition)
    (define-key map (kbd "C-c C-r") #'neocaml-neotop-send-region)
    (define-key map (kbd "C-c C-b") #'neocaml-neotop-send-buffer)
    (define-key map (kbd "C-c C-e") #'neocaml-neotop-send-phrase)
    (define-key map (kbd "C-c C-s") #'neocaml-neotop-send-phrase-and-step)
    (define-key map (kbd "C-c C-u") #'neocaml-neotop-load-file)
    (define-key map (kbd "C-c C-q") #'neocaml-neotop-interrupt)
    (define-key map (kbd "C-c C-k") #'neocaml-neotop-clear-buffer)
    (easy-menu-define neocaml-neotop-minor-mode-menu map "neotop Menu"
      '("neotop"
        ["Start/Switch to neotop" neocaml-neotop-switch-to-neotop
         :help "Start neotop or switch to a running session"]
        ["Join a Server..." neocaml-neotop-connect
         :help "Join a neotop server that's running"]
        "--"
        ["Send Definition" neocaml-neotop-send-definition
         :help "Send the definition at point to neotop"]
        ["Send Region" neocaml-neotop-send-region
         :enable (use-region-p)
         :help "Send the active region to neotop"]
        ["Send Buffer" neocaml-neotop-send-buffer
         :help "Send the whole buffer to neotop"]
        ["Send Phrase" neocaml-neotop-send-phrase
         :help "Send the phrase at point to neotop"]
        ["Send Phrase and Step" neocaml-neotop-send-phrase-and-step
         :help "Send the phrase at point, then move to the next phrase"]
        ["Load File" neocaml-neotop-load-file
         :help "Load a file into neotop"]
        ["Require Package..." neocaml-neotop-require
         :help "Load a findlib package into neotop with #require"]
        ["Reload the dune Project" neocaml-neotop-reload
         :help "Build the dune project and load its libraries again"]
        "--"
        ["Doc for a Name..." neocaml-neotop-doc
         :help "Show the signature and doc comment of a name"]
        ["Type of Region" neocaml-neotop-type-of-region
         :help "Show the type of an expression without evaluating it"]
        "--"
        ["Interrupt neotop" neocaml-neotop-interrupt
         :help "Stop the evaluation that's running"]
        ["Clear neotop Buffer" neocaml-neotop-clear-buffer
         :help "Erase the transcript buffer contents"]))
    map)
  "Keymap for `neocaml-neotop-minor-mode'.")

;;;###autoload
(define-minor-mode neocaml-neotop-minor-mode
  "Minor mode for interacting with a neotop toplevel over nREPL.

\\{neocaml-neotop-minor-mode-map}"
  :init-value nil
  :lighter " neotop"
  :keymap neocaml-neotop-minor-mode-map
  :group 'neocaml-neotop
  (if neocaml-neotop-minor-mode
      (progn
        ;; After the others, so a language server answers first.
        (add-hook 'completion-at-point-functions
                  #'neocaml-neotop-completion-at-point 90 t)
        (add-hook 'eldoc-documentation-functions
                  #'neocaml-neotop-eldoc-function 90 t))
    (remove-hook 'completion-at-point-functions
                 #'neocaml-neotop-completion-at-point t)
    (remove-hook 'eldoc-documentation-functions
                 #'neocaml-neotop-eldoc-function t)))

(provide 'neocaml-neotop)

;;; neocaml-neotop.el ends here
