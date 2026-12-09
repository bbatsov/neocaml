;;; neocaml-neotop-test.el --- Tests for neocaml-neotop -*- lexical-binding: t; -*-

;; Copyright © 2025-2026 Bozhidar Batsov

;;; Commentary:

;; Buttercup tests for `neocaml-neotop'.  Most of the suite exercises the
;; client without a server: the bencode codec, and a transcript whose
;; connection is a pipe process, with the requests it would send captured
;; and the responses fed to its filter.  A final block runs against a
;; real `neotop-server' and is skipped when neotop is not installed.

;;; Code:

(require 'neocaml-test-helpers)
(require 'neocaml-neotop)
(require 'cl-lib)

(defvar neocaml-neotop-test--sent nil
  "The requests the session under test has sent, newest first.")

(defun neocaml-neotop-test--session ()
  "Return a transcript buffer whose connection is a pipe that goes nowhere.
What it sends ends up decoded in `neocaml-neotop-test--sent'."
  (let ((buffer (neocaml-test-track-buffer (generate-new-buffer "*neotop-test*")))
        (neocaml-neotop-history-file nil))
    (with-current-buffer buffer
      (neocaml-neotop-mode)
      (let ((proc (make-pipe-process :name "neotop-test" :buffer buffer
                                     :noquery t :coding 'binary
                                     :filter #'neocaml-neotop--filter)))
        (set-marker (process-mark proc) (point-max))
        (setq neocaml-neotop--session "s1")
        (neocaml-neotop--emit-prompt proc)))
    buffer))

(defun neocaml-neotop-test--respond (buffer &rest messages)
  "Feed MESSAGES, alists as the server would send them, to BUFFER's connection."
  (dolist (message messages)
    (neocaml-neotop--filter (get-buffer-process buffer)
                            (neocaml-neotop--encode message))))

(defun neocaml-neotop-test--contents (buffer)
  "Return the text of BUFFER, without properties."
  (with-current-buffer buffer
    (buffer-substring-no-properties (point-min) (point-max))))

(defmacro neocaml-neotop-test--capturing-message (&rest body)
  "Run BODY and return the last thing it passed to `message'."
  (declare (indent 0))
  `(let (captured)
     (cl-letf (((symbol-function 'message)
                (lambda (fmt &rest args)
                  (when (stringp fmt)
                    (setq captured (substring-no-properties
                                    (apply #'format fmt args)))))))
       ,@body)
     captured))

(describe "neocaml-neotop bencode"
  (it "encodes integers, strings, lists and dicts"
    (expect (neocaml-neotop--encode 42) :to-equal "i42e")
    (expect (neocaml-neotop--encode -7) :to-equal "i-7e")
    (expect (neocaml-neotop--encode "spam") :to-equal "4:spam")
    (expect (neocaml-neotop--encode '("a" "bc")) :to-equal "l1:a2:bce")
    (expect (neocaml-neotop--encode nil) :to-equal "le"))

  (it "sorts the keys of a dict"
    (expect (neocaml-neotop--encode '(("op" . "eval") ("id" . "1") ("code" . "x")))
            :to-equal "d4:code1:x2:id1:12:op4:evale"))

  (it "counts the length of a string in bytes"
    (let ((encoded (neocaml-neotop--encode "é")))
      (expect encoded :to-equal (encode-coding-string "2:é" 'utf-8 t))
      (expect (multibyte-string-p encoded) :to-be nil)))

  (it "decodes what it encodes"
    (dolist (value (list 42 "spam" "naïve ∀" '("a" "b") '(("k" . "v") ("n" . 1))
                         '(("status" "done") ("value" . "- : int = 3"))))
      (let ((encoded (neocaml-neotop--encode value)))
        (expect (neocaml-neotop--decode encoded 0)
                :to-equal (cons value (length encoded))))))

  (it "says when a value isn't all there yet"
    (dolist (partial '("" "i4" "4:sp" "l1:a" "d2:id" "d2:id1:1"))
      (expect (catch 'neocaml-neotop-incomplete
                (neocaml-neotop--decode partial 0)
                'decoded)
              :to-be nil)))

  (it "rejects what isn't bencode"
    (expect (neocaml-neotop--decode "x" 0) :to-throw 'error)))

(describe "neocaml-neotop byte offsets"
  (it "are character offsets for ASCII"
    (expect (neocaml-neotop--char-offset "let x = 1" 4) :to-equal 4))

  (it "count a character of several bytes once"
    (expect (neocaml-neotop--char-offset "\"é\" ^ 1" 4) :to-equal 3)
    (expect (neocaml-neotop--char-offset "\"é\" ^ 1" 7) :to-equal 6))

  (it "stay inside the code"
    (expect (neocaml-neotop--char-offset "abc" 99) :to-equal 3)
    (expect (neocaml-neotop--char-offset "abc" -1) :to-equal 0)))

(describe "neocaml-neotop command construction"
  (it "starts a server without a port file for the plain flavor"
    (let ((neocaml-neotop-flavor 'neotop)
          (neocaml-neotop-server-program "neotop-server")
          (neocaml-neotop-server-args nil))
      (expect (neocaml-neotop--command)
              :to-equal (list default-directory "neotop-server" "--no-port-file"))))

  (it "keeps extra server args"
    (let ((neocaml-neotop-flavor 'neotop)
          (neocaml-neotop-server-args '("-noinit" "-require" "str")))
      (expect (cddr (neocaml-neotop--command))
              :to-equal '("-noinit" "-require" "str" "--no-port-file"))))

  (describe "for the dune flavor"
    :var (root lib)
    (before-each
      (setq root (file-name-as-directory (make-temp-file "neocaml-neotop-proj" t))
            lib (expand-file-name "lib/" root))
      (write-region "" nil (expand-file-name "dune-project" root) nil 'silent)
      (make-directory lib))
    (after-each (delete-directory root t))

    (it "starts at the project root with --dune"
      (let ((neocaml-neotop-flavor 'dune)
            (neocaml-neotop-server-args nil)
            (default-directory lib))
        (expect (neocaml-neotop--command)
                :to-equal (list root "neotop-server" "--no-port-file" "--dune"))))

    (it "wants a dune project"
      (let ((neocaml-neotop-flavor 'dune)
            (default-directory temporary-file-directory))
        (spy-on 'neocaml-common-dune-project-root :and-return-value nil)
        (expect (neocaml-neotop--command) :to-throw 'user-error)))))

(describe "neocaml-neotop buffer naming"
  (it "uses the base name outside a project"
    (spy-on 'neocaml-repl--project-id :and-return-value nil)
    (with-temp-buffer
      (expect (neocaml-neotop--buffer-name) :to-equal "*neotop*")))

  (it "names the session after the project"
    (spy-on 'neocaml-repl--project-id :and-return-value "proj")
    (with-temp-buffer
      (expect (neocaml-neotop--buffer-name) :to-equal "*neotop: proj*")))

  (it "is the buffer itself in a transcript"
    (let ((buffer (neocaml-neotop-test--session)))
      (unwind-protect
          (with-current-buffer buffer
            (expect (neocaml-neotop--buffer-name) :to-equal (buffer-name)))
        (neocaml-test-kill-tracked-buffers)))))

(describe "neocaml-neotop input completeness"
  (it "takes a phrase that ends with ;; or a directive"
    (expect (neocaml-neotop--phrase-complete-p "1 + 2;;") :to-be-truthy)
    (expect (neocaml-neotop--phrase-complete-p "let f x =\n  x;;  ") :to-be-truthy)
    (expect (neocaml-neotop--phrase-complete-p "#require \"str\"") :to-be-truthy)
    (expect (neocaml-neotop--phrase-complete-p "") :to-be-truthy))

  (it "waits for more otherwise"
    (expect (neocaml-neotop--phrase-complete-p "let f x =") :not :to-be-truthy)
    (expect (neocaml-neotop--phrase-complete-p "1 + 2") :not :to-be-truthy)))

(describe "neocaml-neotop session"
  :var (transcript source)
  (before-each
    (setq neocaml-neotop-test--sent nil
          transcript (neocaml-neotop-test--session)
          source (neocaml-test-track-buffer (generate-new-buffer "src.ml")))
    (spy-on 'process-send-string
            :and-call-fake
            (lambda (_proc string)
              (push (car (neocaml-neotop--decode string 0))
                    neocaml-neotop-test--sent)))
    (spy-on 'neocaml-neotop--buffer-name
            :and-call-fake (lambda () (buffer-name transcript)))
    (spy-on 'pulse-momentary-highlight-region))
  (after-each (neocaml-test-kill-tracked-buffers))

  (describe "requests"
    (it "carry an id of their own and the session"
      (with-current-buffer source
        (insert "let x = 1")
        (neocaml-neotop-send-region (point-min) (point-max))
        (neocaml-neotop-send-region (point-min) (point-max)))
      (expect (mapcar (lambda (r) (neocaml-neotop--get r "session"))
                      neocaml-neotop-test--sent)
              :to-equal '("s1" "s1"))
      (expect (neocaml-neotop--get (car neocaml-neotop-test--sent) "id")
              :not :to-equal
              (neocaml-neotop--get (cadr neocaml-neotop-test--sent) "id"))
      (expect (neocaml-neotop--get (car neocaml-neotop-test--sent) "op")
              :to-equal "eval")
      (expect (neocaml-neotop--get (car neocaml-neotop-test--sent) "code")
              :to-equal "let x = 1")))

  (describe "responses"
    (it "are put together from the chunks they come in"
      (with-current-buffer source
        (insert "1")
        (neocaml-neotop-send-region (point-min) (point-max)))
      (let* ((bytes (neocaml-neotop--encode
                     '(("id" . "1") ("value" . "- : string = \"é\""))))
             ;; in the middle of the é
             (cut (1+ (string-search (encode-coding-string "é" 'utf-8 t) bytes)))
             (proc (get-buffer-process transcript)))
        (neocaml-neotop--filter proc (substring bytes 0 cut))
        (expect (neocaml-neotop-test--contents transcript) :not :to-match "string")
        (neocaml-neotop--filter proc (substring bytes cut))
        (expect (neocaml-neotop-test--contents transcript)
                :to-match "- : string = \"é\"\n")))

    (it "can come several in a chunk"
      (with-current-buffer source
        (insert "1")
        (neocaml-neotop-send-region (point-min) (point-max)))
      (neocaml-neotop--filter
       (get-buffer-process transcript)
       (concat (neocaml-neotop--encode '(("id" . "1") ("out" . "a")))
               (neocaml-neotop--encode '(("id" . "1") ("out" . "b")))))
      (expect (neocaml-neotop-test--contents transcript) :to-match "ab"))

    (it "to a request nobody waits for are dropped"
      (neocaml-neotop-test--respond transcript '(("id" . "99") ("out" . "stray")))
      (expect (neocaml-neotop-test--contents transcript) :to-equal "# ")))

  (describe "the transcript"
    (it "shows output, values and errors, and a prompt when it's done"
      (with-current-buffer source
        (insert "print_string \"hi\"; 1")
        (neocaml-neotop-send-region (point-min) (point-max)))
      (neocaml-neotop-test--respond
       transcript
       '(("id" . "1") ("out" . "hi"))
       '(("id" . "1") ("value" . "- : int = 1"))
       '(("id" . "1") ("err" . "Exception: Not_found.\n") ("ex" . "Not_found"))
       '(("id" . "1") ("status" "eval-error" "done")))
      ;; the prompt that was there made way for the output
      (expect (neocaml-neotop-test--contents transcript)
              :to-equal "hi- : int = 1\nException: Not_found.\n# "))

    (it "starts the prompt on a line of its own"
      (with-current-buffer source
        (insert "print_string \"hi\"")
        (neocaml-neotop-send-region (point-min) (point-max)))
      (neocaml-neotop-test--respond
       transcript
       '(("id" . "1") ("out" . "hi"))
       '(("id" . "1") ("status" "done")))
      (expect (neocaml-neotop-test--contents transcript) :to-equal "hi\n# "))

    (it "evaluates what's typed at the prompt"
      (with-current-buffer transcript
        (goto-char (point-max))
        (insert "1 + 2;;")
        (neocaml-neotop-return))
      (expect (neocaml-neotop--get (car neocaml-neotop-test--sent) "code")
              :to-equal "1 + 2;;")
      (neocaml-neotop-test--respond
       transcript
       '(("id" . "1") ("value" . "- : int = 3"))
       '(("id" . "1") ("status" "done")))
      (expect (neocaml-neotop-test--contents transcript)
              :to-equal "# 1 + 2;;\n- : int = 3\n# "))

    (it "keeps a phrase that isn't finished for another line"
      (with-current-buffer transcript
        (goto-char (point-max))
        (insert "let f x =")
        (neocaml-neotop-return)
        (expect neocaml-neotop-test--sent :to-be nil)
        (insert "  x")
        (neocaml-neotop-return)
        (expect neocaml-neotop-test--sent :to-be nil)
        ;; a blank line sends what's there
        (neocaml-neotop-return))
      (expect (neocaml-neotop--get (car neocaml-neotop-test--sent) "code")
              :to-match "\\`let f x =\n  x")))

  (describe "results in the source buffer"
    (it "are echoed and shown after the code"
      (let ((neocaml-neotop-echo-eval-result t)
            (neocaml-neotop-inline-eval-result t))
        (with-current-buffer source
          (insert "let x = 1\nlet y = 2\n")
          (neocaml-neotop-send-region (point-min) (point-max)))
        (expect (neocaml-neotop-test--capturing-message
                  (neocaml-neotop-test--respond
                   transcript
                   '(("id" . "1") ("value" . "val x : int = 1"))
                   '(("id" . "1") ("value" . "val y : int = 2"))
                   '(("id" . "1") ("status" "done"))))
                :to-equal "val x : int = 1\nval y : int = 2")
        (let ((ov (car (buffer-local-value 'neocaml-neotop--result-overlays
                                           transcript))))
          (expect (overlay-buffer ov) :to-be source)
          ;; at the end of the last line of code, not after the blank one
          (expect (overlay-start ov) :to-equal 20)
          (expect (substring-no-properties (overlay-get ov 'after-string))
                  :to-equal "  => val x : int = 1 val y : int = 2"))))

    (it "can be turned off"
      (let ((neocaml-neotop-echo-eval-result nil)
            (neocaml-neotop-inline-eval-result nil))
        (with-current-buffer source
          (insert "let x = 1")
          (neocaml-neotop-send-region (point-min) (point-max)))
        (expect (neocaml-neotop-test--capturing-message
                  (neocaml-neotop-test--respond
                   transcript
                   '(("id" . "1") ("value" . "val x : int = 1"))
                   '(("id" . "1") ("status" "done"))))
                :to-be nil)
        (expect (buffer-local-value 'neocaml-neotop--result-overlays transcript)
                :to-be nil)))

    (it "go away with the next evaluation"
      (with-current-buffer source
        (insert "let x = 1")
        (neocaml-neotop-send-region (point-min) (point-max)))
      (neocaml-neotop-test--respond
       transcript
       '(("id" . "1") ("value" . "val x : int = 1"))
       '(("id" . "1") ("status" "done")))
      (expect (length (buffer-local-value 'neocaml-neotop--result-overlays transcript))
              :to-equal 1)
      (with-current-buffer source
        (neocaml-neotop-send-region (point-min) (point-max)))
      (expect (buffer-local-value 'neocaml-neotop--result-overlays transcript)
              :to-be nil)))

  (describe "errors"
    (it "are underlined where the compiler places them"
      (with-current-buffer source
        (insert "let a = 1\nlet bad = 1 + \"é\" ^ \"a\"\n")
        (neocaml-neotop-send-region 11 (point-max)))
      (let ((message (neocaml-neotop-test--capturing-message
                       (neocaml-neotop-test--respond
                        transcript
                        ;; byte offsets into the code that was sent
                        '(("id" . "1") ("err" . "Error: This constant has type string\n")
                          ("ocaml/location" . (("start" . 14) ("end" . 18)
                                               ("line" . 1) ("column" . 14))))
                        '(("id" . "1") ("status" "eval-error" "done")))))
            (ov (car (buffer-local-value 'neocaml-neotop--overlays transcript))))
        (expect message :to-equal "Error: This constant has type string")
        (expect (overlay-buffer ov) :to-be source)
        (expect (with-current-buffer source
                  (buffer-substring-no-properties (overlay-start ov) (overlay-end ov)))
                :to-equal "\"é\"")
        (expect (overlay-get ov 'help-echo)
                :to-equal "Error: This constant has type string")
        ;; and no value next to code that failed
        (expect (buffer-local-value 'neocaml-neotop--result-overlays transcript)
                :to-be nil)))

    (it "at the end of the code get the character before it"
      (with-current-buffer source
        (insert "1 +")
        (neocaml-neotop-send-region (point-min) (point-max)))
      (neocaml-neotop-test--respond
       transcript
       '(("id" . "1") ("err" . "Error: Syntax error\n")
         ("ocaml/location" . (("start" . 3) ("end" . 3))))
       '(("id" . "1") ("status" "eval-error" "done")))
      (let ((ov (car (buffer-local-value 'neocaml-neotop--overlays transcript))))
        (expect (list (overlay-start ov) (overlay-end ov)) :to-equal '(3 4))))

    (it "aren't what a warning or the code's own standard error is"
      (with-current-buffer source
        (insert "let y = (prerr_endline \"log\"; 42)")
        (neocaml-neotop-send-region (point-min) (point-max)))
      (expect (neocaml-neotop-test--capturing-message
                (neocaml-neotop-test--respond
                 transcript
                 '(("id" . "1") ("err" . "log\n"))
                 '(("id" . "1") ("value" . "val y : int = 42"))
                 '(("id" . "1") ("status" "done"))))
              :to-equal "val y : int = 42")
      (expect (length (buffer-local-value 'neocaml-neotop--result-overlays transcript))
              :to-equal 1))

    (it "stay on the code when text is added above it meanwhile"
      (with-current-buffer source
        (insert "let a = 1\nlet bad = 1 + \"a\"")
        (neocaml-neotop-send-region 11 (point-max))
        (goto-char (point-min))
        (insert "(* a comment *)\n"))
      (neocaml-neotop-test--respond
       transcript
       '(("id" . "1") ("err" . "Error\n")
         ("ocaml/location" . (("start" . 14) ("end" . 17))))
       '(("id" . "1") ("status" "eval-error" "done")))
      (let ((ov (car (buffer-local-value 'neocaml-neotop--overlays transcript))))
        (expect (with-current-buffer source
                  (buffer-substring-no-properties (overlay-start ov) (overlay-end ov)))
                :to-equal "\"a\"")))

    (it "the compiler doesn't place are only printed"
      (with-current-buffer source
        (insert "failwith \"boom\"")
        (neocaml-neotop-send-region (point-min) (point-max)))
      (neocaml-neotop-test--respond
       transcript
       '(("id" . "1") ("err" . "Exception: Failure \"boom\".\n"))
       '(("id" . "1") ("status" "eval-error" "done")))
      (expect (buffer-local-value 'neocaml-neotop--overlays transcript) :to-be nil)
      (expect (neocaml-neotop-test--contents transcript)
              :to-match "Exception: Failure \"boom\"")))

  (describe "standard input"
    (it "is asked for when the code waits for it"
      (with-current-buffer source
        (insert "read_line ()")
        (neocaml-neotop-send-region (point-min) (point-max)))
      (spy-on 'read-string :and-return-value "typed")
      (neocaml-neotop-test--respond transcript '(("id" . "1") ("status" "need-input")))
      (expect (neocaml-neotop--get (car neocaml-neotop-test--sent) "op")
              :to-equal "stdin")
      (expect (neocaml-neotop--get (car neocaml-neotop-test--sent) "stdin")
              :to-equal "typed\n"))

    (it "interrupts the evaluation on C-g"
      (with-current-buffer source
        (insert "read_line ()")
        (neocaml-neotop-send-region (point-min) (point-max)))
      (spy-on 'read-string :and-call-fake (lambda (&rest _) (signal 'quit nil)))
      (neocaml-neotop-test--respond transcript '(("id" . "1") ("status" "need-input")))
      (expect (neocaml-neotop--get (car neocaml-neotop-test--sent) "op")
              :to-equal "interrupt")
      (expect (neocaml-neotop--get (car neocaml-neotop-test--sent) "interrupt-id")
              :to-equal "1")))

  (describe "interrupting"
    (it "names the evaluation that's running"
      (with-current-buffer source
        (insert "while true do () done")
        (neocaml-neotop-send-region (point-min) (point-max))
        (neocaml-neotop-interrupt))
      (expect (neocaml-neotop--get (car neocaml-neotop-test--sent) "op")
              :to-equal "interrupt")
      (expect (neocaml-neotop--get (car neocaml-neotop-test--sent) "interrupt-id")
              :to-equal "1"))

    (it "sends nothing when nothing runs"
      (with-current-buffer source
        (expect (neocaml-neotop-test--capturing-message (neocaml-neotop-interrupt))
                :to-equal "Nothing is running"))
      (expect neocaml-neotop-test--sent :to-be nil))

    (it "names the one that's running when more are waiting"
      (with-current-buffer source
        (insert "while true do () done")
        (neocaml-neotop-send-region (point-min) (point-max))
        (neocaml-neotop-send-region (point-min) (point-max))
        (neocaml-neotop-interrupt))
      (expect (neocaml-neotop--get (car neocaml-neotop-test--sent) "interrupt-id")
              :to-equal "1"))

    (it "forgets an evaluation once it's done"
      (with-current-buffer source
        (insert "1")
        (neocaml-neotop-send-region (point-min) (point-max)))
      (neocaml-neotop-test--respond transcript '(("id" . "1") ("status" "done")))
      (expect (buffer-local-value 'neocaml-neotop--evaluations transcript)
              :to-be nil)))

  (describe "loading a file"
    (it "sends the contents and the path"
      (let ((file (make-temp-file "neocaml-neotop" nil ".ml" "let loaded = 42\n")))
        (unwind-protect
            (with-current-buffer source
              (neocaml-neotop-load-file file)
              (let ((request (car neocaml-neotop-test--sent)))
                (expect (neocaml-neotop--get request "op") :to-equal "load-file")
                (expect (neocaml-neotop--get request "file")
                        :to-equal "let loaded = 42\n")
                (expect (neocaml-neotop--get request "file-path") :to-equal file)))
          (delete-file file)))))

  (describe "loading a visited file"
    (it "underlines an error outside the narrowing"
      (let* ((file (make-temp-file "neocaml-neotop" nil ".ml"
                                   "let a = 1\nlet bad = 1 + \"a\"\n"))
             (visiting (neocaml-test-track-buffer (find-file-noselect file))))
        (unwind-protect
            (with-current-buffer visiting
              (narrow-to-region 1 10)
              (neocaml-neotop-load-file file)
              (neocaml-neotop-test--respond
               transcript
               '(("id" . "1") ("err" . "Error\n")
                 ("ocaml/location" . (("start" . 24) ("end" . 27))))
               '(("id" . "1") ("status" "eval-error" "done")))
              (let ((ov (car (buffer-local-value 'neocaml-neotop--overlays transcript))))
                (expect ov :to-be-truthy)
                (expect (save-restriction
                          (widen)
                          (buffer-substring-no-properties (overlay-start ov)
                                                          (overlay-end ov)))
                        :to-equal "\"a\"")))
          (delete-file file)))))

  (describe "directives"
    (it "require a package"
      (with-current-buffer source
        (neocaml-neotop-require "str"))
      (expect (neocaml-neotop--get (car neocaml-neotop-test--sent) "code")
              :to-equal "#require \"str\""))

    (it "reload the dune project"
      (with-current-buffer source
        (neocaml-neotop-reload))
      (expect (neocaml-neotop--get (car neocaml-neotop-test--sent) "code")
              :to-equal "#reload")))

  (describe "completion"
    (before-each
      (spy-on 'neocaml-neotop--request
              :and-return-value
              '(("completions"
                 (("candidate" . "List.map") ("type" . "value")
                  ("sig" . "('a -> 'b) -> 'a list -> 'b list"))
                 (("candidate" . "List.Make") ("type" . "module")))
                ("status" "done"))))

    (it "asks for the name at point with its module path"
      (with-current-buffer source
        (insert "let z = List.ma")
        (let ((capf (neocaml-neotop-completion-at-point)))
          (expect (buffer-substring (nth 0 capf) (nth 1 capf)) :to-equal "List.ma")
          (expect (nth 2 capf) :to-have-same-items-as '("List.map" "List.Make"))
          (expect (funcall (plist-get (nthcdr 3 capf) :annotation-function) "List.map")
                  :to-equal " ('a -> 'b) -> 'a list -> 'b list")
          (expect (funcall (plist-get (nthcdr 3 capf) :annotation-function) "List.Make")
                  :to-equal " module")
          (expect (funcall (plist-get (nthcdr 3 capf) :company-kind) "List.Make")
                  :to-be 'module)))
      (expect (spy-calls-args-for 'neocaml-neotop--request 0)
              :to-equal (list (get-buffer-process transcript) "completions"
                              '(("prefix" . "List.ma")))))

    (it "has nothing to say without a name"
      (with-current-buffer source
        (insert "let z = ")
        (expect (neocaml-neotop-completion-at-point) :to-be nil))
      (expect 'neocaml-neotop--request :not :to-have-been-called))

    (it "stays out of the way while an evaluation runs"
      (with-current-buffer source
        (insert "List.ma")
        (neocaml-neotop-send-region (point-min) (point-max))
        (expect (neocaml-neotop-completion-at-point) :to-be nil)))

    (it "can be turned off"
      (let ((neocaml-neotop-completion-at-point nil))
        (with-current-buffer source
          (insert "List.ma")
          (expect (neocaml-neotop-completion-at-point) :to-be nil))))

    (it "only completes the input in the transcript"
      (with-current-buffer transcript
        (neocaml-neotop--emit (get-buffer-process transcript) "List.ma\n")
        (neocaml-neotop--emit-prompt (get-buffer-process transcript))
        ;; after a name in old output
        (goto-char (point-min))
        (search-forward "List.ma")
        (expect (neocaml-neotop-completion-at-point) :to-be nil)
        (goto-char (point-max))
        (insert "List.ma")
        (expect (nth 2 (neocaml-neotop-completion-at-point)) :to-be-truthy))))

  (describe "eldoc"
    (it "shows the signature of the name at point on one line"
      (let (shown)
        (with-current-buffer source
          (insert "List.map")
          (expect (neocaml-neotop-eldoc-function
                   (lambda (doc &rest _) (setq shown doc)))
                  :to-be t))
        (expect (neocaml-neotop--get (car neocaml-neotop-test--sent) "sym")
                :to-equal "List.map")
        (neocaml-neotop-test--respond
         transcript
         '(("id" . "1") ("status" "done")
           ("info" . (("name" . "List.map")
                      ("sig" . "val map :\n  ('a -> 'b) -> 'a list -> 'b list")))))
        (expect shown :to-equal "val map : ('a -> 'b) -> 'a list -> 'b list")))

    (it "has nothing for a name the toplevel doesn't know"
      (let ((shown 'unset))
        (with-current-buffer source
          (insert "nope")
          (neocaml-neotop-eldoc-function (lambda (doc &rest _) (setq shown doc))))
        (neocaml-neotop-test--respond
         transcript '(("id" . "1") ("status" "no-info" "done")))
        (expect shown :to-be nil)))

    (it "asks nothing away from a name"
      (with-current-buffer source
        (insert "1 + ")
        (expect (neocaml-neotop-eldoc-function #'ignore) :to-be nil))
      (expect neocaml-neotop-test--sent :to-be nil)))

  (describe "the minor mode"
    (it "adds completion and eldoc after the other sources, and takes them away"
      (with-current-buffer source
        (add-hook 'completion-at-point-functions #'ignore nil t)
        (neocaml-neotop-minor-mode 1)
        (expect (car (last (remq t completion-at-point-functions)))
                :to-be #'neocaml-neotop-completion-at-point)
        (expect (memq #'neocaml-neotop-completion-at-point
                      completion-at-point-functions)
                :to-be-truthy)
        (expect (memq #'neocaml-neotop-eldoc-function eldoc-documentation-functions)
                :to-be-truthy)
        (neocaml-neotop-minor-mode -1)
        (expect (memq #'neocaml-neotop-completion-at-point
                      completion-at-point-functions)
                :to-be nil)
        (expect (memq #'neocaml-neotop-eldoc-function eldoc-documentation-functions)
                :to-be nil)))))

(describe "neocaml-neotop transcript"
  (after-each (neocaml-test-kill-tracked-buffers))

  (it "doesn't take a program's output for a password prompt"
    (with-current-buffer (neocaml-neotop-test--session)
      (expect (memq #'comint-watch-for-password-prompt
                    comint-output-filter-functions)
              :to-be nil)))

  (it "keeps the connection on C-d at an empty prompt"
    (with-current-buffer (neocaml-neotop-test--session)
      (expect (key-binding (kbd "C-d")) :to-be #'delete-char))))

(describe "neocaml-neotop handshake"
  (after-each (neocaml-test-kill-tracked-buffers))

  (it "gives up on a server that doesn't answer"
    (let* ((listener (make-network-process :name "mute" :server t :host "127.0.0.1"
                                           :service t :family 'ipv4 :noquery t))
           (port (process-contact listener :service))
           (buffer (neocaml-test-track-buffer (generate-new-buffer "*neotop-mute*")))
           (neocaml-neotop-history-file nil))
      (unwind-protect
          (with-current-buffer buffer
            (neocaml-neotop-mode)
            (spy-on 'neocaml-neotop--request :and-return-value nil)
            (expect (neocaml-neotop--open buffer "127.0.0.1" port)
                    :to-throw 'user-error)
            (expect (get-buffer-process buffer) :to-be nil))
        (delete-process listener)))))

(describe "neocaml-neotop port file"
  :var (dir)
  (before-each
    (setq dir (file-name-as-directory (make-temp-file "neocaml-neotop-port" t))))
  (after-each (delete-directory dir t))

  (it "is found in a parent directory"
    (make-directory (expand-file-name "lib" dir))
    (write-region "54321" nil (expand-file-name ".nrepl-port" dir) nil 'silent)
    (let ((default-directory (expand-file-name "lib/" dir)))
      (expect (neocaml-neotop--port-file) :to-equal 54321)))

  (it "may not be there"
    (let ((default-directory dir))
      (spy-on 'locate-dominating-file :and-return-value nil)
      (expect (neocaml-neotop--port-file) :to-be nil))))

;;;; Live integration against a real neotop server

(describe "neocaml-neotop live session"
  :var (source transcript)
  (before-all
    (unless (executable-find neocaml-neotop-server-program)
      (signal 'buttercup-pending "neotop not installed")))

  (before-each
    (setq source (neocaml-test-track-buffer (generate-new-buffer "src.ml")))
    (spy-on 'neocaml-repl--project-id :and-return-value nil)
    (with-current-buffer source
      (let ((neocaml-neotop-history-file nil)
            (neocaml-neotop-server-args '("-noinit")))
        (setq transcript (neocaml-test-track-buffer (neocaml-neotop--get-or-create))))))
  (after-each (neocaml-test-kill-tracked-buffers))

  (cl-flet ((wait (pred)
              (let ((end (+ (float-time) 20)))
                (while (and (not (funcall pred)) (< (float-time) end))
                  (accept-process-output nil 0.05))
                (funcall pred))))

    (it "greets with the versions and a prompt"
      (expect (neocaml-neotop-test--contents transcript)
              :to-match "\\`neotop .*, OCaml .*\n# \\'"))

    (it "evaluates a region and shows the result after it"
      (with-current-buffer source
        (insert "let x = 1 + 1")
        (neocaml-neotop-send-region (point-min) (point-max)))
      (expect (wait (lambda ()
                      (string-match-p "\nval x : int = 2\n# \\'"
                                      (neocaml-neotop-test--contents transcript))))
              :to-be-truthy))

    (it "underlines a type error in the source"
      (with-current-buffer source
        (insert "let bad = 1 + \"a\"")
        (neocaml-neotop-send-region (point-min) (point-max)))
      (expect (wait (lambda ()
                      (buffer-local-value 'neocaml-neotop--overlays transcript)))
              :to-be-truthy)
      (let ((ov (car (buffer-local-value 'neocaml-neotop--overlays transcript))))
        (expect (with-current-buffer source
                  (buffer-substring-no-properties (overlay-start ov) (overlay-end ov)))
                :to-equal "\"a\"")))

    (it "completes from the toplevel's environment, with types"
      (with-current-buffer source
        (insert "List.ma")
        (let ((capf (neocaml-neotop-completion-at-point)))
          (expect (nth 2 capf) :to-contain "List.map")
          (expect (funcall (plist-get (nthcdr 3 capf) :annotation-function) "List.map")
                  :to-equal " ('a -> 'b) -> 'a list -> 'b list"))))

    (it "interrupts an evaluation that doesn't end"
      (with-current-buffer source
        (insert "while true do ignore (ref 0) done")
        (neocaml-neotop-send-region (point-min) (point-max))
        (accept-process-output nil 0.3)
        (neocaml-neotop-interrupt))
      (expect (wait (lambda ()
                      (string-match-p "Interrupted\\.\n# \\'"
                                      (neocaml-neotop-test--contents transcript))))
              :to-be-truthy))

    (it "hands a line to code that reads standard input"
      (spy-on 'read-string :and-return-value "typed")
      (with-current-buffer source
        (insert "read_line ()")
        (neocaml-neotop-send-region (point-min) (point-max)))
      (expect (wait (lambda ()
                      (string-match-p "- : string = \"typed\"\n# \\'"
                                      (neocaml-neotop-test--contents transcript))))
              :to-be-truthy))

    (it "stops its server when the transcript is killed"
      (let ((server (buffer-local-value 'neocaml-neotop--server transcript)))
        (expect (process-live-p server) :to-be-truthy)
        (kill-buffer transcript)
        (expect (process-live-p server) :not :to-be-truthy)))))

;;; neocaml-neotop-test.el ends here
