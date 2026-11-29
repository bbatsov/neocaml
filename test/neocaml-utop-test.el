;;; neocaml-utop-test.el --- Tests for neocaml-utop -*- lexical-binding: t; -*-

;; Copyright © 2025-2026 Bozhidar Batsov

;;; Commentary:

;; Buttercup tests for `neocaml-utop'.  The bulk of the suite exercises
;; the protocol layer (line parsing, the preoutput filter, the input
;; sender, prompt numbering, error-offset overlays and completion
;; accumulation) without spawning utop.  A final block runs against a
;; real `utop -emacs' process and is skipped when utop is not installed.

;;; Code:

(require 'neocaml-test-helpers)
(require 'neocaml-utop)
(require 'neocaml-dune-interaction)
(require 'cl-lib)

(describe "neocaml-utop prompt regex"
  (it "matches the numbered utop prompt"
    (expect (string-match-p neocaml-utop--prompt-regexp "utop[0]> ") :to-be-truthy)
    (expect (string-match-p neocaml-utop--prompt-regexp "utop[42]> ") :to-be-truthy))

  (it "anchors at beginning of line and ignores unrelated text"
    (expect (string-match-p neocaml-utop--prompt-regexp "  utop[0]> ") :not :to-be-truthy)
    (expect (string-match-p neocaml-utop--prompt-regexp "val x : int") :not :to-be-truthy)))

(describe "neocaml-utop command construction"
  (it "appends -emacs for the plain utop flavor"
    (let ((neocaml-utop-flavor 'utop)
          (neocaml-utop-program "utop")
          (neocaml-utop-program-args nil))
      (expect (neocaml-utop--command)
              :to-equal (list default-directory "utop" "-emacs"))))

  (it "keeps extra program args before -emacs"
    (let ((neocaml-utop-flavor 'utop)
          (neocaml-utop-program "utop")
          (neocaml-utop-program-args '("-short-paths")))
      (expect (neocaml-utop--command)
              :to-equal (list default-directory "utop" "-short-paths" "-emacs")))))

(describe "neocaml-utop start directory"
  :var (root lib started-in)
  (before-each
    (setq root (file-name-as-directory (make-temp-file "neocaml-utop-proj" t))
          lib (expand-file-name "lib/" root)
          started-in nil)
    (write-region "" nil (expand-file-name "dune-project" root) nil 'silent)
    (make-directory lib)
    (spy-on 'make-comint-in-buffer
            :and-call-fake (lambda (&rest _) (setq started-in default-directory))))
  (after-each
    (neocaml-test-kill-tracked-buffers)
    (delete-directory root t))

  (cl-flet ((start (flavor dir)
              (let ((neocaml-utop-flavor flavor)
                    (neocaml-utop-history-file nil)
                    (neocaml-utop-fontify-input nil)
                    (default-directory dir))
                (neocaml-test-track-buffer (neocaml-utop--get-or-create))))
            (restart (transcript flavor)
              (setq started-in nil)
              (let ((neocaml-utop-flavor flavor))
                (with-current-buffer transcript
                  (neocaml-utop-restart)))))

    (it "runs dune utop on . from the project root"
      (let ((neocaml-utop-program-args '("-short-paths")))
        (start 'dune-utop lib))
      (expect started-in :to-equal root)
      (expect (nthcdr 2 (spy-calls-args-for 'make-comint-in-buffer 0))
              :to-equal '("dune" nil "utop" "." "--" "-short-paths" "-emacs")))

    (it "honors the dune settings for dune utop"
      (let ((neocaml-dune-program "/opt/dune")
            (neocaml-dune-use-opam-exec t))
        (start 'dune-utop lib))
      (expect started-in :to-equal root)
      (expect (nthcdr 2 (spy-calls-args-for 'make-comint-in-buffer 0))
              :to-equal '("opam" nil "exec" "--" "/opt/dune" "utop" "." "--" "-emacs")))

    (it "fails outside a dune project before creating a transcript"
      (let ((outside (file-name-as-directory (make-temp-file "neocaml-utop-none" t)))
            (neocaml-utop-buffer-name "*neocaml-utop-outside*"))
        (unwind-protect
            (progn
              (spy-on 'neocaml-repl--project-id :and-return-value nil)
              (expect (start 'dune-utop outside) :to-throw 'error)
              (expect (get-buffer "*neocaml-utop-outside*") :to-be nil))
          (delete-directory outside t))))

    (it "starts in the source's directory when reusing a transcript outside a project"
      ;; Both sources map to the base `*utop*' buffer.
      (let ((first (file-name-as-directory (make-temp-file "neocaml-utop-a" t)))
            (second (file-name-as-directory (make-temp-file "neocaml-utop-b" t))))
        (unwind-protect
            (progn
              (start 'utop first)
              (start 'utop second)
              (expect started-in :to-equal second))
          (delete-directory first t)
          (delete-directory second t))))

    (it "restarts dune utop in the project root"
      ;; The restart runs from the transcript buffer, where the flavor set
      ;; for the source buffer may not apply.
      (restart (start 'dune-utop lib) 'utop)
      (expect started-in :to-equal root))

    (it "restarts a plain utop session where it ran"
      (restart (start 'utop lib) 'dune-utop)
      (expect started-in :to-equal lib))))

(describe "neocaml-utop buffer naming"
  (it "uses the base name when there is no project"
    (spy-on 'neocaml-repl--project-id :and-return-value nil)
    (let ((neocaml-utop-buffer-name "*utop*"))
      (expect (neocaml-utop--buffer-name) :to-equal "*utop*")))

  (it "derives a per-project name from the base"
    (spy-on 'neocaml-repl--project-id :and-return-value "proj")
    (let ((neocaml-utop-buffer-name "*utop*"))
      (expect (neocaml-utop--buffer-name) :to-equal "*utop: proj*")))

  (it "gives each dune project in a monorepo its own session"
    (let* ((mono (file-name-as-directory (make-temp-file "mono" t)))
           (lib (expand-file-name "pkgs/a/lib/" mono))
           (neocaml-utop-buffer-name "*utop*"))
      (unwind-protect
          (progn
            (make-directory lib t)
            (write-region "" nil (expand-file-name "pkgs/a/dune-project" mono)
                          nil 'silent)
            (spy-on 'project-current :and-return-value (cons 'transient mono))
            (let ((default-directory lib))
              (expect (neocaml-utop--buffer-name)
                      :to-equal (format "*utop: %s/pkgs/a*"
                                        (file-name-nondirectory
                                         (directory-file-name mono))))))
        (delete-directory mono t)))))

(describe "neocaml-utop input sender protocol"
  ;; Spy on `process-send-string' to capture the bytes sent to the process.
  (before-each (spy-on 'process-send-string))

  (cl-flet ((send (text)
              (neocaml-utop--send-eval 'fake-proc text)
              (mapcar (lambda (args) (nth 1 args))
                      (spy-calls-all-args 'process-send-string))))

    (it "wraps a phrase in input-multi/data/end, appending `;;'"
      (expect (send "let x = 1")
              :to-equal '("input-multi:\n"
                          "data:let x = 1;;\n"
                          "end:\n")))

    (it "does not double a present `;;'"
      (expect (send "let x = 1;;")
              :to-equal '("input-multi:\n"
                          "data:let x = 1;;\n"
                          "end:\n")))

    (it "sends every phrase of a multi-phrase region"
      ;; input-multi means both phrases evaluate, not just the first.
      (expect (send "let x = 1;; let y = 2;;")
              :to-equal '("input-multi:\n"
                          "data:let x = 1;; let y = 2;;\n"
                          "end:\n")))

    (it "splits a multi-line phrase into one data line per line"
      (expect (send "let x =\n  1 + 1")
              :to-equal '("input-multi:\n"
                          "data:let x =\n"
                          "data:  1 + 1;;\n"
                          "end:\n")))))

(describe "neocaml-utop protocol line handling"
  (it "renders stdout verbatim"
    (with-temp-buffer
      (expect (neocaml-utop--handle-line "stdout:val x : int = 2")
              :to-equal "val x : int = 2\n")))

  (it "faces stderr with the warning face"
    (with-temp-buffer
      (let ((out (neocaml-utop--handle-line "stderr:Error: boom")))
        (expect out :to-equal "Error: boom\n")
        (expect (get-text-property 0 'font-lock-face out) :to-equal 'font-lock-warning-face))))

  (it "keeps stderr highlighted through font-lock"
    (let ((neocaml-utop-fontify-input nil)
          (neocaml-utop-history-file nil))
      (with-temp-buffer
        (neocaml-utop-mode)
        (insert (neocaml-utop--handle-line "stderr:Error: boom"))
        (font-lock-ensure)
        (expect (get-text-property 1 'font-lock-face) :to-equal 'font-lock-warning-face))))

  (it "numbers prompts, advancing the counter"
    (with-temp-buffer
      (setq neocaml-utop--count -1)
      (expect (neocaml-utop--handle-line "prompt:") :to-equal "utop[0]> ")
      (expect (neocaml-utop--handle-line "prompt:") :to-equal "utop[1]> ")))

  (it "treats metadata messages as invisible"
    (with-temp-buffer
      (expect (neocaml-utop--handle-line "protocol-version:1") :to-equal "")
      (expect (neocaml-utop--handle-line "phrase-terminator:;;") :to-equal "")
      (expect (neocaml-utop--handle-line "continue:") :to-equal ""))))

(describe "neocaml-utop error navigation"
  (cl-flet ((transcript (protocol)
              ;; A transcript buffer showing utop's answer to PROTOCOL
              (let ((neocaml-utop-fontify-input nil)
                    (neocaml-utop-history-file nil))
                (neocaml-utop-mode)
                (insert (neocaml-utop--preoutput protocol))
                (font-lock-ensure)
                (goto-char (point-min))))
            (messages () (neocaml-test-compilation-messages)))

    (it "finds the errors, warnings and backtraces utop reports in files"
      (with-temp-buffer
        (transcript (concat "prompt:\n"
                            "stderr:File \"bad.ml\", line 2, characters 6-12:\n"
                            "stderr:Warning 26 [unused-var]: unused variable unused.\n"
                            "prompt:\n"
                            "stderr:File \"bad.ml\", line 4, characters 14-17:\n"
                            "stderr:Error: This constant has type string\n"
                            "stderr:       File \"bad.ml\", line 1, characters 4-7:\n"
                            "stderr:         Definition of x\n"
                            "prompt:\n"
                            "stderr:Exception: Failure \"boom\".\n"
                            "stderr:Raised at Stdlib.failwith in file \"stdlib.ml\", line 29, characters 17-33\n"
                            "prompt:\n"))
        (expect (messages) :to-equal '((1 "bad.ml" 2 7) (2 "bad.ml" 4 15) (0 "bad.ml" 1 5)
                                       (2 "stdlib.ml" 29 18)))))

    (it "leaves utop's errors in the warning face"
      (with-temp-buffer
        (transcript (concat "prompt:\n"
                            "stderr:File \"bad.ml\", line 2, characters 6-12:\n"
                            "stderr:Warning 26 [unused-var]: unused variable unused.\n"
                            "stderr:Error: boom\n"
                            "stderr:Hint: Did you mean x?\n"
                            "stderr:Exception: Failure \"boom\".\n"
                            "prompt:\n"))
        ;; Compilation's highlighting would put a face over the warning
        ;; face these lines have as font-lock-face
        (dolist (word '("Warning" "Error" "Hint" "Exception"))
          (goto-char (point-min))
          (search-forward word)
          (expect (get-text-property (match-beginning 0) 'face) :to-be nil)
          (expect (get-text-property (match-beginning 0) 'font-lock-face)
                  :to-equal 'font-lock-warning-face))))))

(describe "neocaml-utop preoutput filter"
  (it "buffers a partial line until its newline arrives"
    (with-temp-buffer
      (setq neocaml-utop--partial "")
      (expect (neocaml-utop--preoutput "stdout:hel") :to-equal "")
      (expect (neocaml-utop--preoutput "lo\n") :to-equal "hello\n")))

  (it "handles several messages in one chunk"
    (with-temp-buffer
      (setq neocaml-utop--partial "" neocaml-utop--count -1)
      (expect (neocaml-utop--preoutput "stdout:a\nstdout:b\nprompt:\n")
              :to-equal "a\nb\nutop[0]> ")))

  (it "keeps the prompt after the output that comes behind it"
    ;; utop sends a phrase's value after the prompt that follows it
    (with-temp-buffer
      (setq neocaml-utop--partial "" neocaml-utop--count -1)
      (expect (neocaml-utop--preoutput
               "accept:\nprompt:\nstdout:val x : int = 1\nstdout:val y : int = 2\n")
              :to-equal "val x : int = 1\nval y : int = 2\nutop[0]> ")))

  (it "starts a new line for the output of input utop took at the prompt"
    (with-temp-buffer
      (setq neocaml-utop--partial "" neocaml-utop--count -1)
      (expect (neocaml-utop--preoutput
               "prompt:\naccept:0,3\nstderr:Error: boom\nprompt:\n")
              :to-equal (concat "utop[0]> \n"
                                (propertize "Error: boom" 'font-lock-face
                                            'font-lock-warning-face)
                                "\nutop[1]> ")))))

(describe "neocaml-utop prompt in the transcript"
  (cl-flet ((with-prompt (fn)
              ;; Run FN in a transcript that ends in a prompt utop has
              ;; taken no input at, with a stand-in for the toplevel.
              (with-temp-buffer
                (let* ((neocaml-utop-fontify-input nil)
                       (neocaml-utop-history-file nil)
                       (proc (make-process :name "neocaml-utop-test"
                                           :buffer (current-buffer)
                                           :command '("cat") :noquery t)))
                  (unwind-protect
                      (progn
                        (neocaml-utop-mode)
                        (insert "val a : int = 0\n")
                        (insert (neocaml-utop--preoutput "prompt:\n"))
                        (set-marker (process-mark proc) (point))
                        (funcall fn))
                    (delete-process proc))))))

    (it "is moved after output that comes in a later chunk"
      (with-prompt
       (lambda ()
         (expect (neocaml-utop--preoutput "stdout:val x : int = 1\n")
                 :to-equal "val x : int = 1\nutop[0]> ")
         (expect (buffer-string) :to-equal "val a : int = 0\n"))))

    (it "is moved in a narrowed transcript too"
      (with-prompt
       (lambda ()
         (narrow-to-region (point-min) (1+ (point-min)))
         (expect (neocaml-utop--preoutput "stdout:val x : int = 1\n")
                 :to-equal "val x : int = 1\nutop[0]> ")
         (widen)
         (expect (buffer-string) :to-equal "val a : int = 0\n"))))

    (it "gives way to a new prompt when utop took nothing at it"
      (with-prompt
       (lambda ()
         (expect (neocaml-utop--preoutput "stdout:Interrupted.\nprompt:\n")
                 :to-equal "Interrupted.\nutop[1]> ")
         (expect (buffer-string) :to-equal "val a : int = 0\n"))))

    (it "stays put when interpreting the output fails"
      (with-prompt
       (lambda ()
         (spy-on 'neocaml-utop--handle-accept :and-throw-error 'error)
         (expect (neocaml-utop--preoutput "stdout:val x : int = 1\naccept:0,3\n")
                 :to-throw)
         (expect (buffer-string) :to-equal "val a : int = 0\nutop[0]> "))))))

(describe "neocaml-utop transcript keys"
  (it "completes with TAB"
    (expect (lookup-key neocaml-utop-mode-map (kbd "TAB"))
            :to-be 'completion-at-point)))

(describe "neocaml-utop completion accumulation"
  (it "collects candidates between start and stop"
    (with-temp-buffer
      (neocaml-utop--handle-line "completion-start:")
      (expect neocaml-utop--completion-state :to-equal 'collecting)
      (neocaml-utop--handle-line "completion:map")
      (neocaml-utop--handle-line "completion:map2")
      (neocaml-utop--handle-line "completion-stop:")
      (expect neocaml-utop--completion-state :to-equal 'done)
      ;; the collection order is an internal detail; assert the set
      (expect neocaml-utop--completions :to-have-same-items-as '("map" "map2")))))

(describe "neocaml-utop result echo"
  (cl-flet ((capture-message (thunk)
              (let (captured)
                (cl-letf (((symbol-function 'message)
                           (lambda (fmt &rest args)
                             (when (stringp fmt)
                               (setq captured (apply #'format fmt args))))))
                  (funcall thunk))
                captured)))

    (it "captures output and echoes it when the capture is flushed"
      (with-temp-buffer
        (setq neocaml-utop--echo t neocaml-utop--echo-lines nil
              neocaml-utop--echo-timer nil)
        (neocaml-utop--handle-line "stdout:val x : int = 2")
        (expect neocaml-utop--echo-lines :to-equal '((out . "val x : int = 2")))
        ;; output arms a debounce timer; cancel it and flush synchronously
        (expect (timerp neocaml-utop--echo-timer) :to-be-truthy)
        (cancel-timer neocaml-utop--echo-timer)
        (expect (capture-message
                 (lambda () (neocaml-utop--echo-flush (current-buffer))))
                :to-equal "val x : int = 2")
        (expect neocaml-utop--echo :to-be nil)
        (expect neocaml-utop--echo-lines :to-be nil)))

    (it "echoes error text from stderr"
      (with-temp-buffer
        (setq neocaml-utop--echo t neocaml-utop--echo-lines nil
              neocaml-utop--echo-timer nil)
        (neocaml-utop--handle-line "stderr:Error: Unbound value foo")
        (when (timerp neocaml-utop--echo-timer)
          (cancel-timer neocaml-utop--echo-timer))
        (expect (substring-no-properties
                 (capture-message
                  (lambda () (neocaml-utop--echo-flush (current-buffer)))))
                :to-equal "Error: Unbound value foo")))

    (it "does not capture when disarmed"
      (with-temp-buffer
        (setq neocaml-utop--echo nil neocaml-utop--echo-lines nil
              neocaml-utop--echo-timer nil)
        (neocaml-utop--handle-line "stdout:val x : int = 2")
        (expect neocaml-utop--echo-lines :to-be nil)
        (expect neocaml-utop--echo-timer :to-be nil)
        (expect (capture-message
                 (lambda () (neocaml-utop--echo-flush (current-buffer))))
                :to-be nil)))))

(describe "neocaml-utop error overlays"
  (let (source transcript)
    (before-each
      (setq source (neocaml-test-track-buffer (generate-new-buffer "src"))
            transcript (neocaml-test-track-buffer (generate-new-buffer "tr"))))
    (after-each (neocaml-test-kill-tracked-buffers))

    (it "underlines the exact character range reported by accept"
      (with-current-buffer source (insert "let y = 1 + \"a\""))
      (with-current-buffer transcript
        ;; (BUFFER START END): offsets are relative to position 1
        (setq neocaml-utop--error-target (list source 1 999))
        (neocaml-utop--handle-accept "12,15")
        (expect (length neocaml-utop--overlays) :to-equal 1)
        (let ((ov (car neocaml-utop--overlays)))
          (expect (with-current-buffer source
                    (buffer-substring-no-properties
                     (overlay-start ov) (overlay-end ov)))
                  :to-equal "\"a\"")
          (expect (overlay-get ov 'face) :to-equal 'neocaml-utop-error-face))))

    (it "takes the location from the message when accept has no offsets"
      (with-current-buffer source (insert "let a = 1\n\nlet bad = 1 + \"two\"\n"))
      (with-current-buffer transcript
        (setq neocaml-utop--error-target (list source 1 999))
        ;; what utop sends for every error after the first of a session
        (neocaml-utop--handle-line "accept:0,0")
        (expect neocaml-utop--overlays :to-be nil)
        (neocaml-utop--handle-line "stderr:Line 3, characters 14-19:")
        (neocaml-utop--handle-line "stderr:Error: This constant has type string")
        (expect (length neocaml-utop--overlays) :to-equal 1)
        (let ((ov (car neocaml-utop--overlays)))
          (expect (with-current-buffer source
                    (buffer-substring-no-properties
                     (overlay-start ov) (overlay-end ov)))
                  :to-equal "\"two\"")
          (expect (overlay-get ov 'help-echo) :to-match "This constant has type string"))))

    (it "counts the columns of such a location in bytes, from where the phrase starts"
      (with-current-buffer source (insert "let a = 1;; let s = \"h\u00e9\" + 1\n"))
      (with-current-buffer transcript
        ;; the phrase sent starts in the middle of the line
        (setq neocaml-utop--error-target (list source 13 999))
        (neocaml-utop--handle-line "accept:0,0")
        (neocaml-utop--handle-line "stderr:Line 1, characters 8-13:")
        (let ((ov (car neocaml-utop--overlays)))
          (expect (with-current-buffer source
                    (buffer-substring-no-properties
                     (overlay-start ov) (overlay-end ov)))
                  :to-equal "\"h\u00e9\""))))

    (it "doesn't underline the location of a warning"
      (with-current-buffer source (insert "let w = let unused = 3 in 4\n"))
      (with-current-buffer transcript
        (setq neocaml-utop--error-target (list source 1 999))
        (neocaml-utop--handle-line "accept:")
        (neocaml-utop--handle-line "stderr:Line 1, characters 12-18:")
        (expect neocaml-utop--overlays :to-be nil)))

    (it "maps character offsets correctly across multibyte source"
      ;; utop reports character offsets, not bytes; a multibyte char before
      ;; the error span must not shift the overlay.
      (with-current-buffer source (insert "let x = \"héllo\" + 1"))
      (with-current-buffer transcript
        (setq neocaml-utop--error-target (list source 1 999))
        (neocaml-utop--handle-accept "8,15")
        (expect (length neocaml-utop--overlays) :to-equal 1)
        (let ((ov (car neocaml-utop--overlays)))
          (expect (with-current-buffer source
                    (buffer-substring-no-properties
                     (overlay-start ov) (overlay-end ov)))
                  :to-equal "\"héllo\""))))

    (it "does not crash or overshoot when offsets run past the phrase"
      ;; `let x = 1 +' + appended `;;' makes utop report accept:11,13; with
      ;; an 11-char source those offsets must clamp away rather than signal.
      (with-current-buffer source (insert "let x = 1 +"))
      (with-current-buffer transcript
        (setq neocaml-utop--error-target
              (list source 1 (with-current-buffer source (point-max))))
        (neocaml-utop--handle-accept "11,13")
        (expect neocaml-utop--overlays :to-be nil)))

    (it "clears overlays on a clean accept"
      (with-current-buffer source (insert "let y = 1 + \"a\""))
      (with-current-buffer transcript
        (setq neocaml-utop--error-target (list source 1 999))
        (neocaml-utop--handle-accept "12,15")
        (expect (length neocaml-utop--overlays) :to-equal 1)
        (neocaml-utop--handle-accept "")
        (expect neocaml-utop--overlays :to-be nil)))

    (it "attaches the following stderr text as the overlay tooltip"
      (with-current-buffer source (insert "let y = 1 + \"a\""))
      (with-current-buffer transcript
        (setq neocaml-utop--error-target (list source 1 999))
        (neocaml-utop--handle-accept "12,15")
        ;; the error message arrives next, on stderr
        (neocaml-utop--handle-line "stderr:Error: This expression has type string")
        (expect (overlay-get (car neocaml-utop--overlays) 'help-echo)
                :to-equal "Error: This expression has type string")))

    (it "clears an error overlay when the underlined text is edited"
      (with-current-buffer source (insert "let y = 1 + \"a\""))
      (with-current-buffer transcript
        (setq neocaml-utop--error-target (list source 1 999))
        (neocaml-utop--handle-accept "12,15"))
      (let ((ov (car (buffer-local-value 'neocaml-utop--overlays transcript))))
        (expect (overlay-buffer ov) :to-equal source)
        ;; edit inside the underlined span
        (with-current-buffer source
          (goto-char 14)
          (insert "X"))
        (expect (overlay-buffer ov) :to-be nil)))))

(describe "neocaml-utop inline result overlay"
  (let (source transcript)
    (before-each
      (setq source (neocaml-test-track-buffer (generate-new-buffer "src"))
            transcript (neocaml-test-track-buffer (generate-new-buffer "tr"))))
    (after-each (neocaml-test-kill-tracked-buffers))

    (it "shows the value as an after-string at the region's end of line"
      (with-current-buffer source (insert "let x = 1 + 1"))
      (with-current-buffer transcript
        (neocaml-utop--inline-result
         '((out . "val x : int = 2")) (list source 1 14) transcript)
        (expect (length neocaml-utop--result-overlays) :to-equal 1)
        (let ((ov (car neocaml-utop--result-overlays)))
          (expect (overlay-buffer ov) :to-equal source)
          (expect (overlay-get ov 'after-string)
                  :to-equal (propertize "  => val x : int = 2"
                                        'face 'neocaml-utop-result-face)))))

    (it "shows nothing for interactive input (target is the transcript)"
      (with-current-buffer transcript
        (insert "let x = 1 + 1")
        (neocaml-utop--inline-result
         '((out . "val x : int = 2")) (list transcript 1 14) transcript)
        (expect neocaml-utop--result-overlays :to-be nil)))

    (it "shows nothing when the result is only an error"
      (with-current-buffer source (insert "let x = 1"))
      (with-current-buffer transcript
        (neocaml-utop--inline-result
         '((err . "Error: boom")) (list source 1 10) transcript)
        (expect neocaml-utop--result-overlays :to-be nil)))))

(describe "neocaml-utop input completeness"
  (it "treats a `;;'-terminated phrase as complete"
    (expect (neocaml-utop--phrase-complete-p "let x = 1;;") :to-be-truthy)
    (expect (neocaml-utop--phrase-complete-p "let x = 1;;\n  ") :to-be-truthy))

  (it "treats a toplevel directive as complete"
    (expect (neocaml-utop--phrase-complete-p "#use \"foo.ml\"") :to-be-truthy)
    (expect (neocaml-utop--phrase-complete-p "  #require \"str\"") :to-be-truthy))

  (it "treats empty input as complete"
    (expect (neocaml-utop--phrase-complete-p "   ") :to-be-truthy))

  (it "treats an unterminated phrase as incomplete"
    (expect (neocaml-utop--phrase-complete-p "let x =") :not :to-be-truthy)
    (expect (neocaml-utop--phrase-complete-p "let x = 1") :not :to-be-truthy)))

(describe "neocaml-utop input fontification"
  (it "enables comint-fontify-input-mode when configured"
    (let ((neocaml-utop-fontify-input t)
          (neocaml-utop-history-file nil))
      (with-temp-buffer
        (neocaml-utop-mode)
        (expect comint-fontify-input-mode :to-be-truthy)
        (expect comint-indirect-setup-function :to-equal #'neocaml-mode))))

  (it "leaves input unfontified when disabled"
    (let ((neocaml-utop-fontify-input nil)
          (neocaml-utop-history-file nil))
      (with-temp-buffer
        (neocaml-utop-mode)
        (expect comint-fontify-input-mode :not :to-be-truthy)))))

(describe "neocaml-utop output fontification"
  (it "fontifies the toplevel's responses with tree-sitter"
    (let ((neocaml-utop-fontify-input nil)
          (neocaml-utop-history-file nil))
      (with-temp-buffer
        (neocaml-utop-mode)
        (insert (propertize "utop[0]> val x : int list = [1]\nutop[1]> " 'field 'output))
        (font-lock-ensure)
        (goto-char (point-min))
        (expect "list" :to-have-face 'font-lock-builtin-face)
        (expect "1" :to-have-face 'font-lock-number-face))))

  (it "leaves the errors utop highlights alone"
    (let ((neocaml-utop-fontify-input nil)
          (neocaml-utop-history-file nil))
      (with-temp-buffer
        (neocaml-utop-mode)
        (insert (propertize (concat "utop[0]> "
                                    (neocaml-utop--handle-line "stderr:Exception: Failure \"boom\"."))
                            'field 'output))
        (font-lock-ensure)
        (goto-char (point-min))
        (expect "\"boom\"" :to-have-face nil))))

  (it "leaves output to the basic keywords when disabled"
    (let ((neocaml-utop-fontify-input nil)
          (neocaml-utop-fontify-output nil)
          (neocaml-utop-history-file nil))
      (with-temp-buffer
        (neocaml-utop-mode)
        (insert (propertize "utop[0]> val x : int list = [1]\nutop[1]> " 'field 'output))
        (font-lock-ensure)
        (goto-char (point-min))
        (expect "list" :to-have-face nil)))))

;;;; Live integration against a real utop -emacs process

(describe "neocaml-utop live session"
  (before-all
    (unless (executable-find "utop")
      (signal 'buttercup-pending "utop not installed")))

  (after-each (neocaml-test-kill-tracked-buffers))

  (cl-flet ((contents (buf)
              (with-current-buffer buf
                (buffer-substring-no-properties (point-min) (point-max))))
            (wait (pred)
              (let ((end (+ (float-time) 20)))
                (while (and (not (funcall pred)) (< (float-time) end))
                  (accept-process-output nil 0.05))
                (funcall pred))))

    (it "evaluates a phrase and shows the result"
      ;; Bind the history file off so tests never touch the user's history.
      (let ((neocaml-utop-history-file nil)
            (source (neocaml-test-track-buffer (generate-new-buffer "src.ml")))
            transcript)
        (with-current-buffer source
          (insert "let x = 1 + 1")
          (setq transcript (neocaml-test-track-buffer (neocaml-utop--get-or-create)))
          (expect (wait (lambda () (string-match-p "utop\\[0\\]> " (contents transcript))))
                  :to-be-truthy)
          (neocaml-utop-send-region (point-min) (point-max))
          (expect (wait (lambda () (string-match-p "val x : int = 2" (contents transcript))))
                  :to-be-truthy))))

    (it "puts a result on its own line, with the new prompt after it"
      (let ((neocaml-utop-history-file nil)
            (source (neocaml-test-track-buffer (generate-new-buffer "src.ml")))
            transcript)
        (with-current-buffer source
          (insert "let x = 1 + 1")
          (setq transcript (neocaml-test-track-buffer (neocaml-utop--get-or-create)))
          (expect (wait (lambda () (string-match-p "utop\\[0\\]> " (contents transcript))))
                  :to-be-truthy)
          (neocaml-utop-send-region (point-min) (point-max))
          (expect (wait (lambda ()
                          (string-match-p
                           "utop\\[0\\]> \nval x : int = 2\nutop\\[1\\]> \\'"
                           (contents transcript))))
                  :to-be-truthy))))

    (it "evaluates every phrase of a multi-phrase region"
      ;; Regression: with plain `input' only the first phrase ran.
      (let ((neocaml-utop-history-file nil)
            (source (neocaml-test-track-buffer (generate-new-buffer "src.ml")))
            transcript)
        (with-current-buffer source
          (insert "let x = 1;; let y = 2;;")
          (setq transcript (neocaml-test-track-buffer (neocaml-utop--get-or-create)))
          (expect (wait (lambda () (string-match-p "utop\\[0\\]> " (contents transcript))))
                  :to-be-truthy)
          (neocaml-utop-send-region (point-min) (point-max))
          (expect (wait (lambda ()
                          (and (string-match-p "val x : int = 1" (contents transcript))
                               (string-match-p "val y : int = 2" (contents transcript)))))
                  :to-be-truthy))))

    (it "echoes a source evaluation's result in the minibuffer"
      (let ((neocaml-utop-history-file nil)
            (neocaml-utop-echo-eval-result t)
            (source (neocaml-test-track-buffer (generate-new-buffer "src.ml")))
            transcript messages)
        (with-current-buffer source
          (insert "let x = 1 + 1")
          (setq transcript (neocaml-test-track-buffer (neocaml-utop--get-or-create)))
          (expect (wait (lambda () (string-match-p "utop\\[0\\]> " (contents transcript))))
                  :to-be-truthy)
          (cl-letf (((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (when (stringp fmt) (push (apply #'format fmt args) messages)))))
            (neocaml-utop-send-region (point-min) (point-max))
            (wait (lambda ()
                    (seq-find (lambda (m) (string-match-p "val x : int = 2" m))
                              messages))))
          (expect (seq-find (lambda (m) (string-match-p "val x : int = 2" m)) messages)
                  :to-be-truthy))))

    (it "underlines a type error precisely in the source"
      (let ((neocaml-utop-history-file nil)
            (source (neocaml-test-track-buffer (generate-new-buffer "src.ml")))
            transcript)
        (with-current-buffer source
          (insert "let y = 1 + \"a\"")
          (setq transcript (neocaml-test-track-buffer (neocaml-utop--get-or-create)))
          (expect (wait (lambda () (string-match-p "utop\\[0\\]> " (contents transcript))))
                  :to-be-truthy)
          (neocaml-utop-send-region (point-min) (point-max))
          (expect (wait (lambda () (string-match-p "type int" (contents transcript))))
                  :to-be-truthy)
          (let ((errs (seq-filter
                       (lambda (o) (eq (overlay-get o 'face) 'neocaml-utop-error-face))
                       (overlays-in (point-min) (point-max)))))
            (expect (length errs) :to-equal 1)
            (expect (buffer-substring-no-properties
                     (overlay-start (car errs)) (overlay-end (car errs)))
                    :to-equal "\"a\"")))))

    (it "makes the locations of errors in a loaded file clickable"
      (let* ((neocaml-utop-history-file nil)
             (neocaml-utop-fontify-input nil)
             (dir (file-name-as-directory (make-temp-file "neocaml-utop-errors" t)))
             (file (expand-file-name "bad.ml" dir))
             (source (neocaml-test-track-buffer (generate-new-buffer "src.ml")))
             transcript)
        (unwind-protect
            (progn
              (with-temp-file file
                (insert "let bad = 1 + \"a\"\n"))
              (with-current-buffer source
                (setq transcript (neocaml-test-track-buffer (neocaml-utop--get-or-create)))
                (expect (wait (lambda () (string-match-p "utop\\[0\\]> " (contents transcript))))
                        :to-be-truthy)
                (neocaml-utop-load-file file)
                (expect (wait (lambda () (string-match-p "Error:" (contents transcript))))
                        :to-be-truthy))
              (with-current-buffer transcript
                (font-lock-ensure)
                (expect (car (neocaml-test-compilation-messages))
                        :to-equal (list 2 file 1 15))))
          (delete-directory dir t))))

    (it "returns completion candidates from utop"
      (let ((neocaml-utop-history-file nil)
            (source (neocaml-test-track-buffer (generate-new-buffer "src.ml")))
            transcript)
        (with-current-buffer source
          (setq transcript (neocaml-test-track-buffer (neocaml-utop--get-or-create)))
          (expect (wait (lambda () (string-match-p "utop\\[0\\]> " (contents transcript))))
                  :to-be-truthy)
          (with-current-buffer transcript
            (goto-char (point-max))
            (let ((cands (neocaml-utop--complete "List.ma")))
              (expect (member "map" cands) :to-be-truthy))))))))

(provide 'neocaml-utop-test)

;;; neocaml-utop-test.el ends here
