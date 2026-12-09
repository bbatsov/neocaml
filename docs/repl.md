# Toplevel (REPL) Integration

neocaml provides integration with the OCaml toplevel (REPL), allowing
you to evaluate OCaml code directly from your source buffer. The REPL
features:

- Tree-sitter syntax highlighting for input (via `comint-fontify-input-mode`)
  and for the toplevel's responses
- Persistent input history across sessions
- Clickable error locations (via `compilation-shell-minor-mode`)
- Quick switching between source and REPL with `C-c C-z`
- Support for both the standard `ocaml` toplevel and [utop](#choosing-a-toplevel)
- A backend for [neotop](#the-neotop-backend), over nREPL

To get started, enable `neocaml-repl-minor-mode` (which adds REPL
keybindings to your OCaml buffers), then press `C-c C-z` to start
a REPL session:

```emacs-lisp
;; Enable for both .ml and .mli files at once
(add-hook 'neocaml-base-mode-hook #'neocaml-repl-minor-mode)
```

If you're using `use-package` you'd probably do something like:

```emacs-lisp
(use-package neocaml
  :ensure t
  :config
  (add-hook 'neocaml-base-mode-hook #'neocaml-repl-minor-mode)
  ;; other config options...
  )
```

The following keybindings are available when `neocaml-repl-minor-mode` is active:

!!! note
    `C-c C-c` is bound to `compile` in the base mode. When
    `neocaml-repl-minor-mode` is enabled, it is rebound to
    `neocaml-repl-send-definition`.

| Keybinding | Command | Description |
|------------|---------|-------------|
| `C-c C-z` | `neocaml-repl-switch-to-repl` | Start OCaml REPL or switch to it if already running |
| `C-c C-c` | `neocaml-repl-send-definition` | Send the current definition to the REPL |
| `C-c C-r` | `neocaml-repl-send-region` | Send the selected region to the REPL |
| `C-c C-b` | `neocaml-repl-send-buffer` | Send the entire buffer to the REPL |
| `C-c C-u` | `neocaml-repl-load-file` | Load the current file into the REPL via `#use` |
| `C-c C-e` | `neocaml-repl-send-phrase` | Send the current phrase (code up to next `;;`) to the REPL |
| `C-c C-s` | `neocaml-repl-send-phrase-and-step` | Send the current phrase, then move to the next one |
| `C-c C-q` | `neocaml-repl-interrupt` | Interrupt the current evaluation in the REPL |
| `C-c C-k` | `neocaml-repl-clear-buffer` | Clear the REPL buffer |

Here's a short session - `C-c C-b` sends the buffer, and `C-c C-z` jumps to
the REPL to try the new definitions out:

![An OCaml buffer is sent to the toplevel with C-c C-b and the definitions come back highlighted like OCaml code, then C-c C-z jumps to the REPL, where an expression is typed and evaluated](images/neocaml-repl-session.gif)

!!! tip
    In the REPL buffer itself, `C-c C-z` switches back to the source
    buffer you came from, so you can quickly bounce between source and REPL.

`C-c C-s` (`neocaml-repl-send-phrase-and-step`) is handy for working
through a buffer: it sends the phrase at point and then advances to the
start of the next one, so you can evaluate a file phrase by phrase with
repeated presses.

`M-x neocaml-repl-require` loads a findlib package into the REPL via
`#require` (the toplevel needs findlib, e.g. via `topfind` or utop). It
completes over the packages `ocamlfind list` reports for the project's
opam switch, though any name is accepted.

`M-x neocaml-repl-restart` kills the running toplevel and starts a fresh
one in the same buffer. These, along with the commands above, are also
available from the "OCaml REPL" menu.

The REPL buffer also enables `compilation-shell-minor-mode`, so the
file locations in the toplevel's errors, warnings and exception
backtraces (for a file loaded with `C-c C-u`, say) are clickable and
navigable with `next-error` / `previous-error`. The errors in a phrase
you type or send point into the phrase itself (`Line 1, characters
8-15:`), with the offending code shown right below, so they have no file
to visit.

## Per-project REPLs

Each project gets its own dedicated REPL. When you start or send to a
REPL from a source file, neocaml derives the project (via `project.el`,
falling back to the directory containing a `dune-project`) and routes to
a per-project buffer named after `neocaml-repl-buffer-name` plus the
project, e.g. `*OCaml: myproject*`. Files outside any project share the
base `*OCaml*` buffer.

This means you can have several OCaml projects open at once, each with
its own toplevel, and the send commands always reach the right one. It
also means `M-x neocaml-dune-utop` (see below) and the regular send
commands target the same per-project REPL.

In a monorepo, where several dune projects live below the `project.el`
root, each dune project gets its own REPL, named with its path inside
the repository, e.g. `*OCaml: mono/pkgs/core*`. That matters for
`dune utop`, which only loads the libraries of the dune project it runs
in.
The dune project root is the nearest directory containing one of the
files in `neocaml-dune-project-root-files` (by default `dune-project`).

## Input Syntax Highlighting

By default, code you type in the REPL is fontified using tree-sitter
via `comint-fontify-input-mode`, giving you the same syntax highlighting
as in regular `.ml` buffers.

To disable this and use only basic REPL font-lock:

```emacs-lisp
(setq neocaml-repl-fontify-input nil)
```

!!! tip
    You can also get language-aware indentation for REPL input by
    leveraging `comint-indent-input-line-default`, which delegates
    indentation to the same indirect buffer used for font-lock:

    ```emacs-lisp
    (add-hook 'neocaml-repl-mode-hook
              (lambda ()
                (setq-local indent-line-function
                            #'comint-indent-input-line-default)
                (setq-local indent-region-function
                            #'comint-indent-input-region-default)))
    ```

    This is experimental - tree-sitter parsers see the entire comint
    buffer (prompts, output, and input), so indentation may be
    approximate for complex multi-line input.

## Output Syntax Highlighting

The toplevel's responses are fontified with tree-sitter as well. In
`val x : int list = [1; 2]` or `type t = A | B`, the signature is
highlighted like it would be in an `.mli` buffer and the value like it
would be in an `.ml` buffer, while the values the toplevel doesn't
print, such as `<fun>` and `<abstr>`, stay plain. The `Exception:` of an
uncaught exception gets the warning face, like errors and warnings do.

![An OCaml file and neocaml's REPL below it, with the toplevel's responses highlighted like regular OCaml code](images/neocaml-repl-output.png)

To keep just the basic highlighting for the output:

```emacs-lisp
(setq neocaml-repl-fontify-output nil)
```

## Configuration

You can customize the OCaml REPL integration with the following variables:

```emacs-lisp
;; Add extra command-line arguments to the default OCaml toplevel.
;; The default is '("-nopromptcont"), which disables continuation
;; prompts for cleaner multi-line input in comint.  Make sure to
;; preserve it when adding your own flags:
(setq neocaml-repl-program-args '("-nopromptcont" "-short-paths" "-color=never"))

;; Change the base REPL buffer name (default: "*OCaml*").  Per-project
;; REPLs derive their name from this, e.g. "*OCaml: myproject*".
(setq neocaml-repl-buffer-name "*OCaml-REPL*")
```

REPL input history is persisted across sessions automatically.
You can configure this with `neocaml-repl-history-file` (set to
`nil` to disable) and `neocaml-repl-history-size` (default 1000).

### Choosing a toplevel

`neocaml-repl-flavor` selects which toplevel to launch:

- `ocaml` (the default) - the standard ocaml toplevel, using
  `neocaml-repl-program-name` and `neocaml-repl-program-args`.
- `utop` - [utop](https://github.com/ocaml-community/utop), an improved
  toplevel with auto-completion, syntax highlighting, and a rich history.
- `dune-utop` - `dune utop` for the current dune project, so the
  project's libraries are available. It runs from the project root and
  follows `neocaml-dune-program` and `neocaml-dune-use-opam-exec`, like
  the other dune commands. `M-x neocaml-dune-utop` starts one whatever
  this is set to.

Set it globally or per project via `.dir-locals.el`; the REPL reads it
when it starts (restart an existing one with `M-x neocaml-repl-restart`
to apply a change). The active flavor is shown in the REPL's mode line,
e.g. `OCaml-REPL[utop]`.

```emacs-lisp
(setq neocaml-repl-flavor 'utop)
```

!!! note
    Don't pass utop's `-emacs` flag here. It activates a structured
    protocol that the comint-based REPL doesn't speak; plain `utop`
    works fine with `neocaml-repl`. If you want that protocol, use the
    dedicated [`neocaml-utop`](#the-utop-protocol-backend) backend
    described below.

!!! note
    If Emacs can't find `utop` or `ocaml`, your shell `PATH` may not be
    inherited. See
    [Troubleshooting](troubleshooting.md#ocamllsp-not-found-macos-gui-emacs)
    for the fix.

## The utop protocol backend

`neocaml-utop` is an alternative toplevel integration that drives utop
through its native editor protocol (`utop -emacs`) instead of treating
it as a plain comint stream. It's a separate module from `neocaml-repl`;
use whichever you prefer. `neocaml-repl` remains the right choice for the
standard `ocaml` toplevel, which has no protocol of its own.

In protocol mode utop does no rendering itself and reports structured
information that a raw stream can't, which lets `neocaml-utop`:

- separate output, results, errors, and warnings without guessing from
  the text;
- underline the **exact** sub-expression a parse or type error points at,
  back in your source buffer (see the `neocaml-utop-error-face` face),
  rather than just the line;
- answer completion from utop's own engine, wired into
  `completion-at-point` in the transcript.

![C-c C-c sends a definition to utop and its type shows up next to it and in the transcript, a second definition with a type error gets the offending expression underlined in the source, and in the transcript TAB completes List.fo from utop's own candidates before the phrase is evaluated](images/neocaml-utop-session.gif)

As in `neocaml-repl`, the locations of errors, warnings and backtraces in
files (for a file loaded with `C-c C-u`, say) are clickable in the
transcript, via `compilation-shell-minor-mode`.

The transcript is a comint derivative, so input editing, history (with
optional persistence via `neocaml-utop-history-file`), and read-only
prompts work as usual.

Completion in the transcript (`TAB`) goes through `completion-at-point`,
so it plugs into whatever UI you use on top of it, like
[corfu](https://github.com/minad/corfu) or
[company](https://github.com/company-mode/company-mode). The transcript
is a comint buffer rather than a `prog-mode` one, so if you enable corfu
from `prog-mode-hook`, add it to `neocaml-utop-mode-hook` as well (or use
`global-corfu-mode`). With `corfu-auto`, setting `corfu-auto-trigger` to
`"."` pops up a module's members right after you type `List.`.

Enable the source-buffer minor mode to get the keybindings, then press
`C-c C-z` to start a session:

```emacs-lisp
(add-hook 'neocaml-base-mode-hook #'neocaml-utop-minor-mode)
```

The keybindings mirror `neocaml-repl-minor-mode`:

| Keybinding | Command | Description |
|------------|---------|-------------|
| `C-c C-z` | `neocaml-utop-switch-to-utop` | Start utop or switch to a running session |
| `C-c C-c` | `neocaml-utop-send-definition` | Send the definition at point |
| `C-c C-r` | `neocaml-utop-send-region` | Send the active region |
| `C-c C-b` | `neocaml-utop-send-buffer` | Send the whole buffer |
| `C-c C-e` | `neocaml-utop-send-phrase` | Send the phrase at point (code up to `;;`) |
| `C-c C-s` | `neocaml-utop-send-phrase-and-step` | Send the phrase, then move to the next one |
| `C-c C-u` | `neocaml-utop-load-file` | Load the current file via `#use` |
| `C-c C-q` | `neocaml-utop-interrupt` | Interrupt the utop process |
| `C-c C-k` | `neocaml-utop-clear-buffer` | Clear the transcript buffer |

Choose between plain utop and `dune utop` with `neocaml-utop-flavor`
(`utop` or `dune-utop`), set globally or per project via `.dir-locals.el`;
`dune-utop` makes the project's own libraries available in the toplevel,
and runs dune the same way as the `neocaml-repl` flavor of that name.
`M-x neocaml-utop-require` loads a findlib package via `#require`, with
the same package completion as `neocaml-repl-require`.

Sending a phrase or definition from a source buffer also shows its
result (or error) two ways, SLIME/CIDER style, while the full output
still goes to the transcript: echoed in the minibuffer, and inline in
the source buffer as a `=> ...` overlay at the end of the evaluated form
(the overlay clears on the next evaluation or when you edit the code).
Toggle either independently:

```emacs-lisp
(setq neocaml-utop-echo-eval-result nil)    ; no minibuffer echo
(setq neocaml-utop-inline-eval-result nil)  ; no inline => overlay
```

Region and buffer sends evaluate every `;;`-separated phrase in the
selection, not just the first. In the transcript itself, `RET` submits
the input when it forms a complete phrase (ends with `;;`, or is a `#`
directive) and otherwise inserts a newline, so you can type multi-line
phrases naturally; `RET` on a blank line submits regardless. Input you
type is fontified with tree-sitter (via `comint-fontify-input-mode`),
which you can turn off with `neocaml-utop-fontify-input`, and so are
utop's responses, unless you turn off `neocaml-utop-fontify-output`. When an
evaluation fails, the underlined span in the source carries the error
message as its tooltip.

!!! note
    `neocaml-utop` needs utop (it relies on the `-emacs` protocol), so it
    doesn't apply to the standard `ocaml` toplevel. Pick one backend per
    buffer: enable either `neocaml-repl-minor-mode` or
    `neocaml-utop-minor-mode`, since they share the same keybindings.

## The neotop backend

`neocaml-neotop` is a third toplevel integration, for
[neotop](https://github.com/bbatsov/neotop), an OCaml toplevel that sits
behind an [nREPL](https://nrepl.org) server. Here neocaml is an nREPL
client: it sends requests over a socket and every response says which
request it answers, so nothing has to be guessed from a stream of text.
You'll need neotop installed, with `neotop-server` on your `PATH`.

Enable the source-buffer minor mode, then press `C-c C-z` to start a
session:

```emacs-lisp
(add-hook 'neocaml-base-mode-hook #'neocaml-neotop-minor-mode)
```

The keybindings are the ones of the other two backends:

| Keybinding | Command | Description |
|------------|---------|-------------|
| `C-c C-z` | `neocaml-neotop-switch-to-neotop` | Start neotop or switch to a running session |
| `C-c C-c` | `neocaml-neotop-send-definition` | Send the definition at point |
| `C-c C-r` | `neocaml-neotop-send-region` | Send the active region |
| `C-c C-b` | `neocaml-neotop-send-buffer` | Send the whole buffer |
| `C-c C-e` | `neocaml-neotop-send-phrase` | Send the phrase at point (code up to `;;`) |
| `C-c C-s` | `neocaml-neotop-send-phrase-and-step` | Send the phrase, then move to the next one |
| `C-c C-u` | `neocaml-neotop-load-file` | Load the current file |
| `C-c C-q` | `neocaml-neotop-interrupt` | Stop the evaluation that's running |
| `C-c C-k` | `neocaml-neotop-clear-buffer` | Clear the transcript buffer |

It does what `neocaml-utop` does (results echoed in the minibuffer and
shown inline as a `=> ...` overlay, the part of the code an error is in
underlined in the source buffer, completion in the transcript, clickable
error locations, history, tree-sitter highlighting for the input and the
responses), plus a few things that need a server on the other end:

- Completion works in source buffers as well, with the type of every
  candidate. It comes after the other completion functions there, so a
  language server keeps answering first. Turn it off with
  `neocaml-neotop-completion-at-point`.
- Eldoc shows the signature of the name at point, as the toplevel knows
  it, which includes whatever you defined at the prompt
  (`neocaml-neotop-eldoc`).
- `M-x neocaml-neotop-doc` shows the signature and the doc comment of a
  name, and `M-x neocaml-neotop-type-of-region` the type of an expression
  without evaluating it.
- `C-c C-q` stops the evaluation that's running and leaves the toplevel
  and its definitions alone (`C-c C-c` does the same in the transcript).
- Code that reads standard input (e.g. `read_line ()`) gets a `stdin:`
  prompt in the minibuffer. `C-g` there interrupts the evaluation.
- `neocaml-neotop-load-file` sends the contents of the file, and errors
  in it are reported against the file and underlined in its buffer.

Set `neocaml-neotop-flavor` to `dune` (globally or in `.dir-locals.el`)
to get a toplevel with the libraries of the current dune project loaded,
started at the project's root. After you change a library's code,
`M-x neocaml-neotop-reload` builds the project and loads the libraries
again, in the same toplevel. `M-x neocaml-neotop-require` loads a findlib
package, and `neocaml-neotop-server-args` takes extra arguments for the
server (e.g. `-open`, `-I` or `-require`).

neotop doesn't need a `;;` to end a phrase, so region and buffer sends
don't add one. In the transcript `RET` still submits the input when it
ends with `;;` or is a `#` directive, and inserts a newline otherwise, so
you can type phrases of several lines. `RET` on a blank line submits
whatever is there.

### Sharing a toplevel

A neotop server can have several clients at once, and they all talk to
the same toplevel. Start one in a terminal at the root of your project:

```shell
$ neotop server
nREPL server started on port 54455 on host 127.0.0.1 - nrepl://127.0.0.1:54455
```

and join it with `M-x neocaml-neotop-connect`, which offers the port
from the `.nrepl-port` file the server wrote. A REPL in a terminal
(`neotop -p PORT`) or a coding agent using the `neotop` commands can be
on the same server, and a definition any of them makes is there for the
others. Killing the transcript buffer leaves such a server running, while
a server that neocaml started itself goes away with its transcript.

!!! note
    One evaluation runs at a time on a server, and completion, eldoc and
    the lookups wait for it. While something is running they stay quiet
    instead of making you wait.
