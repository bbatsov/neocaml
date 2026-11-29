# Debugging

neocaml integrates with [dape](https://github.com/svaante/dape) (a
Debug Adapter Protocol client, available from GNU ELPA) and
[ocamlearlybird](https://github.com/hackwaly/ocamlearlybird) for OCaml
debugging. When dape is loaded, neocaml automatically registers its modes with
dape's built-in `ocamlearlybird` configuration.

## Setup

1. Install ocamlearlybird:

   ```
   opam install earlybird
   ```

2. Install dape from GNU ELPA (`M-x package-install RET dape RET`).

3. Compile your program as bytecode. In your
   [`dune` file](https://dune.readthedocs.io/en/stable/reference/dune/executable.html):

   ```
   (executable
    (name main)
    (modes byte exe))
   ```

4. Turn off dune's mapping of the workspace root in your `dune-project`
   (dune 3.7 or newer):

   ```
   (map_workspace_root false)
   ```

   By default dune records the sources' paths as `/workspace_root/...` in the
   debug information, and ocamlearlybird can't find the files then: the
   program runs, but no breakpoint is ever hit.

5. Build with `dune build`.

## Usage

Set breakpoints with `M-x dape-breakpoint-toggle` (or `C-x C-a b`) on the
lines where you want execution to pause. Then start a debug session with `M-x
dape` (or `C-x C-a d`) - it will offer the `ocamlearlybird` config and guess
the program path based on your current buffer name (e.g.,
`_build/default/bin/main.bc`). You can edit the path in the minibuffer if
needed.

![C-x C-a b sets a breakpoint on a let binding and C-x C-a d starts ocamlearlybird, which stops there with the local variables and the stack shown next to the source; C-x C-a s steps into the function being called, C-x C-a o steps back out, C-x C-a n moves to the next line, where the binding's value shows up, and C-x C-a c runs the program to the end, with its output in the REPL below](images/neocaml-dape-debugging.gif)

Once the session starts, dape provides the standard debugging commands:

| Command | Keybinding | Description |
|---|---|---|
| `dape` | `C-x C-a d` | Start a debug session |
| `dape-next` | `C-x C-a n` | Step over |
| `dape-step-in` | `C-x C-a s` | Step into |
| `dape-step-out` | `C-x C-a o` | Step out |
| `dape-continue` | `C-x C-a c` | Continue execution |
| `dape-breakpoint-toggle` | `C-x C-a b` | Toggle breakpoint at point |
| `dape-info` | `C-x C-a i` | Show debugger info (variables, stack, breakpoints) |
| `dape-repl` | `C-x C-a R` | Open the debug REPL |
| `dape-quit` | `C-x C-a q` | Stop the debug session |

## Caveats

- ocamlearlybird only works with **bytecode** (`.bc`) executables, not native code.
- ocamlearlybird doesn't stop on every line. A breakpoint on a `let` binding
  or on the first line of a function's body is hit, while one on a `match`
  arm or on a `fun` passed as an argument often isn't. If the program runs
  past a breakpoint, move it to the enclosing `let`.
- See the [ocamlearlybird documentation](https://github.com/hackwaly/ocamlearlybird)
  for troubleshooting and known limitations.
- ocamlearlybird reports the program's position in dune's copies of the
  sources under `_build/default`. neocaml has dape translate those paths, so a
  stop takes you to the source file itself. It does this through the
  `prefix-local` and `prefix-remote` keys of the `ocamlearlybird` config, and
  leaves them alone if you've set either yourself.
  See [Configuration](configuration.md#build-directory-redirect) for details.
