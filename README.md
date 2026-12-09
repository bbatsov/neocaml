# neocaml

[![MELPA](https://melpa.org/packages/neocaml-badge.svg)](https://melpa.org/#/neocaml)
[![MELPA Stable](https://stable.melpa.org/packages/neocaml-badge.svg)](https://stable.melpa.org/#/neocaml)
[![CI](https://github.com/bbatsov/neocaml/actions/workflows/ci.yml/badge.svg)](https://github.com/bbatsov/neocaml/actions/workflows/ci.yml)
[![Sponsor](https://img.shields.io/badge/Sponsor-%E2%9D%A4-red?logo=github)](https://github.com/sponsors/bbatsov)

`neocaml` is a **n**ew **E**macs package for programming in
[OCaml](https://ocaml.org).  Built on
[Tree-sitter](https://tree-sitter.github.io/tree-sitter/), it provides major
modes for editing OCaml (`.ml`) and OCaml Interface (`.mli`) files with
font-locking, indentation, navigation, and toplevel (REPL) integration.

Beyond OCaml source code, neocaml also supports key parts of the OCaml
ecosystem: [dune](https://dune.build) build files,
[opam](https://opam.ocaml.org) package definitions,
[OCamllex](https://v2.ocaml.org/manual/lexyacc.html) lexer definitions (`.mll`),
[Menhir](http://gallium.inria.fr/~fpottier/menhir/) parser definitions (`.mly`),
[cram](https://dune.readthedocs.io/en/stable/tests.html#cram-tests) test files
(`.t`), and [odoc](https://ocaml.github.io/odoc/) documentation pages (`.mld`),
each with a dedicated major mode.

You can also view compiled OCaml artifacts (`.cmi`, `.cmo`, `.cmx`, etc.)
directly in Emacs via `ocamlobjinfo`.

It's also as cool as Neo from "The Matrix". ;-)

![An OCaml buffer is sent to the toplevel with C-c C-b and the definitions come back highlighted like OCaml code, then C-c C-z jumps to the REPL, where an expression is typed and evaluated](docs/images/neocaml-repl-session.gif)

> [!TIP]
> For detailed configuration, usage guides, and migration help, see the
> [full documentation](https://bbatsov.github.io/neocaml).

## A Quick Look

`C-c C-c` builds the project, and `M-g n` takes you to the exact spot the
compiler is unhappy about:

![C-c C-c runs dune build, the type error shows up in the compilation buffer, and M-g n jumps to the offending constant in the source, with its range highlighted](docs/images/neocaml-compile-next-error.gif)

The structural commands know about OCaml's syntax. `C-M-f` steps over the
elements of a list, `C-M-u` climbs out to the enclosing bracket or `struct`,
and `C-M-SPC` selects the whole thing:

![C-M-f moves over the elements of a list one at a time, C-M-u jumps to its opening bracket and then to the enclosing struct, and C-M-SPC selects the list and then the whole struct ... end block](docs/images/neocaml-structural-navigation.gif)

The rest of the ecosystem gets the same treatment. Here are a `dune` file
and an opam file side by side:

![A dune file with library, ocamllex, menhir and rule stanzas next to an opam file, both highlighted by neocaml](docs/images/neocaml-dune-opam.png)

## Features

- Tree-sitter based font-locking (4 levels) for `.ml` and `.mli` files
- Ocamldoc markup rendering in doc comments: `{b bold}`, `{i italic}`, `[code]`, `{[...]}` and `{@ocaml[...]}` blocks, headings, `{!references}` and `@tags` are displayed with real faces
- Tree-sitter based indentation in three styles (ocp-indent's, and ocamlformat's conventional and janestreet profiles), picked from the project's `.ocamlformat` or `.ocp-indent`, with cycle-indent support
- [OxCaml](https://oxcaml.org/) syntax: modes, kinds, stack allocation, unboxed types and immutable arrays
- Navigation (`beginning-of-defun`, `end-of-defun`, `forward-sexp`, sentence movement with `M-a`/`M-e`)
- Imenu with language-specific categories for `.ml` and `.mli`
- Toggling between implementation and interface via `ff-find-other-file` (`C-c C-a`)
- OCaml toplevel (REPL) integration (`neocaml-repl`), with the toplevel's responses highlighted like OCaml code, clickable error locations, and findlib package completion for `#require`, plus an alternative utop backend (`neocaml-utop`) that speaks utop's native protocol for precise error highlighting and completion, and one for [neotop](https://github.com/bbatsov/neotop) (`neocaml-neotop`), an nREPL client with completion and signatures from the toplevel in source buffers
- Comment support: `fill-paragraph` (`M-q`), comment continuation (`M-j`), and `comment-dwim` (`M-;`)
- Electric indentation on delimiter characters
- opam file editing (`neocaml-opam-mode`) with font-lock, indentation, imenu, and `opam lint` integration (flymake and [flycheck](https://github.com/flycheck/flycheck))
- dune file editing (`neocaml-dune-mode`) for dune, dune-project, and dune-workspace files
- dune build commands (`neocaml-dune-interaction-mode`): build, test, clean, promote, fmt, exec (with watch mode via prefix arg), plus running the current file's tests and reviewing and promoting their output
- OCamllex file editing (`neocaml-ocamllex-mode`) with font-lock, indentation, imenu, and OCaml language injection (Emacs 30+)
- Menhir file editing (`neocaml-menhir-mode`) with font-lock, indentation, imenu, and OCaml language injection (Emacs 30+)
- OCaml/JSX file editing (`neocaml-mlx-mode`) for `.mlx` files (Melange/React and similar PPX-driven OCaml-JSX), with embedded JSX highlighting via `tsx` language injection (Emacs 30+)
- Cram test file editing (`neocaml-cram-mode`) with font-lock for commands, output, modifiers, and prose, and keys for running the test and promoting its output
- odoc documentation editing (`neocaml-odoc-mode`) with font-lock, indentation, imenu, and language injection into `{@lang[...]}` code blocks for OCaml, dune, and opam (Emacs 30+)
- Easy installation of `ocaml` and `ocaml-interface` tree-sitter grammars via `M-x neocaml-install-grammars` (and the `tsx`/JSX grammar via `M-x neocaml-mlx-install-grammar`)
- Compilation error regexp for `M-x compile` (errors, warnings, alerts, backtraces)
- `_build` directory awareness (offers to switch to source when opening build artifacts)
- Eglot integration (with [ocaml-eglot](https://github.com/tarides/ocaml-eglot) support)
- Debugging via [dape](https://github.com/svaante/dape) + [ocamlearlybird](https://github.com/hackwaly/ocamlearlybird) (bytecode)
- Prettify-symbols for common OCaml operators

## Quick Start

`neocaml` is available on [MELPA](https://melpa.org/#/neocaml):

```emacs-lisp
(use-package neocaml
  :ensure t)
```

If the required tree-sitter grammars are not installed, run
`M-x neocaml-install-grammars`. Eglot is auto-configured - just run
`M-x eglot` in an OCaml buffer (requires
[ocaml-lsp-server](https://github.com/ocaml/ocaml-lsp)).

See the [documentation](https://bbatsov.github.io/neocaml/installation/) for
alternative installation methods and detailed configuration.

## Funding

While neocaml is free software and will always be, the project would benefit
from some funding. Consider supporting its ongoing development if you find it
useful.

You can support the development of neocaml via:

- [GitHub Sponsors](https://github.com/sponsors/bbatsov)
- [Patreon](https://www.patreon.com/bbatsov)
- [PayPal](https://www.paypal.me/bbatsov)

## Roadmap

Curious where neocaml is headed? See [ROADMAP.md](ROADMAP.md) for ideas and
planned improvements. Feedback and contributions on any of them are welcome.

## Contributing

See [CONTRIBUTING.md](CONTRIBUTING.md) for development setup, debugging, and
how to run tests. Architecture and design notes live in [doc/DESIGN.md](doc/DESIGN.md).

## License

Copyright (c) 2025-2026 Bozhidar Batsov and [contributors](https://github.com/bbatsov/neocaml/graphs/contributors).

Distributed under the GNU General Public License, version 3 or later. See [LICENSE](LICENSE) for details.
