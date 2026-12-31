# OCamlEditor

[![Build and Install](https://github.com/ftovagliari/ocamleditor/actions/workflows/workflow.yml/badge.svg?branch=develop)](https://github.com/ftovagliari/ocamleditor/actions/workflows/workflow.yml)
![OCaml](https://img.shields.io/badge/OCaml-5.4.0%20–%205.5.2-ec6813)
![License](https://img.shields.io/badge/license-LGPL--3.0-blue)

**A lightweight IDE for OCaml, with an integrated build system.**

OCamlEditor is a source code editor and build tool written entirely in OCaml,
with a GTK 3 user interface (LablGtk3). It helps you edit code, browse API
references and build your projects without leaving the editor.

## Highlights

- **Integrated build system:** targets, external tasks and run configurations
- **Dune support:** generate Dune files from the project model
- **Code assistance:** completion, quick info and navigation powered by Merlin
  and ocp-index
- **Outline view:** the structure of the current module, class elements included
- **Per-project OPAM switch**
- **Git diff margin:** compare against `HEAD` or the staging area
- **Quick start:** new projects from templates

## Requirements

- Linux (the build depends on `inotify`)
- OPAM
- OCaml **5.4.0 to 5.5.2**
- GTK 3 and libcurl development libraries
- Graphviz `dot` (optional, for module dependency graphs)

The OCaml libraries are declared in [`ocamleditor.opam`](ocamleditor.opam),
including a pinned version of
[LablGtk3](https://github.com/ftovagliari/lablgtk/tree/develop).

## Installation

The recommended way is to install OCamlEditor with OPAM into the current
switch:

```sh
git clone https://github.com/ftovagliari/ocamleditor.git
cd ocamleditor
opam install .
```

OPAM installs the dependencies, builds the project and installs it. No `sudo` is
needed for the installation itself. Then run:

```sh
ocamleditor
```

To uninstall:

```sh
opam remove ocamleditor
```

## Building from source

For development, install only the dependencies and build in place:

```sh
opam install . --deps-only
opam exec -- ocaml build.ml ocamleditor
./src/ocamleditor.opt
```

To build a bytecode executable instead:

```sh
opam exec -- ocaml build.ml ocamleditor-bytecode
```

## Contributing

Contributions are welcome, whether it is a bug report, a fix or a new feature.

- Report bugs and suggest features on the
  [issue tracker](https://github.com/ftovagliari/ocamleditor/issues).
- To contribute code, fork the repository, create a branch from the latest
  `develop` and open a pull request that targets `develop`.
- Set up your environment as described in
  [Building from source](#building-from-source). The LablGtk3 version used by
  the project is a [fork](https://github.com/ftovagliari/lablgtk/tree/develop),
  pinned in `ocamleditor.opam`.
- Follow the [formatting guidelines](.agents/rules/ocaml_formatting.md).
- Do not edit the generated `dune` files by hand: they are derived from
  `ocamleditor.project.json`.

See the [CHANGELOG](CHANGELOG) for release notes.

## License

OCamlEditor is distributed under the GNU Lesser General Public License,
version 3. See [COPYING](COPYING).

The OCamlEditor logo and icons are licensed under
[Creative Commons BY-NC-ND 3.0](https://creativecommons.org/licenses/by-nc-nd/3.0/).
