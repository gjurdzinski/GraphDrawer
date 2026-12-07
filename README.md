# GraphDrawer

An OCaml library and an interactive program for drawing graphs, both simple
(undirected) and directed, with the OCaml `Graphics` module. Vertices are laid
out on a circle automatically. You can then move them with the mouse.

> [!NOTE]
> **Project history**
>
> - **2016: original project, written by hand.** Grzegorz Jurdziński wrote
>   the OCaml code, the comments and the Polish documentation by hand, with no
>   AI tools, as a university project at the Institute of Computer Science,
>   University of Wrocław (*II UWr*). It was published on GitHub in October
>   2016.
> - **December 2026: repository cleanup, done with AI.** An AI assistant
>   ([Claude Code](https://claude.com/claude-code)) wrote this README and the
>   `Makefile`, reorganized the folders and removed stale build outputs.
>   **The OCaml source code was not changed.** For the full list, see
>   [What changed in 2026](#what-changed-in-2026-ai-assisted-cleanup).

<p align="center">
  <img src="docs/screenshots/example1-directed.png" alt="Directed graph from examples/przyklad1.txt" width="45%">
  &nbsp;
  <img src="docs/screenshots/example2-undirected.png" alt="Undirected graph from examples/przyklad2.txt, with filled vertices" width="45%">
  <br>
  <em>Left: <code>make example1</code> (a directed graph). Right: <code>make example2</code> (an undirected graph) after pressing <code>f</code> for filled vertices.</em>
</p>

## Features

- Simple and directed graphs, with a label and a colour on every vertex and edge.
- Automatic circular layout. Edges stop at the vertex outlines, directed edges
  get arrowheads, and edge labels sit beside their edges.
- Interactive mode:
  - move vertices with the mouse;
  - reset the layout;
  - switch between filled and outlined vertices;
  - load another graph.
- A reusable library built from functors and module signatures (`VERTEX`,
  `EDGE`, `GRAPH`, `GRAPH_DRAWING`), so the graph representation is separate
  from the drawing code.

## Quick start

```sh
make setup      # one-time: installs opam + X11 and builds a local OCaml switch
make example1   # draw the directed example graph
make run        # define your own graph interactively
```

Run `make` with no arguments to list all the targets.

## Requirements

- **macOS with [Homebrew](https://brew.sh)**, or **Linux**.
- **An X11 server.** `Graphics` draws into an X11 window. On macOS this means
  [XQuartz](https://www.xquartz.org/).
- **OCaml with `ocamlfind` and `graphics`.** `graphics` has not been part of
  the standard OCaml distribution since 4.09, so the original 2016 build
  commands no longer work as written.

`make setup` installs all of this:

| Step | macOS | Linux |
|------|-------|-------|
| System packages | `brew install opam pkgconf libx11` and `brew install --cask xquartz` (asks for your password) | Install them yourself first, e.g. `sudo apt-get install opam pkg-config libx11-dev` |
| OCaml | Creates a local opam switch in `./_opam` with OCaml 4.14.2, `ocamlfind` and `graphics`. The first run takes a few minutes. | same |

The local switch keeps your global OCaml setup untouched. If you already have an
OCaml toolchain with `ocamlfind` and `graphics` on your `PATH`, skip
`make setup`. When `_opam/` doesn't exist, the Makefile uses the tools on your
`PATH`.

On macOS, you'd normally need to log out and back in after installing XQuartz.
The Makefile avoids that: if `DISPLAY` isn't set, it uses `:0` and starts
XQuartz itself.

## Make targets

| Target | What it does |
|--------|--------------|
| `make` / `make help` | Lists the targets |
| `make setup` | Installs the system dependencies and creates the local opam switch (`system-deps` + `opam-switch`) |
| `make build` | Compiles the library and the program into `_build/` |
| `make run` | Starts the interactive program |
| `make example1` | Draws [`examples/przyklad1.txt`](examples/przyklad1.txt): a directed graph given as an edge list |
| `make example2` | Draws [`examples/przyklad2.txt`](examples/przyklad2.txt): an undirected graph given as adjacency lists |
| `make repl` | Opens an OCaml toplevel with the `GraphDrawing` library loaded |
| `make clean` | Removes `_build/` |
| `make distclean` | Removes `_build/` and the local opam switch `_opam/` |

## Using the interactive program

`make run` starts the program. It asks in the terminal for the graph type, the
vertices and the edges, then opens a drawing window.

### Controls in the drawing window

| Action | Mouse | Key |
|--------|-------|-----|
| Move a vertex | Press the button on the vertex, release where it should go | |
| Put all vertices back on the circle | `RESET` button | `r` |
| Switch between filled and outlined vertices | `CHANGE FILLING` button | `f` |
| Close the window and go back to the terminal to define a new graph | `NEW GRAPH` button | `q` |

Back in the terminal, type `q` (or `quit`) to exit.

### Input format

The program reads one item per line, with fields separated by single spaces.
Labels can't contain spaces. Vertices are numbered from `0` in the order they
are defined. The available colours are `black`, `white`, `red`, `green`,
`blue`, `yellow`, `cyan` and `magenta`.

You can type the input or pipe a file into the program, which is what
`make example1` does. Here is
[`examples/przyklad1.txt`](examples/przyklad1.txt) with annotations:

```text
directed        <- graph type: directed | d | undirected | u   (q | quit exits)
list_e          <- edge format: list_e (edge list) | list_v (adjacency lists)
6               <- number of vertices
a magenta       <- one line per vertex: <label> <colour>   (this is vertex 0)
b red           <- vertex 1
c green
d blue
e yellow
f cyan
7               <- list_e only: number of edges
0 1 A black     <- one line per edge: <from> <to> <label> <colour>
1 2 B black
2 0 C red
2 3 D black
3 4 E black
1 5 F black
0 4 G black
q               <- read after the drawing window is closed: quit
```

With `list_v`, the program doesn't ask for an edge count. Instead, line *i*
lists the neighbours of vertex *i* as repeated `<vertex> <label> <colour>`
triples. In [`examples/przyklad2.txt`](examples/przyklad2.txt), line 0 is
`1 A black 2 B green 3 C red 4 D blue`. That example lists every undirected
edge from both of its ends, so the program prints
`Warning: adding existing edge, skipping` for each second copy. These warnings
are expected. For undirected graphs given as adjacency lists, the program also
prints an `Adding edge from …` line for every edge it reads.

## Using it as a library

All the library code is in [`src/GraphDrawing.ml`](src/GraphDrawing.ml); the
interactive program in [`src/program.ml`](src/program.ml) is one client of it.
The library defines the module signatures `VERTEX`, `EDGE`, `GRAPH` and
`GRAPH_DRAWING`, the functors that implement them, and these ready-made
instances:

| Module | What it is |
|--------|-----------|
| `V` | Vertices: a label, a colour (`Graphics.color`) and coordinates. Every vertex has a hidden unique id, which decides equality. |
| `E` / `DE` | Undirected and directed edges between two vertices, each with a label and a colour |
| `G` / `DG` | Simple and directed graphs: membership tests, successors and predecessors, add and remove, fold and iter |
| `GD` / `DGD` | Drawings of `G` and `DG` graphs: create, draw, redraw, reset; move and recolour vertices and edges; change line width, vertex radius and filling |

`GD.create g ()` places the vertices on a circle that fits the window and
accepts these optional arguments:

- `~v_r`: vertex radius, default `10`;
- `~r`: layout circle radius, fitted to the window by default;
- `~size`: window size, default `(900, 700)`;
- `~filling`: filled vertices, default `false`;
- `~line_width`: default `2`;
- `~font`: default `12`;
- `~set_coords`: place the vertices on the circle, default `true`.

The signatures in the source are commented (in Polish). The original manual
in [`docs/pl/instrukcja_obslugi.txt`](docs/pl/instrukcja_obslugi.txt) describes
every module.

Try it in `make repl`:

```ocaml
open GraphDrawing;;

let a = V.create ~lab:"a" ~col:Graphics.red ()
and b = V.create ~lab:"b" ~col:Graphics.green ()
and c = V.create ~lab:"c" ~col:Graphics.blue ();;

let g = List.fold_left G.add_v G.empty [a; b; c];;
let g = List.fold_left G.add_e g
          [E.create a b ~lab:"ab" ();
           E.create b c ~lab:"bc" ();
           E.create c a ~lab:"ca" ~col:Graphics.red ()];;

let gd = GD.create g ~filling:true ();;
GD.draw gd;;                    (* opens the window *)
GD.move_v_by gd a (0, -150);;   (* changes redraw automatically *)
GD.close_window ();;
```

To use the library in your own program, compile it in the same way as
`src/program.ml`. The `build` target in the [`Makefile`](Makefile) shows the
exact `ocamlfind ocamlc` commands.

## Project structure

```text
.
├── Makefile                    build/run helpers (added 2026)
├── README.md                   this file (rewritten 2026)
├── src/
│   ├── GraphDrawing.ml         the graph & drawing library (2016)
│   └── program.ml              the interactive program (2016)
├── examples/
│   ├── przyklad1.txt           directed graph, edge list (2016)
│   └── przyklad2.txt           undirected graph, adjacency lists (2016)
└── docs/
    ├── pl/                     original Polish documentation (2016, unchanged)
    │   ├── instrukcja_obslugi.txt      user & library manual
    │   ├── instrukcja_kompilacji.txt   compilation notes
    │   └── compile.sh                  original build script
    └── screenshots/            screenshots of the two examples (2026)
```

## Known quirks (left as they were in 2016)

The 2026 cleanup didn't touch the code, so these quirks are still there:

- `G.find_v` and `G.find_e_f` (and their `DG` versions) return the elements
  for which the predicate is **false**, although the comment says the
  opposite. The interactive program relies on this inverted behaviour to find
  the clicked vertex. As a result, `GD.find_v_by_label` and
  `GD.find_e_by_label` return the elements whose label does *not* match.
- With today's default X11 font, the `NEW GRAPH` and `CHANGE FILLING` labels
  are wider than their 100-pixel buttons and overlap (you can see this in the
  screenshots). The problem is only visual, because the clickable areas are
  fixed 100 × 50 boxes.

## What changed in 2026 (AI-assisted cleanup)

In December 2026, Claude Code, an AI coding assistant, did the following at the
author's request. The goal was to make the repository presentable and easy to
run again:

- **README rewritten in English.** It used to be a two-line pointer to the
  Polish docs. The input format, controls and library overview here are
  translated or summarised from the original Polish manual and the source code.
- **`Makefile` added.** It covers dependency setup (Homebrew, a local opam
  switch with OCaml 4.14.2, `ocamlfind`, `graphics`), building into `_build/`,
  the `run`/`example1`/`example2`/`repl` targets, and starting XQuartz on macOS.
  The compile steps are the original ones from `compile.sh`, adapted to
  `ocamlfind` because `graphics` is now a separate package.
- **Files moved into folders with `git mv`; contents unchanged.** The sources
  went to `src/`, the example inputs to `examples/`, and the Polish docs and
  `compile.sh` to `docs/pl/`.
- **Committed build outputs removed.** These were `program`, `*.cmo` and
  `*.cmi`: 2016 bytecode that doesn't run on a current OCaml. `.gitignore` now
  covers `_build/`, `_opam/` and compiled files.
- **Screenshots added** in `docs/screenshots/`, taken from the unmodified
  program.

**Not changed:**

- `src/GraphDrawing.ml` and `src/program.ml` are byte-for-byte identical to
  the 2016 versions;
- the example inputs and the Polish documentation are also unchanged;
- `docs/pl/compile.sh` is kept for history. It expects the old flat layout and
  an OCaml older than 4.09.

## Original documentation (Polish)

- [`docs/pl/instrukcja_obslugi.txt`](docs/pl/instrukcja_obslugi.txt): user manual and library reference
- [`docs/pl/instrukcja_kompilacji.txt`](docs/pl/instrukcja_kompilacji.txt): compilation instructions
