# GraphDrawer - build & run helpers.
#
# Added in December 2026 as part of an AI-assisted cleanup of this 2016 project
# (see README.md, "What changed in 2026"). The OCaml sources are unchanged; this
# file only wraps the original compile commands (see docs/pl/compile.sh) so they
# work with a current OCaml toolchain, where `graphics` is a separate package.
#
# Run `make` (or `make help`) to list the targets.

SRC_DIR       := src
BUILD_DIR     := _build
EXAMPLES_DIR  := examples
BIN           := $(BUILD_DIR)/graphdrawer

# OCaml version used for the repo-local opam switch created by `make setup`.
OCAML_VERSION ?= 4.14.2
OPAM_PACKAGES := ocamlfind graphics

UNAME := $(shell uname -s)

# Use the repo-local opam switch (./_opam) when it exists; otherwise rely on
# whatever OCaml toolchain is on PATH (it needs ocamlfind + graphics).
ifneq ($(wildcard _opam),)
  EXEC := opam exec --switch=$(CURDIR) --
else
  EXEC :=
endif
OCAMLFIND := $(EXEC) ocamlfind

# On macOS, Graphics needs an X server (XQuartz). If DISPLAY is not set yet
# (e.g. XQuartz was just installed and you have not logged out/in), use :0 and
# start XQuartz on demand.
XQUARTZ_APP := /Applications/Utilities/XQuartz.app
ifeq ($(UNAME),Darwin)
  ifeq ($(strip $(DISPLAY)),)
    export DISPLAY := :0
    START_XQUARTZ := 1
  endif
endif

.DEFAULT_GOAL := help
.PHONY: help setup system-deps opam-switch build run example1 example2 repl \
        x11 toolchain clean distclean

help: ## Show this help
	@echo "GraphDrawer - available targets:"
	@awk 'BEGIN {FS = ":.*## "} /^[a-zA-Z0-9_-]+:.*## / {printf "  \033[36m%-12s\033[0m %s\n", $$1, $$2}' $(MAKEFILE_LIST)

# ---------------------------------------------------------------------------
# Setup
# ---------------------------------------------------------------------------

setup: system-deps opam-switch ## Install everything needed (opam, X11, local OCaml switch)
	@echo ""
	@echo "Setup complete. Try: make example1"

system-deps: ## Install system dependencies (Homebrew on macOS)
ifeq ($(UNAME),Darwin)
	@command -v brew >/dev/null 2>&1 || { echo "Homebrew is required: https://brew.sh"; exit 1; }
	@command -v opam >/dev/null 2>&1       || brew install opam
	@command -v pkg-config >/dev/null 2>&1 || brew install pkgconf
	@brew list libx11 >/dev/null 2>&1      || brew install libx11
	@[ -d "$(XQUARTZ_APP)" ] || { \
	  echo "Installing XQuartz (X11 server, needed to open the drawing window)."; \
	  echo "The installer asks for your password."; \
	  brew install --cask xquartz; }
else
	@command -v opam >/dev/null 2>&1 || { \
	  echo "Please install opam, pkg-config and the X11 headers first, e.g.:"; \
	  echo "  sudo apt-get install opam pkg-config libx11-dev   # Debian/Ubuntu"; \
	  echo "  sudo dnf install opam pkgconf libX11-devel        # Fedora"; \
	  exit 1; }
endif

opam-switch: ## Create the repo-local opam switch (./_opam) with OCaml + graphics
	@opam switch list >/dev/null 2>&1 || opam init --bare --no-setup -y
	@[ -d _opam ] || opam switch create $(CURDIR) ocaml-base-compiler.$(OCAML_VERSION) -y
	opam install --switch=$(CURDIR) -y $(OPAM_PACKAGES)

# ---------------------------------------------------------------------------
# Build (bytecode, like the original compile.sh - outputs go to _build/)
# ---------------------------------------------------------------------------

build: $(BIN) ## Compile the library and the interactive program

toolchain:
	@$(OCAMLFIND) query graphics >/dev/null 2>&1 || { \
	  echo "OCaml toolchain with 'ocamlfind' and 'graphics' not found."; \
	  echo "Run 'make setup' first."; exit 1; }

$(BUILD_DIR):
	@mkdir -p $@

$(BUILD_DIR)/GraphDrawing.cmo: $(SRC_DIR)/GraphDrawing.ml | toolchain $(BUILD_DIR)
	$(OCAMLFIND) ocamlc -package graphics -c -o $@ $<

$(BUILD_DIR)/program.cmo: $(SRC_DIR)/program.ml $(BUILD_DIR)/GraphDrawing.cmo | toolchain
	$(OCAMLFIND) ocamlc -package graphics,str -I $(BUILD_DIR) -c -o $@ $<

$(BIN): $(BUILD_DIR)/GraphDrawing.cmo $(BUILD_DIR)/program.cmo
	$(OCAMLFIND) ocamlc -package graphics,str -linkpkg -o $@ $^

# ---------------------------------------------------------------------------
# Run
# ---------------------------------------------------------------------------

x11:
ifeq ($(UNAME),Darwin)
	@[ -d "$(XQUARTZ_APP)" ] || { echo "XQuartz is not installed - run 'make setup' first."; exit 1; }
ifeq ($(START_XQUARTZ),1)
	@[ -S /tmp/.X11-unix/X0 ] || { \
	  echo "Starting XQuartz..."; open -ga XQuartz; \
	  for i in $$(seq 1 20); do [ -S /tmp/.X11-unix/X0 ] && break; sleep 0.5; done; }
endif
endif

run: build x11 ## Start the interactive program (follow the prompts)
	$(EXEC) $(BIN)

example1: build x11 ## Draw examples/przyklad1.txt (directed graph, edge list)
	$(EXEC) $(BIN) < $(EXAMPLES_DIR)/przyklad1.txt

example2: build x11 ## Draw examples/przyklad2.txt (undirected graph, adjacency lists)
	$(EXEC) $(BIN) < $(EXAMPLES_DIR)/przyklad2.txt

repl: build x11 ## OCaml toplevel with the GraphDrawing library loaded
	@echo 'GraphDrawing is loaded. Try: open GraphDrawing;;  (exit with #quit;;)'
	@$(EXEC) sh -c 'exec ocaml -I "$$(ocamlfind query graphics)" graphics.cma -I $(BUILD_DIR) $(BUILD_DIR)/GraphDrawing.cmo'

# ---------------------------------------------------------------------------
# Cleanup
# ---------------------------------------------------------------------------

clean: ## Remove build outputs (_build/)
	rm -rf $(BUILD_DIR)

distclean: clean ## Also remove the local opam switch (_opam/)
	rm -rf _opam
