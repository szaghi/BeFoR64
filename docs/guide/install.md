---
title: Installation
---

# Installation

## Requirements

A modern Fortran compiler with Fortran 2003+ support.

Dependencies live in `src/third_party/` and are fetched automatically
by each build path below.

## One-line install

```bash
curl -fsSL https://github.com/szaghi/BeFoR64/releases/latest/download/install.sh | bash
```

It installs the latest release into `~/.local` with the build system you choose among those BeFoR64 ships
(`--build fobis|fpm|cmake`: a menu asks when you do not say), the compiler you name (`--fc`, `--gnu`, `--intel`,
`--nvidia`), one install per compiler (`lib/befor64/<compiler>-<version>/`, `include/befor64/<compiler>-<version>/`),
and makes it usable through pkg-config (`pkg-config --cflags --libs befor64`, with
`PKG_CONFIG_PATH=$HOME/.local/lib/pkgconfig`). Pass options after `bash -s --`, e.g.
`... | bash -s -- --build cmake --intel --prefix /opt/befor64`; `--help` lists them all, `--uninstall` removes the
install. The installer is FoBiS's ([One-line installer](https://szaghi.github.io/FoBiS/cookbook/installer)).

## Option 1 — fpm (recommended)

With [Fortran Package Manager](https://fpm.fortran-lang.org) no manual setup is needed:

```bash
git clone https://github.com/szaghi/BeFoR64
cd BeFoR64
fpm build
fpm test
```

To use BeFoR64 as a dependency in your own fpm project, add to your `fpm.toml`:

```toml
[dependencies]
BeFoR64.git = "https://github.com/szaghi/BeFoR64"
```

## Option 2 — FoBiS.py

[FoBiS.py](https://github.com/szaghi/FoBiS) reads the `fobos` file at the repository
root and handles all inter-module dependencies automatically.

```bash
pip install FoBiS.py

git clone https://github.com/szaghi/BeFoR64
cd BeFoR64
FoBiS.py fetch
```

### Building the library

```bash
# Static library (release)
FoBiS.py build -mode static-gnu

# Shared library (release)
FoBiS.py build -mode shared-gnu

# Debug variants
FoBiS.py build -mode static-gnu-debug
FoBiS.py build -mode shared-gnu-debug
```

Output is written to `./static/` or `./shared/`; `.mod` files go to `./mod/`.

Replace `gnu` with `intel` for the Intel compiler (`static-intel`, etc.).

### Building and running the doctests

```bash
FoBiS.py build -mode tests-gnu
bash scripts/run_tests.sh
```

### Listing all available modes

```bash
FoBiS.py build -lmodes
```

### Coverage analysis

```bash
FoBiS.py rule -ex makecoverage
```

### Standalone install

`fobis install` clones, builds and installs in one command:

```bash
fobis install szaghi/BeFoR64 --mode static-gnu
fobis install szaghi/BeFoR64 --mode static-gnu --prefix /path/to/prefix
```

### As a dependency of your project

Declare BeFoR64 and its own dependency PENF in the `fobos` of your project (`fobis fetch` is not transitive), then
fetch and build:

```ini
[dependencies]
deps_dir = src/third_party
PENF     = https://github.com/szaghi/PENF :: branch=master
BeFoR64  = https://github.com/szaghi/BeFoR64 :: branch=master
```

```bash
fobis fetch            # fetch and build
fobis fetch --update   # re-fetch and rebuild
```

### Generating API documentation

Requires [Ford](https://github.com/cmacmackin/ford):

```bash
pip install ford
FoBiS.py rule -ex makedoc
```

## Option 3 — CMake

The `CMakeLists.txt` at the repository root builds the library and its tests, with PENF from `src/third_party/PENF`
(run `fobis fetch` first, or use a release tarball, which carries it):

```bash
cmake -B build && cmake --build build
```

It exports the target `BeFoR64::BeFoR64` in a package config file, in the build and in the install directories:

```cmake
find_package(BeFoR64)
target_link_libraries(<target> BeFoR64::BeFoR64)
```
