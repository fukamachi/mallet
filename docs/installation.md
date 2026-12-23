# Installation

## From a release (recommended)

Pre-built binaries are published on the [GitHub Releases](https://github.com/fukamachi/mallet/releases) page for `linux-x86_64`, `linux-aarch64`, and `darwin-aarch64`. On an Intel Mac, build [from source](#from-source).

The [install command](../README.md#installation) by default installs into `~/.local/bin/mallet`. Override with environment variables:

```bash
# Pin a version
curl -fsSL https://raw.githubusercontent.com/fukamachi/mallet/main/scripts/install.sh | MALLET_VERSION=0.9.3 sh

# Install system-wide
curl -fsSL https://raw.githubusercontent.com/fukamachi/mallet/main/scripts/install.sh | sudo MALLET_INSTALL_DIR=/usr/local/bin sh
```

Or fetch the tarball manually from the Releases page and unpack it; each archive contains `bin/mallet`, the license, and a `VERSION` manifest.

## From source

```bash
git clone https://github.com/fukamachi/mallet.git
cd mallet
make
```

This creates a standalone executable `./mallet`. You can run it directly or move it anywhere you want:

```bash
# Run directly from the build directory
./mallet src

# Or move to a directory in your PATH
mv mallet ~/.local/bin/mallet  # or /usr/local/bin/mallet, ~/bin/mallet, etc.
```

## Project layout

The reader, lint engine, built-in rules, and application integration live under
`core/`. The command-line argument parser is `src/main.lisp`. Run `make test`
for core specs in `spec/` and application and CLI tests in `tests/`.
