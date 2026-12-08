# Guile GI

[![Ubuntu 24.04 / Guile 3.0](https://github.com/spk121/guile-gi/actions/workflows/ubuntu-24.04-guile-3.0.yml/badge.svg)](https://github.com/spk121/guile-gi/actions/workflows/ubuntu-24.04-guile-3.0.yml)
[![Ubuntu 26.04 / Guile 3.0](https://github.com/spk121/guile-gi/actions/workflows/ubuntu-26.04-guile-3.0.yml/badge.svg)](https://github.com/spk121/guile-gi/actions/workflows/ubuntu-26.04-guile-3.0.yml)

This is a library for [GNU Guile](https://gnu.org/software/guile) to
create language bindings via [GObject Introspection](https://gi.readthedocs.io).

**⚠️ Important: This is not the canonical Guile binding for GNOME or GTK.
This is a personal project that you probably shouldn't use. The canonical
binding for GNU Guile is [GNU G-Golf](https://www.gnu.org/software/g-golf).
For serious work, use that one, which is actually maintained.**

GNU Guile is an implementation of Scheme, which is a Lisp-like language.
This library allows Guile to use GObject-based libraries -- such as GTK 4,
GLib, and WebKitGTK -- by generating a Scheme API from the GObject Introspection
information provided by those libraries.

This is beta code.  It is only partially documented.  The API is
stabilizing, but may still be subject to change.

Guile GI has two primary components.

* The `gi` scheme modules: guile modules that provide functionality to
  dynamically generate Scheme API from GObject typelib files

* `libguile-gi.so` or `libguile-gi.dll`: a compiled module that
  contains glue code to interface with GObject

To create bindings, use the `use-typelibs` syntax found in the `(gi)`
library.

## Requirements

To build `guile-gi`, one needs a fairly standard build environment,
plus the development files for GObject Introspection and Guile.
On Debian-based systems, this translates to

    build-essential libgirepository1.0-dev guile-3.0-dev

Guile-GI needs Guile 3.0.

When building from a git clone rather than a release tarball, the
GNU autotools and Texinfo are required as well, in order to run
`./bootstrap` and to build documentation.  Guile's `guile.m4` also
needs `lib-link.m4`, which is provided by gettext.  On Debian-based
systems, this translates to

    autoconf automake libtool gettext texinfo

Users of GNU Guix can set up development environments through the provided `guix.scm`.

## Building with Docker

The Dockerfile provides a development environment based on Ubuntu 24.04.
From the repository root, build the image and run the build and tests:

    docker build --pull -t guile-gi:dev .
    docker run --rm guile-gi:dev sh -c './bootstrap && ./configure --enable-hardening && make && make check'

The image contains a snapshot of the source; rebuild it after making changes.
Build output remains in the container and is removed with it. Git history is
excluded from the image, so use a full checkout for `make distcheck` and release
tarballs.

## Running from source

To run one of the examples or your own code with Guile-GI built directly from source,
use `tools/uninstalled-env`.  For example

    $ tools/uninstalled-env tools/run-guile examples/template/main.scm

The examples are installed with the documentation, in
`$(datadir)/doc/guile-gi`.  `examples/template` is a GTK 4
application whose window is defined by a GtkBuilder template, and
`examples/tree-model.scm` implements a GtkTreeModel in Scheme.  The
examples use GTK 4, and `examples/browser.scm` uses WebKitGTK 6.0.

## Testing

In order to test Guile-GI itself, only the requirements above are necessary.
Some tests further rely on the GObject Introspection files of certain libraries.
To run the full suite, you need
- GLib, GObject, Gio
- Marshall, Everything (should come with gobject-instrospection)
- Gtk 4, for the GTK tests, most of which also need a display
  (`xvfb-run` will do)
- Grl (grilo), optionally

Users of GNU Guix will have to pass the `--with-gir-hacks` option to `./configure`;
it will cause Guile-GI to build typelibs for the versions of its dependencies, that are
actually found in the build environment.

## Documentation

Further documentation is located at
[spk121.github.io/guile-gi](https://spk121.github.io/guile-gi/).
