# ghc-tags

[![Build Status](https://github.com/coot/ghc-tags/workflows/Haskell-CI/badge.svg?branch=master)](https://github.com/coot/ghc-tags/actions?query=branch%3Amaster)
[![Hackage](https://img.shields.io/hackage/v/ghc-tags.svg)](https://hackage.haskell.org/package/ghc-tags)

A fork of [`ghc-tags`][ghc-tags-original] which is using
[`ghc-tags-core`][ghc-tags-core] to generate tags.

A command line tool that generates etags
([Emacs](https://www.gnu.org/software/emacs)) and ctags
([Vim](https://www.vim.org), [VSCode](https://code.visualstudio.com) with
[ctagsx](https://marketplace.visualstudio.com/items?itemName=jtanx.ctagsx) etc.)
for efficient code navigation (jump to definition).

Main features:
* Leverages GHC API to obtain accurate information.
* Uses multiple CPU cores when processing source files.
* Supports fast incremental updates.

Supported file extensions:
* `.hs`
* `.hs-boot`
* `.lhs`
* `.x` (requires `alex`)
* `.hsc` (requires `hsc2hs`)

## Usage

For simple projects, i.e. the ones that don't use C pre-processor in non-trivial
ways nor include any C sources it should be enough to execute `ghc-tags -e` (for
etags) or `ghc-tags -c` (for ctags) in the root directory of the project.

Pass `--pattern-matches` to also tag the places where constructors and pattern
synonyms are matched by patterns (kind `P` in ctags).

Pass `--no-locals` (or `-L`) to exclude bindings nested inside declarations, e.g.
in `where` clauses. Pattern matches inside them are still tagged if
`--pattern-matches` is used.

By default a definition with a type signature gets a single tag, and so does a
type with a constructor of the same name next to it. Pass `--no-filter` (or
`-F`) to retain all of them.

Only files modified since the last run are scanned, so remove the existing tags
file after turning any of these options on or off.

For more complicated projects you need to create the configuration file
(`ghc-tags.yaml` by default). It can contain the following keys:

* `source_paths` - a list of paths for `ghc-tags` to process. Directories are
  traversed recursively.
* `exclude_paths` - a list of paths for `ghc-tags` to exclude from processing.
* `language` - the flavour of Haskell, either `Haskell98` or `Haskell2010`.
* `extensions` - a list of GHC language extensions to enable when parsing. Note
  that GHC needs much less extensions for parsing alone, so you should almost
  never need to override this.
* `cpp_includes` - include paths for the C pre-processor.
* `cpp_options` - other options for the C pre-processor, e.g. defines (usually
  undefined `MIN_VERSION_x` macros will go here).

If any of these keys is not specified, an appropriate default value will be
picked instead. You can inspect the defaults by executing `ghc-tags --default`.

**Note:** it is possible to specify multiple project configurations in the
configuration file by separating them with `---`. For example, here is a
configuration for GHC on Linux (compiler, utils and base):

```yaml
source_paths:
  - compiler

cpp_includes:
  - _build/stage1/compiler/build
  - compiler
  - includes/dist-derivedconstants/header

---

source_paths:
  - libraries/base

exclude_paths:
  - libraries/base/GHC/Conc/POSIX/Const.hsc
  - libraries/base/GHC/Event/Windows.hsc
  - libraries/base/GHC/Event/Windows/ConsoleEvent.hsc
  - libraries/base/GHC/Event/Windows/FFI.hsc
  - libraries/base/GHC/IO/Windows/Handle.hsc
  - libraries/base/System/CPUTime/Windows.hsc
  - libraries/base/tests

cpp_includes:
  - _build/stage1/libraries/base/build/include
  - includes
  - libraries/base/include

---

source_paths:
  - libraries/ghc-bignum

exclude_paths:
  - libraries/ghc-bignum/src/GHC/Num/Backend/Selected.hs

cpp_includes:
  - libraries/ghc-bignum/include

---

source_paths:
  - libraries/ghc-boot
  - libraries/ghc-boot-th
  - libraries/ghc-compact
  - libraries/ghc-heap
  - libraries/ghc-prim

exclude_paths:
  - libraries/ghc-compact/tests
  - libraries/ghc-heap/tests
  - libraries/ghc-prim/tests
```

another example:
```yaml
---
source_path:
  - src
cpp_options:
  # pretend to be 9.14, thus return 1 for all versions earlier or euqal to it.
  - "-DMIN_VERSION_GHC(x,y)=((x) < 9 || ((x) == 9 && (y) <= 14))"
--
source_path:
  - src
  # pretend to be the latest compiler; note that `ghc-tags` might fail to parse
  # if it's compiled against older compiler than the code it sees.
  - "-DMIN_VERSION_GHC(x,y)=1"
```

## Acknowledgments
Thanks to Andrzej Rybczak for his work on
[`ghc-tags`][ghc-tags-original] on which this version is based.

[ghc-tags-original]: https://hackage.haskell.org/package/ghc-tags
[ghc-tags-core]: https://hackage.haskell.org/package/ghc-tags-core
