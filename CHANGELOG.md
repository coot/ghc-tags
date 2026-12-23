# Unreleased
* Add the `--qualified` option, which also generates names qualified by the
  defining module.
* Add the `--exported-only` option, which excludes declarations which are not
  exported.
* Add the `--no-filter` option, which retains both signatures and definitions,
  and type constructors with the same name as a data constructor.
* Add the `--no-locals` option, which excludes bindings nested inside
  declarations.
* Add the `--pattern-matches` option, which also tags constructors and pattern
  synonyms matched by patterns.
* Describe the kinds and fields which are actually written in the header of ctags
  files.
* Update to `ghc-tags-core-1.1.0.0`, using `RemoveTerms` to suppress term and
  function tags that have a type signature in the same binding group. Rewrite
  rules are now tagged (kind `R` in ctags).

# ghc-tags-1.6 (2022-??-??)
* Handle definitions of class methods properly.
* Enable `MagicHash`by default.
* Allow parsing files more than once with different configurations.

# ghc-tags-1.5 (2022-05-15)
* Handle errors more gracefully.
* Enable `CApiFFI` by default.

# ghc-tags-1.4 (2022-02-28)
* Add support for GHC 9.2.
* Require aeson >= 2.0.
* Enable `BlockArguments`, `ExplicitNamespaces`, `GADTSyntax`,
  `NumericUnderscores`, `PatternSynonyms` and `UnicodeSyntax` by default.

# ghc-tags-1.3 (2021-05-23)
* Properly escape ex mode search commands.
* Fix parsing of generated ctags file.
* Remove non-ascii kind symbols (ctags).
* Make generation of Ex mode search commands optional (ctags).
* Don't check stored mtimes if there are no tags.

# ghc-tags-1.2 (2021-05-22)
* Fix sorting of ctags.
* Express addresses of ctags as ex commands.
* Improve performance of parsing a ctags file.

# ghc-tags-1.1 (2021-05-18)
* Fix compatibility with GHC 8.10.
* Drop support for GHC 8.8.
* Make output flag `ctags` compatible.
* Increase allocation area to 4MB for better performance.

# ghc-tags-1.0 (2021-05-17)
* Initial release.
