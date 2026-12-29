# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## Unreleased
### Fixed

 * Fix DFA minimization merging inequivalent states in rare cases

### Changed

 * Faster DFA minimization
 * Faster DFA construction
 * Faster regex processing
 * If there are multiple ambiguous subwords in a grammar, the first one in the grammar order is reported
 * DFA states are numbered in the order of discovery, so generated scripts may differ textually

## 0.11.0
### Changed

 * fish: Shorter output scripts

## 0.10.1
### Fixed

 * Fix fish bug where there were too many subword completions

### Changed

 * Sped up fish completion scripts by reducing number of shell-outs

## 0.10.0
### Fixed

 * Fixed sub-DFAs interning resulting in smaller output scripts across all shells

### Added

 * Smaller output size by collapsing equivalent subwords across all shells
 * Generated script signature now contains complgen's version number

## 0.9.1
### Fixed

 * It's now possible to to use dots in literals by backslash-escaping them

## 0.9.0
### Changed

 * `<nonterminal> ::= ...;` is now deprecated and `<nonterminal> = ...;` is preferred

### Added

 * Various output script size optimizations

### Removed

 * Breaking: The scrape subcommand

## 0.8.3
### Fixed

 * `entered unreachable code` bug (#71)

## 0.8.2
### Fixed

 * Bug in zsh output where lookup tables weren't properly reset

## 0.8.1
### Fixed

 * Bugs in fish and pwsh related to handling overlapping completions

## 0.8.0
### Changed

 - External command definitions (`{{{ ... }}}`) were simplified.  They now work on both supra- and sub-word
   context out of the box.  Implementing conditional behavior based on `$1` and `$2` special parameters is no
   longer needed

 - External commands (`{{{ ... }}}`) in a matching context now work by re-executing the command and checking
   if the user input on the command line matches *any* of the lines produced by the external command

### Removed

 - Breaking: Nontail commands proved to be a design dead-end and thus were removed

### Fixed

 - Breaking: Conflicting description check should now detect all cases thanks to moving it from working on
   regexes, into working on DFAs.  This change comes at the expense of worse error messages but more
   comprehensive error detection

 - Breaking: Ambiguity detection is now also performed at the DFA phase instead of the regex phase

## 0.7.4
### Fixed

 - PowerShell `--pretty=fulle` bug
 - Substantially improved compilation performance by eliminating redundant work
 - A bug where some specialization regexes weren't being taken into account

## 0.7.3
### Fixed

 - Fixed bug in completing `<PATH>...`
 - Bash completion latency optimizations
 - Fixed bug in completing duplicated literals under fish
 - Fixed a bug with completing literals where one is a prefix of another

## 0.7.2
### Fixed

 - Performance regression in DFA validation
 - Substantial reductions in bash completion latency

### Changed

 - Removed external command calls from bash completion scripts for lower completion latency
 - Only populate subword regexes array with ones that are actually used (smaller scripts)

## 0.7.1
### Fixed

 - Fixed a bug in fish completion #70
 - bash `<PATH>`s completion wasn't handling mixing paths and options properly

## 0.7.0
### Added

 - PowerShell support

## 0.6.1
### Removed

 - Unnecesary clashing subwords leaders detection

## 0.6.0
### Fixed

 - Fixed multiple completion bugs in common cases such as `--option=<PATH>` or `--option=<DIRECTORY>`

### Changed

 - Breaking: ZSH specialized commands should now use `compadd` instead of writing on stdout (problematic interaction with fallbacks has been resolved)

### Added

 - Precise source location in warnings/errors
 - Specialization command now also support regexes
 - Added `--regex` option for writing generated regular expression into a `.dot` file for debugging
 - More precise ambiguity detector: Detect clashing subword leaders
 - Relax grammar: Final semicolon (`;`) isn't required anymore

### Removed

 - Breaking: Removed `--railroad` option for diagrams generation due to limited utility
 - Breaking: Removed `<PID>`, `<USER>`, `<GROUP>`, `<HOST>`, `<INTERFACE>`, `<PACKAGE>` predefined nonterminals as they can be defined in the `.usage` file

## 0.5.0
### Changed

 - Ambiguity detection now works on an earlier compilation phase for better error messages

## 0.4.0
### Changed

 - Breaking: Simplified CLI interface (there's no subcommands anymore; aot is now implicit)

### Removed

 - Breaking: JIT mode has been removed (its functioning changed over time, rendering it largely redundant)

### Added

 - Nontail-position commands
 - Descriptions under fish and zsh are now deduplicated

### Fixed

 - Breaking: Tail commands detection is more precise now, resulting in more rejected grammars (that would have previously been silently ambiguous)
 - Breaking: Two adjacent literals used in subword context are now rejected as an error as this may lead to surprising behavior (https://github.com/adaszko/complgen/issues/63)
 - Bash: Bug in `prefix{{{ shell command }}}` case

## 0.3.0
### Added

 - Fish,AOT: Implemented fallbacks
 - Fish,JIT: Implemented fallbacks

### Fixed

 - Fish,JIT: Descriptions were wrongly being made part of the completion
 - Bash: Respect `completion-ignore-case` readline setting

## 0.2.0
### Changed

 - **Breaking**: `{{{ ... }}}` commands and many predefined nonterminals (e.g. `<PATH>`, etc) are now allowed
   in fewer places to keep grammars unambiguous.  It statically safeguards against some bugs in completion
   scripts.
 - **Breaking**: Releases aren't published via Homebrew anymore -- use `cargo install`.
 - **Breaking**: JIT completion now emits shell scripts (as opposed to plain strings) in all shells.  Integration scripts need to be adjusted accordingly.  Details in README.md.

### Fixed

 - Autoloading of ZSH completion scripts works now (#38)

### Added

 - Fallback completions.  It's not implemented across the board yet.  See README for details.

## 0.1.8
### Changed

 - **Breaking**: `complgen complete` has been renamed to `complgen jit` to better reflect it's for just-in-time completion
 - **Breaking**: `complgen compile` has been renamed to `complgen aot` to better reflect it's for ahead-of-time completion script generation

### Fixed

 - Bash,AOT: Completion trailing spaces are now added precisely (#35)
 - Bash,JIT: Completion trailing spaces are now added precisely (#35)
 - Zsh,JIT: Completion trailing spaces are now added precisely (#35)
 - Bash,AOT: Further improve $COMP_WORDBREAKS characters handling
 - Bash,JIT: Further improve $COMP_WORDBREAKS characters handling

## 0.1.7
### Fixed

 - Bash,JIT: Shell integration should now handle $COMP_WORDBREAKS characters correctly
 - Bash,JIT: Fixed Bash shell integration

## 0.1.6
### Fixed

- ZSH,JIT: Completing in the middle of a word (with `complete_in_word` option set) works now
- ZSH,JIT: Completing paths tcsh style (f/b/b<TAB> -> foo/bar/baz) works now

### Changed

 - Breaking: `complgen complete` CLI interface has changed. Shell integration configuration needs to be updated.  See README.

## 0.1.5

### Fixed

- JIT completion bug: Grammar `cmd +{{{ echo foo }}}<TAB>` was being completed ad infinitum.

## 0.1.4

### Added

- In zsh, for the grammar `--color=(always|never)` and input `--color=<TAB>`, you will now see `always` and
  `never`, not `--color=always` and `--color=never`.   This generalized to all subword completions of course.
- Descriptions can now contain escaped characters, e.g. a quote character or a backslash.
- More readable parsing errors using the chic Rust crate
- Scraper is now based on a bunch of regexes instead of a complicated parser.  This simplifies the code a lot.

### Changed

- If multiple literals have the same decription, they're now grouped into a single line (this can be
  controlled with `zstyle ':completion:*' list-grouped true/false`)

### Removed

- Single brackets external commands as they're superfluous (replaced with triple brackets ones)

## 0.1.3
### Fixed

- More compact zsh completions in JIT mode
- Zsh,JIT: Only consider completions with descriptions when aligning completions for better appearance
- Remove leftover parenthesis in ZSH subword descriptions

## 0.1.2
### Fixed

- A bug in Bash output where order of arguments to `mapfile` was wrong

## 0.1.1
### Added

- Binary releases on GitHub

### Fixed

- Bug in parser where descriptions were being distributed too generously.

## 0.1.0
### Added

- Add a Homebrew tap formula for automatic updates on new versions.

- "Distributive" descriptions: you can now use a shorthand descriptions:
  `mygrep (--color=<WHEN> | --color <WHEN>) "use markers to highlight the matching strings"`
  and the "use marker..." description is going to apply to both `--color=` and `--color ...` so you don't need to repeat it.

- Improve performance when running on `darcs.usage` example by 4x :O
- Only the completed part appears in ZSH description now instead of the entire shell word (less noise, more like native ZSH)
- Zsh descriptions now look like the ones produced by _arguments for consistency
- Only emit subword processing shell script code if it's actually used in the grammar to conserve space
- Write ZSH completion each on separate lines if any contains a description to better mimic what _arguments does
- New CLI subcommand: `complgen check` that checks the passed grammar and doesn't write annything to disk.

### Fixed

- In Bash integration script, `grep --color=<TAB>` didn't complete anything.

- Bug in JIT mode: Completing subdirectory files wasn't working due to the entered prefix not being passed
  properly.

- Output proper completion prefix in subword completion in shell integration (JIT mode).  Even though
  completions were produced by complgen, shells were filtering them out due to lack of a proper prefix.
