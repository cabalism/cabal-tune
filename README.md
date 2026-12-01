# cabal-tune

Find the settings that build a project fastest on this machine: how many
jobs, how GHC compiles in parallel, the size of its allocation area, and
which linker.

Four things decide most of how long a build takes, beyond the code itself:

- Whether GHC compiles modules in parallel. cabal's `-jN` builds packages
  side by side, but each GHC still compiles one module at a time unless it is
  told otherwise, by cabal's semaphore or with threads of its own.
- The size of GHC's allocation area, the `-A` runtime setting, 4 MB unless
  you change it. GHC collects garbage while it compiles, more often when
  compiling in parallel, and a larger area means fewer collections at the
  cost of memory.
- The number of jobs for cabal and of threads for GHC, which needn't be the
  same.
- The linker. After an edit to one module, linking can take longer than
  compiling.

The usual advice is to try `-j` and `+RTS -A64m -RTS` and "experiment on your
own workloads". `cabal-tune` does the experiment, for a clean build, a
rebuild after an edit, `cabal haddock` and starting `cabal repl`, and keeps
within the memory you allow it.

This is a prototype. It runs on Unix only, because it wraps the compiler in a
shell script, and measures memory on Linux only.

## Install

```
$ git clone https://github.com/cabalism/cabal-tune
$ cd cabal-tune
$ cabal install
```

Installed on the `PATH`, it is also a cabal external command, `cabal tune`.

## Use

Run it in a project, with the targets and options you build with:

```
$ cabal-tune -O0 -j8 all
```

builds the project from clean once and reports how much of the time GHC spent
collecting garbage, how much memory the build held, and whether GHC compiled
in parallel.

```
$ cabal-tune --search -O0 -j8 all
```

then repeats the build with other settings, about a dozen builds in all, and
says which to use and what they cost in memory. For pandoc on a machine of 24
cores it ended:

```
Use -j16, GHC -j8, -A64m, mold:
  30.5 s against 77.9 s as configured, 61% faster.
  The largest process grows from 915 MB to 1.5 GB.
  The most memory held at once goes from 1.4 GB to 2.2 GB.

To use it for this project on this machine, add to cabal.project.local:
  if impl(ghc == 9.12.4)
    jobs: 16
    program-options
      ghc-options: -j8 -optl-fuse-ld=mold +RTS -A64m -RTS
```

It can do the same for a build from an empty store, as in CI, a rebuild
after an edit, haddock, and the repl starting:

```
$ cabal-tune --empty-store --search -O0 -j8 all
$ cabal-tune --rebuild --search -O0 -j8 all
$ cabal-tune --haddock --search -O0 all
$ cabal-tune --repl --search -O0 your-package
```

`cabal-tune --help` lists the options. The tool builds in a directory of its
own, `dist-newstyle/tune`, and never writes to your project files or your
sources.

## Documentation

The rest is in [docs](docs), a [Quarto](https://quarto.org) site that isn't
hosted yet. `quarto preview docs` shows it, and the pages read as they are.

| | |
|---|---|
| [Getting started](docs/install.qmd) | What is needed, and a first run. |
| [Searching the build](docs/search.qmd) | The options, and how to read what a search says. |
| [Using the settings](docs/settings.qmd) | Where they go, and what can lose them. |
| [A build from an empty store](docs/empty-store.qmd) | For CI, with a warning. |
| [A rebuild after an edit](docs/rebuild.qmd), [haddock](docs/haddock.qmd), [the repl](docs/repl.qmd) | The other things it times. |
| [How it searches](docs/how.qmd) | The steps, and what counts as a real difference. |
| [What it found](docs/found.qmd) | Eight projects on one machine. |
| [Jobs, the semaphore and threads](docs/jobs.qmd), [the allocation area](docs/area.qmd) | The measurements behind its choices. |
| [Limits](docs/limits.qmd) | What it doesn't do, and what it hasn't been tried on. |
| [Developing](docs/developing.qmd) | The tests, and building these pages. |
