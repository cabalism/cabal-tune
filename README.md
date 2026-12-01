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

The faster settings use more memory, sometimes several times more. To keep
the search to what you can spare, say how much, such as `--max-memory 8g`,
and it leaves out any settings under which the build used more:

```
$ cabal-tune --search --max-memory 8g -O0 -j8 all
```

It can do the same for four other things you wait for: a build from an empty
store, as in CI, a rebuild after an edit, haddock, and the repl starting.

```
$ cabal-tune --empty-store --search -O0 -j8 all
$ cabal-tune --rebuild --search -O0 -j8 all
$ cabal-tune --haddock --search -O0 all
$ cabal-tune --repl --search -O0 your-package
```

Everything from the first argument that isn't one of `cabal-tune`'s own
options is passed to `cabal build`. `--search` compares with the build as you
gave it, and for its own builds takes out your `-j`, `--semaphore` and any
`-j` in `--ghc-options` and puts in its own.

The tool builds in a directory of its own, `dist-newstyle/tune`, and never
writes to your project files or your sources.

## Options

- `--search`: try other numbers of jobs and of threads for GHC, GHC compiling
  in parallel by cabal's semaphore or with threads of its own, larger
  allocation areas, and another linker if one is installed.
- `--search-fit`: the same, but for the jobs and the threads fit a surface to
  seven builds spread over both and build where it expects the fastest, in
  place of starting from eight of each. A few builds more.
- `--empty-store`: time the build from an empty store, with all that the
  project depends on, as a build in CI is. Each build then takes much
  longer. The settings tried reach those packages too, and the ones
  recommended go under `package *`. See below.
- `--rebuild`: time `cabal build` after an edit to one module of a project
  that is built, and say where the time goes. With a search, try threads, an
  area and other linkers. See below.
- `--edit MODULE`: with `--rebuild`, the module edited. The default is the
  one with the most object code in the component with the most modules.
- `--haddock`: time `cabal haddock` in place of `cabal build`, and with a
  search try threads and areas for haddock. See below.
- `--repl`: time `cabal repl` starting, and with a search try threads and
  areas for GHCi. See below.
- `--search-area`: try larger allocation areas only, leaving the jobs and the
  rest as the arguments have them.
- `--max-memory SIZE`: leave out settings under which the build held more
  than this at once, such as `8g` or `6000m`. If nothing fits, the search
  goes on to smaller areas and fewer jobs until something does.
- `--runs N`: builds per setting. The default is 1, or 2 for the first of
  `--search-area` and throughout with `--rebuild`, `--haddock` and `--repl`,
  which take seconds, and 3 where the build itself takes under ten seconds.
- `--sizes A,B,...`: with `--search-area`, the areas to try, in megabytes,
  smallest first. All of them are tried. Without this option the areas are
  16, 32, 64, 128 and 256, stopping once two in a row are no faster than an
  area that was.
- `--with-ghc GHC`: the compiler, if the tool can't find the one the project
  builds with. cabal's own `-w` and `--with-compiler` among its arguments do
  the same.
- `--work-dir DIR`: where to build. The default is `dist-newstyle/tune` in the
  project.
- `--write` or `--write-to FILE`: with a search, write the settings to a file
  in the project's directory, `cabal.tune.config` unless named, and say how to
  import it. Without this option the settings are printed, as those of a
  search of a rebuild or of the repl always are.

## Using the settings

The setting it recommends goes in `cabal.project.local`, or under
`program-default-options` in cabal's configuration file to apply to every
project. Neither changes the identity of packages in cabal's store. Don't use
the `GHCRTS` environment variable: it applies to every Haskell program you
run.

The tool doesn't write to the project's own files. It prints the settings to
add to `cabal.project.local`, or with `--write` writes a file of its own, to
be imported with a line there:

```
import: cabal.tune.config
```

Either way, `cabal configure` writes `cabal.project.local` afresh. It keeps
the old one as `cabal.project.local~`, but the settings or the import are
gone from the new one until you put them back. Its `--enable-append` doesn't
help: it refuses a file that has an import or a condition in it.

The settings are under a condition on the compiler they were found with, in
the file and as printed, because what suits one compiler can be far from what
suits another:

```
-- cabal-tune: build ghc-9.12.4
if impl(ghc == 9.12.4)
  jobs: 8
  program-options
    ghc-options: -j8 +RTS -A32m -RTS
```

The file keeps a part for each compiler searched with, so a search with
another adds to it, and a build with a compiler that hasn't been searched
gets no settings from it. cabal has conditions in project files from 3.8;
with an older cabal the settings are printed without one.

The settings are for one machine, so keep the file out of version control and
the import out of `cabal.project`, where a missing file is an error for
everyone else. Imports need cabal 3.8 or later.

A changed setting has no effect in a build directory that cabal has already
configured. cabal leaves `-j` and runtime options out of what it compares
when deciding whether to configure a package again, which is why they don't
change package identities, and it goes on using the values from last time.
Run `cabal clean` after adding, changing or removing them.

## A build from an empty store

Without `--empty-store` the tool builds what the project depends on once,
untimed, into cabal's store, and then times the project's own packages. That
is the build you wait for at your desk. A build in CI often starts with
nothing, and most of its time goes on the dependencies.

With `--empty-store` every timed build starts from an empty store of the
tool's own, in its build directory, so cabal's store is left alone. For
pandoc on a machine of 24 cores it took 280 s as configured and 172 s with:

```
if impl(ghc == 9.12.4)
  jobs: 24
  package *
    ghc-options: -j24 +RTS -A32m -RTS
```

That held 17.7 GB at once, where the build as configured held 3.5 GB, and
the tool also offered settings that took 180 s and held 7 GB. Memory is what
runs out first in such a build, so give `--max-memory`.

The answer is for the machine the search ran on. To tune a build in CI, run
the search there, or on a machine held to as many cores and as much memory
as the runner has.

`package *` reaches every package, where `program-options` reaches only the
project's own. Neither `-j` nor the area changes the identity of packages in
cabal's store, so adding them doesn't have the store built again. A linker,
if one is recommended, stays under `program-options`.

**Don't mix these with the settings from a search without `--empty-store`.**
Those go under `program-options` and these under `package *`, which reaches
the project's own packages as well as what it depends on. With both in one
project file the project's packages get two lots of options for GHC, and
the later wins. These are for a build in CI, or for the odd time a store
starts empty, such as with a new compiler. Keep them in the project file
that build uses, or on its command line, and out of `cabal.project.local`.

The two kinds of build can want different settings. For pandoc, four jobs
with sixteen threads each was among the fastest for its own packages and
among the slowest from an empty store. `--write` is for a search without
`--empty-store`; with it the settings are printed.

## When a parallel build isn't one

It looks at what cabal hands each GHC and at the warnings of both, and says
so when a build that asks for parallel compilation doesn't get it:

- With `-jN` alone, GHC compiles one module at a time.
- With `--semaphore` and `-jN` in `ghc-options`, the semaphore is ignored.
- With a cabal and a GHC that speak different versions of the semaphore
  protocol, the semaphore is refused and GHC compiles one module at a time.
  cabal 3.12 to 3.16 and GHC 9.8 to 9.14.1 speak the first version; cabal
  3.18 and later, and GHCs with a `Semaphore version` line in `ghc --info`,
  speak the second.

## Rebuilds, haddock and the repl

`--rebuild` builds the project, then times `cabal build` after an edit to one
module and says where the time goes:

```
A rebuild after an edit to Text.Pandoc.Writers.Powerpoint.Output took 10.9 s:
  5.4 s for cabal and GHC to find what is up to date
  3.7 s linking
  1.8 s compiling the module
```

No source file is touched to do this: the tool removes the module's object
code from its own build directory. With `--search` it tries threads, a larger
area and other linkers. `--edit MODULE` names the module.

`--haddock` times `cabal haddock`. None of the build's settings reach
haddock, which takes its own through `haddock-options`, and with `--search`
the tool finds those.

`--repl` times `cabal repl` starting, both loading modules from source and
keeping object code with `-fobject-code`. A project file has no setting for
the repl alone, so the tool gives a command line for each way, and the lines
for a `.ghci` file.

## How it searches

1. A build that isn't timed, then the build as you gave it, for comparison.
2. GHC compiling in parallel with threads of its own, and by cabal's
   semaphore, with a 64 MB allocation area.
3. Smaller and larger areas for whichever won.
4. Other numbers of jobs for cabal and of threads for GHC.
5. Another linker, if mold, lld or gold is installed.
6. With `--max-memory`, smaller areas and fewer jobs if nothing so far fits.
7. The build as you gave it again, to see that the machine has kept its
   speed, and the closest settings again, to tell them apart.

It takes a difference for real only if it is more than builds with the same
settings vary by, and more than 2%. Of the settings it can't tell from the
fastest, it recommends the one that held the least memory, and it offers a
lighter choice where one costs little more time.

`--search-fit` goes about steps 2 and 4 another way, fitting a surface to
builds spread over jobs and threads. It takes a few builds more and doesn't
depend on the starting points of the steps, which were chosen on one machine.

## Measurements

[MEASUREMENTS.md](MEASUREMENTS.md) has what the tool found for the cabal
repository and pandoc, how it measures and searches in detail, the timings
behind its choices, and more on haddock, the repl and rebuilds.

## Tests

```
$ cabal test unit
$ cabal test smoke
```

`unit` covers the parts that need no build: the options, choosing among
results, the fitted surface, counting cores, the settings and their file,
reading GHC's statistics, and the scripts that stand in for the compiler and
haddock, which it runs with a program in their place that prints its
arguments. `smoke` runs the tool on
two small projects, one of a single package and one of three packages that
depend on each other, for the build by both kinds of search, a rebuild,
haddock and the repl. It needs cabal and GHC on the `PATH` and takes about
nine minutes.

## Limits

- Each setting tried costs a clean build of the project, and a search about
  a dozen.
- It tunes the jobs, GHC's threads, how GHC compiles in parallel, `-A` and
  the linker. Other runtime settings are left as given; of those tried by
  hand, the collector's thread count (`-qn`, `-qg`) only made builds slower.
- A search from an empty store costs about a dozen builds of everything the
  project depends on. For pandoc that was 52 minutes. It has been run on one
  project.
- The starting points of the search by steps, and the 2% and 5% it goes by,
  come from one machine of 24 cores. `--search-fit` leans on them less, but
  has been run on that machine alone.
- Memory is added up from `/proc`, so on Linux only. Elsewhere the search
  runs but `--max-memory` has nothing to go on. It is sampled five times a
  second and can miss a peak, so leave some room under the limit.
- A limit on processor time is read from the second version of control
  groups and, untried, from the first. It hasn't been run in a container.
- A rebuild is timed after an edit that leaves the module's interface as it
  was. What an edit to an interface costs depends on what imports it, and
  isn't measured.
- Another linker is given to GHC as `-optl-fuse-ld`, which reaches the
  executables. Tried with mold and gold; lld is untried.
- The answer is for one machine, one compiler and one set of build options.
- Tried with cabal 3.2 to 3.18 and GHC 8.10 to 10.0, on small packages and
  on cabal and pandoc. It needs a POSIX shell for the script that stands in
  for the compiler, so not Windows as it stands.
