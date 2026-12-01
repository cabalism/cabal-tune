# Measurements

What `cabal-tune` found on one machine, and the measurements its choices rest
on. The [README](README.md) says how to use the tool; none of this is needed
for that.

The machine has 24 cores and 61 GB. Most of the figures are for two projects:
the cabal repository with a prerelease of GHC 10.0, and pandoc with GHC
9.12.4. They are single builds unless a range or a mean is given, so take
differences of a second or less as nothing.

- [A search, in full](#a-search-in-full)
- [How it measures](#how-it-measures)
- [The search in detail](#the-search-in-detail)
- [Jobs, the semaphore and GHC's own threads](#jobs-the-semaphore-and-ghcs-own-threads)
- [Why GHC's own setting falls short](#why-ghcs-own-setting-falls-short)
- [From an empty store](#from-an-empty-store)
- [Haddock](#haddock)
- [The repl](#the-repl)
- [Rebuilds](#rebuilds)

## A search, in full

On pandoc, GHC 9.12.4, cabal 3.16.1.0, 24 cores and 61 GB:

```
$ cabal-tune --search -O0 -j8 all
Building once first, untimed.
as configured: 77.8 s
-j8, GHC -j8, -A64m: 34.2 s
-j8 --semaphore, -A64m: 37.7 s
-j24 --semaphore, -A64m: 37.3 s
-j8, GHC -j8, -A32m: 34.8 s
-j8, GHC -j8, -A128m: 33.9 s
-j24, GHC -j24, -A64m: 33.3 s
-j4, GHC -j16, -A64m: 33.6 s
-j16, GHC -j8, -A64m: 33.7 s
-j16, GHC -j8, -A64m, mold: 30.3 s
as configured: 78.0 s
The closest again, to tell them apart.
-j16, GHC -j8, -A64m, mold: 30.6 s

settings                       time (s)    GC (s)   GC share   largest process   most at once
as configured *                77.8-78.0   7.6      11%        915 MB            1.4 GB
-j8, GHC -j8, -A64m            34.2        2.0      8%         1.5 GB            2.2 GB
-j8 --semaphore, -A64m         37.7        3.2      11%        1.6 GB            2.0 GB
-j24 --semaphore, -A64m        37.3        3.0      10%        1.8 GB            2.2 GB
-j8, GHC -j8, -A32m *          34.8        2.7      10%        1.3 GB            1.7 GB
-j8, GHC -j8, -A128m           33.9        1.5      6%         2.0 GB            2.8 GB
-j24, GHC -j24, -A64m          33.3        1.5      6%         2.7 GB            3.3 GB
-j4, GHC -j16, -A64m           33.6        1.7      6%         2.2 GB            2.7 GB
-j16, GHC -j8, -A64m *         33.7        2.0      8%         1.6 GB            2.1 GB
-j16, GHC -j8, -A64m, mold *   30.3-30.6   2.0      9%         1.5 GB            2.2 GB

* no other settings were both faster and held less memory at once.

Use -j16, GHC -j8, -A64m, mold:
  30.5 s against 77.9 s as configured, 61% faster.
  The largest process grows from 915 MB to 1.5 GB.
  The most memory held at once goes from 1.4 GB to 2.2 GB.

To use it for this project on this machine, add to cabal.project.local:
  if impl(ghc == 9.12.4)
    jobs: 16
    program-options
      ghc-options: -j8 -optl-fuse-ld=mold +RTS -A64m -RTS

The condition keeps these to GHC 9.12.4, which they were found for.

This links executables with mold in place of GHC's usual linker.
```

- Compiling in parallel at all is most of the gain: 77.9 s to 34.2 s.
- Every split of jobs and threads with eight threads or more for GHC came
  within a second of the others, so the choice among them went on memory.
- The linker was worth more than any of those choices, about 3 s.
- The semaphore was 3 to 4 s behind GHC's own threads with eight jobs or
  with all 24.
- A second search of the same build can choose other jobs and threads for
  the same time. They are that close.

On the cabal repository, the library of `cabal-install` with GHC 10.0 and
cabal from master, the same search went from 71.9 s as configured to 29.0 s
with `-j8`, GHC `-j8` and `-A128m`, holding 2.8 GB, and offered `-A32m` as the
lighter choice, 30.2 s holding 1.4 GB. mold made no difference there, 28.8 s
against 28.9 s: the target is a library, with nothing to link. Both ways with
the semaphore took 34 s.

The area alone, with `--search-area`, for two ways of running that build of
the cabal repository, `-O0`:

| Area | Eight modules at once | One module at a time |
|---|---|---|
| as configured | 35.5 s | 70.4 s |
| 16 MB | 32.2 s | 71.4 s |
| 32 MB | 29.1 s | 71.2 s |
| 64 MB | 28.7 s | 70.3 s |
| 128 MB | 28.5 s | 68.6 s |
| 256 MB | 28.7 s | 68.1 s |

Each figure is the mean of two builds. With parallel compilation a larger area
is worth 19%, and nothing more is gained past 32 MB. With serial compilation,
cabal's default, it is worth 3% and only from 128 MB: garbage collection time
falls, but the rest of the compiler slows by nearly as much, and the smaller
areas are a little slower than none. The share of time spent collecting
garbage shows what could be gained, not what will be.

## How it measures

1. Plans the build to learn which version of the compiler the project uses,
   and finds it: where `cabal path` says it is, if this cabal has that
   command, or else on the `PATH`. Then writes a script that runs it with the
   settings under test and has each compiler process write its runtime
   statistics to a file of its own.
2. Builds in a build directory of its own, removed before every clean build,
   so the project's own build is left alone. Dependencies from outside the
   project are built first and not timed.
3. Times `cabal build`, adds up the statistics of every compiler process, and
   a few times a second adds up the memory of every process of the build, to
   find the most held at once.

## The search in detail

With `--search` it settles one thing at a time. Measured, the settings turned
out nearly independent of each other, so this finds in about a dozen builds
what trying every combination would take dozens to find.

1. A build that isn't timed, and then the build as given, for comparison.
   Without the first, the build as given was often a percent or two slower
   at the start of a search than at the end.
2. How GHC compiles in parallel: with threads of its own, then by the
   semaphore, both with eight jobs (or as many as the machine has cores, if
   fewer) and a 64 MB area. Then the semaphore again with as many jobs as
   the machine has cores. The semaphore shares its jobs among every GHC,
   where eight jobs of GHCs with eight threads each can run up to 64
   threads, so with the same `-j` the semaphore is held to fewer.
3. The area, for whichever won: 32 and 128 MB, and then 16 or 256 MB if that
   direction is still gaining.
4. The jobs: as many as the machine has cores, if the winner had fewer. On
   a machine of eight cores or fewer, half as many too, as the count can be
   of hyperthreads or of cores shared with other virtual machines. The
   cores are those the tool may run on, or fewer where a control group
   limits its processor time, as a container's limit does. Then jobs and
   threads that differ: half the jobs with twice the threads, and twice the
   jobs with the same threads.
5. Another linker, with the best so far: the first found on the `PATH` of
   mold, lld and gold. If that gains, the same linker with the settings that
   hold less memory, as the linker has nothing to do with memory.
6. If nothing so far keeps within `--max-memory`, smaller areas and then
   fewer jobs, until something does.
7. The build as given again. If it now takes a different time, something else
   was using the machine, and the tool says so.
8. The closest again: up to three of the settings within 5% of the fastest.
9. If the fastest looks faster than the build as given but not by more than
   the noise allows, both again, up to three times, until it is one or the
   other. How long a build must be for one timing to do depends on the
   machine, so this goes by the timings and not by the clock.

With `--search-fit` steps 2 and 4 give way to a fitted surface. It builds
seven times with the jobs and GHC's threads each at a quarter, a half or all
of the cores, fits the log of the time as a quadratic in the logs of the two,
and builds where that expects the fastest, fitting again after each, until
nothing more is expected to gain 2% or four such builds are made. It looks no
lower than half the least number it was fitted to, as the surface isn't to be
trusted far from its builds. The semaphore is tried once, with every core.
This took two and four builds more on pandoc. It owes nothing to the eight
that the steps start from, so it suits a machine unlike the one those were
chosen on. On pandoc the surface predicted builds it wasn't fitted to within
about 3%, for the project's own packages and from an empty store alike. A
machine of fewer than four cores has no seven different builds to fit to, and
is searched by steps.

The settings built twice say how much a build varies, as a standard deviation
in seconds. The two builds as given aren't counted with them unless nothing
else was built twice: they are the first and last of the search, and the first
is often slower for coming to cold caches. In seconds because, measured over
repeated builds, a 30 s build and a 74 s build of the same packages both
varied by about 0.2 s. It takes a difference for real only if it is more than
two standard deviations of that difference, and more than 2% of the slower
build's time. Of the settings the fastest doesn't beat by that much it
recommends the one that held the least memory. The table has a star against
each of the settings that no others were both faster than and held less memory
than, which are the trade-offs worth choosing among. If other settings took no
more than 5% longer and held a fifth less memory or better, it gives those as
well, with what they cost in time and save in memory.

## Jobs, the semaphore and GHC's own threads

How much a larger area gains depends on how GHC is asked to compile in
parallel, and there are three ways to run a build with `-jN`:

- `-jN` alone. cabal builds up to N packages at once, and each GHC compiles
  one module at a time.
- `-jN --semaphore`. cabal and every GHC share one pool of N jobs, so the
  whole build compiles at most N modules at once.
- `-jN` with `-jM` in `ghc-options`. Each GHC has M threads of its own,
  whatever cabal and the other GHCs are doing, so up to N times M at once.

So the same N is not the same amount of work at once. `-j8 --semaphore` is
held to 8 threads, where `-j8` with GHC's `-j8` can run 64. To compare the
two fairly, give the semaphore as many jobs as the machine has cores, which
is why the search tries it that way as well.

Don't give both `--semaphore` and `-j` in `ghc-options`. cabal passes GHC the
semaphore first and the `ghc-options` after, GHC takes the later of the two,
and the semaphore is ignored without a word. The build then runs as the third
kind: 38.3 s on the first build below, against 37.9 s without `--semaphore`
and 42.1 s with the semaphore alone.

Two builds, GHC 10.0, 24 cores. The first is the cabal repository as above, a
chain of a few large packages at `-O0`, the mean of two builds. The second is
133 packages from Hackage built into an empty store, one to three builds
each. In the `--semaphore` rows N is the whole pool; in the rows under them
it is cabal's jobs and each GHC's threads too.

| Few large packages | `-j8` | `-j24` | `-j8`, `-A64m` | `-j24`, `-A64m` |
|---|---|---|---|---|
| alone | 70.4 s | 70.1 s | 70.3 s | 70.4 s |
| `--semaphore` | 39.9 s | 40.5 s | 34.0 s | 34.0 s |
| `-jN` in `ghc-options` | 35.6 s | 37.8 s | 29.0 s | 28.9 s |

| Many small packages | `-j8` | `-j24` | `-j8`, `-A64m` | `-j24`, `-A64m` |
|---|---|---|---|---|
| alone | 140.2 s | 134.6 s | 132.7 s | 130.5 s |
| `--semaphore` | 118.6 s | 110.3 s | 101.1 s | 94.3 s |
| `-jN` in `ghc-options` | 105.6 s | 109.7 s | 79.4 s | 75.3 s |

Pandoc, GHC 9.12.4, cabal 3.16.1.0, the same machine, all with `-A64m`. Its
own packages are from searches by the tool, and the builds from an empty
store were run by hand, with the options under `package *`:

| Pandoc | its own packages | from an empty store |
|---|---|---|
| `-j8` alone | 78.0 s, with the area as configured | 271 s |
| `-j8 --semaphore` | 37.7 s | 219 s |
| `-j24 --semaphore` | 37.3 s | 190 s |
| `-j8`, GHC `-j8` | 34.2 s | 181 s |
| `-j16`, GHC `-j8` | 33.7 s | 177 s |
| `-j4`, GHC `-j16` | 33.6 s | 250 s |

- Either way of compiling in parallel beats `-jN` alone, by a lot.
- A larger area is worth more than the choice between the two: 6 s of 36 on
  the first build and 16 to 34 s of 106 to 119 on the second.
- GHC's own threads were faster than the semaphore even when the semaphore
  had every core. With `-A64m`: 29.0 s against 34.0 s for the few large
  packages, 75 to 79 s against 94 s for the many small ones, and for pandoc
  34 s against 37 s for its own packages and 177 to 181 s against 190 s from
  an empty store. I haven't looked into why.
- At the same N the gap is wider, but that sets 8 threads against as many as
  64, and says more about the count than about the semaphore.
- The semaphore's pool is a limit on threads, which GHC's own threads have
  not. That didn't save memory here: for pandoc's own packages the semaphore
  with 24 jobs held 2.2 GB at once, as `-j8` with GHC's `-j8` did, though
  `-j24` with GHC's `-j24` held 3.3 GB. Pinned to four cores, the two tied
  from an empty store, at 422 s and 423 s. So on a small machine the
  semaphore may be the better choice, for doing as well with fewer threads.
- Cabal's jobs and GHC's threads are worth setting apart, and the two kinds
  of build want them opposite ways. For pandoc's own packages the jobs hardly
  mattered past 2 and threads gained up to 16. From an empty store the jobs
  mattered most, up to about 16, and threads gained up to about 8: `-j4` with
  GHC's `-j16` took 250 s where `-j16` with GHC's `-j8` took 177 s. The
  search tries both splits, and `--search-fit` looks further.

### Older cabals and compilers

The semaphore only works when cabal and GHC speak the same version of its
protocol. cabal 3.12 to 3.16 speak version 1, as do GHC 9.8 to 9.14.1. cabal
3.18 and later speak version 2, as do GHCs with a `Semaphore version` line in
`ghc --info` (10.0, and prereleases of 9.14 after 9.14.1). When they differ
the build still succeeds, but GHC compiles one module at a time, as with
`-jN` alone. cabal 3.18 warns of this, and so does a newer GHC under an older
cabal, but not at `-v0`. `cabal-tune` reports it.

The 3.12.1.0 source of the cabal repository built with GHC 9.10.3 at `-j8`
and `-O0`, the mean of two builds:

| cabal | alone | `--semaphore` | `-j8` in `ghc-options` | `--semaphore`, `-A64m` | `-j8`, `-A64m` |
|---|---|---|---|---|---|
| 3.12.1.0 | 70.3 s | 43.0 s | 38.5 s | 38.4 s | 33.4 s |
| 3.14.2.0 | 69.3 s | 42.8 s | 38.1 s | 37.9 s | 32.6 s |
| 3.16.1.0 | 69.5 s | 42.4 s | 38.3 s | 37.9 s | 32.9 s |
| 3.18.2.0 | 63.3 s | 63.5 s | 32.5 s | 63.9 s | 27.2 s |
| master | 64.4 s | 64.2 s | 32.7 s | 65.1 s | 27.3 s |

Each cabal building the source of its own release, otherwise the same. The
sources differ, so compare along a row and not down a column:

| cabal and source | alone | `--semaphore` | `-j8` in `ghc-options` | `--semaphore`, `-A64m` | `-j8`, `-A64m` |
|---|---|---|---|---|---|
| 3.14.2.0 | 72.1 s | 44.4 s | 39.4 s | 39.3 s | 33.8 s |
| 3.16.1.0 | 73.0 s | 45.4 s | 40.4 s | 40.1 s | 35.1 s |
| 3.18.2.0 | 69.4 s | 69.4 s | 36.2 s | 69.8 s | 30.4 s |

- `-jN` in `ghc-options` works the same with every cabal, and a larger area
  gains about 5 s on each.
- With cabal 3.18 and this GHC, adding `--semaphore` does nothing, and adding
  it in place of `-j8` in `ghc-options` doubles the build time.
- cabal 3.18 and master are about 6 s faster than the older ones whatever
  the mode. I haven't looked into why.

To give `-jN` to GHC for dependencies as well as the project's packages, put
it under `package *` in the project file; `--ghc-options` on the command line
reaches only the project's own packages. Like the area, it doesn't change the
identity of packages in cabal's store.

## Why GHC's own setting falls short

GHC is built to run with `-H`, which sizes the allocation area after every
collection. The runtime's source (`rts/sm/GC.c` and `rts/sm/Storage.c`) and a
count of what GHC allocates between collections on the builds above agree:

- The allowance is twice the live data, less what the next collection needs.
  At `-O0` there are only 100 to 250 MB live, which leaves an area of 15 to
  75 MB with one module at a time, and the 4 MB minimum when the heap is at
  its largest.
- The allowance is divided equally between GHC's threads, busy or not, and a
  collection starts as soon as one thread's part is full. With eight modules
  at once the whole process allocates only 4 to 20 MB between collections.
- `-A` is per thread, and from 16 MB the runtime hands the area out in 4 MB
  chunks, so a busy thread can take more than its share. That is why `-A`
  gains so much more with parallel compilation.
- Giving `-H` a size makes no difference up to GHC 10.0. A bare `-H` turns on
  an automatic mode that replaces the size at the first major collection, and
  the built-in `-H` can't be turned off: `-H0` is rejected as out of range.
- GHC's development branch accepts `-H0` since October 2026, so there a fixed
  size can be tried. On a nightly, with eight modules at once, `-H0 -H2g`
  builds in 30.3 s and `-H0 -H1g -A16m` in 29.0 s, against 34.1 s as
  configured and 27.5 s for `-A64m`. The fixed sizes hold the whole 2 GB or
  1 GB; `-A64m` holds 0.9 GB. So `-A` is still the setting to tune.

## From an empty store

Pandoc again, GHC 9.12.4 and cabal 3.16.1.0, with `--empty-store`: every
build starts from nothing and compiles all that pandoc depends on.

```
$ cabal-tune --empty-store --search -O0 -j8 all
settings                        time (s)      GC (s)   GC share   largest process   most at once
as configured *                 276.4-284.5   271.3    24%        1.1 GB            3.5 GB
-j8, GHC -j8, -A64m *           179.9         34.1     4%         1.5 GB            7.0 GB
-j8 --semaphore, -A64m          214.2         115.8    15%        1.5 GB            4.5 GB
-j24 --semaphore, -A64m         190.2         145.0    14%        1.7 GB            7.5 GB
-j8, GHC -j8, -A32m *           181.6         48.6     6%         1.2 GB            5.5 GB
-j8, GHC -j8, -A128m            180.3         25.1     3%         2.0 GB            10.7 GB
-j8, GHC -j8, -A16m *           200.1         147.0    17%        1.2 GB            4.2 GB
-j24, GHC -j24, -A32m *         170.4-173.7   58.1     5%         2.0 GB            17.7 GB
-j4, GHC -j16, -A32m            241.9         27.9     4%         1.6 GB            4.9 GB
-j16, GHC -j8, -A32m            185.7         84.1     8%         1.3 GB            7.8 GB
-j24, GHC -j24, -A32m, mold *   175.7-178.6   65.4     5%         2.0 GB            16.9 GB

Use -j24, GHC -j24, -A32m:
  172.0 s against 280.5 s as configured, 39% faster.
  The largest process grows from 1.1 GB to 2.0 GB.
  The most memory held at once goes from 3.5 GB to 17.7 GB.

Or, to hold less memory, use -j8, GHC -j8, -A64m:
  179.9 s, 5% slower, holding 7.0 GB at once, 10.8 GB less.
```

- The gain is 39%, where the same project's own packages gained 61%. More
  of the work is in many small packages that cabal already builds side by
  side.
- Memory is the cost. The fastest settings hold five times what the build
  as configured does, and the settings 5% behind them hold twice.
- Few jobs with many threads, the best split for pandoc's own packages, is
  the worst here that compiles in parallel at all: 241.9 s.
- The semaphore with every core is 10 s behind eight jobs of eight threads
  and holds about the same. With eight jobs it holds least of the parallel
  settings, 4.5 GB, and is 34 s behind.
- The linker made no difference in a build this long.
- The search took 52 minutes.

## Haddock

None of the build's settings reach haddock: not `-j` in `ghc-options`, not
the area, not the semaphore. Haddock takes its own, through
`haddock-options`, and with them runs in about half the time.

```
$ cabal-tune --haddock --search -O0 Cabal
Building and documenting once first, untimed.
as configured: 7.4 s
haddock -j4, -A64m: 4.0 s
haddock -j4, -A32m: 4.0 s
haddock -j4, -A128m: 4.0 s
haddock -j4, -A16m: 4.5 s
haddock -j8, -A32m: 4.1 s
as configured: 7.4 s

Use haddock -j4, -A32m:
  4.0 s against 7.4 s as configured, 45% faster.
  The largest process grows from 531 MB to 584 MB.
  The most memory held at once goes from 820 MB to 872 MB.

To use it for this project on this machine, add to cabal.project.local:
  program-options
    haddock-options: --optghc=-j4 +RTS -A32m -RTS
```

It builds and documents everything once, untimed, and then times
`cabal haddock` on the targets, which documents them again each time. The
search tries four threads for the GHC inside haddock with a 64 MB area, then
the areas either side, then eight threads, and with `--max-memory` goes on to
smaller areas and fewer threads when nothing fits. cabal's own `-j` is left
as you gave it. `--search-area` tries areas only.

With `--write` the settings for the build and for haddock go in the same
file, each under a line that names it and its compiler, and a search of one
leaves the other's as they were:

```
-- cabal-tune: build ghc-10.0.0.20261109
if impl(ghc == 10.0.0.20261109)
  jobs: 8
  program-options
    ghc-options: -j8 +RTS -A32m -RTS
-- cabal-tune: haddock ghc-10.0.0.20261109
if impl(ghc == 10.0.0.20261109)
  program-options
    haddock-options: --optghc=-j4 +RTS -A32m -RTS
```

A change to `haddock-options` takes effect at once, unlike one to
`ghc-options`, and the first `cabal haddock` after it documents the project's
other packages again.

## The repl

There are two ways to run the repl, and the tool times both.

- Loading the targets' modules from source at every start. This is what
  `cabal repl` does, and `cabal build` beforehand doesn't change it: GHCi
  doesn't use the object code a build leaves.
- Keeping object code that GHCi writes for itself, with
  `--repl-options=-fobject-code`. The first start compiles every module and
  is slower. Later starts load the object code and are much faster, and
  after an edit only what has to be is compiled again, though compiling a
  module takes longer than loading it from source.

Which suits depends on how you work, so the tool gives a command line for
each. Threads for GHCi and a larger area help both.

```
$ cabal-tune --repl --search -O0 Cabal-syntax
...
settings                     time (s)    GC (s)   GC share   largest process   most at once
as configured                5.5-5.7     1.5      30%        398 MB            680 MB
repl -j8, -A64m              2.4         0.2      12%        906 MB            1.2 GB
repl -j8, -A32m              2.4         0.3      18%        776 MB            1.0 GB
repl -j8, -A128m             2.4         0.1      8%         1.4 GB            1.6 GB
repl -j8, -A16m              2.8         0.7      34%        584 MB            865 MB
repl -j4, -A32m              2.6-2.8     0.5      24%        624 MB            904 MB
objects, first               12.4-12.5   1.8      15%        326 MB            608 MB
objects, first -j8, -A64m    4.7         0.3      7%         942 MB            1.2 GB
objects, first -j8, -A32m    4.7         0.4      10%        707 MB            999 MB
objects, first -j8, -A128m   4.7         0.2      5%         1.4 GB            1.7 GB
objects, first -j8, -A16m    5.1-5.3     1.0      21%        542 MB            861 MB
objects, first -j4, -A32m    5.3         0.6      12%        535 MB            829 MB
objects, later               0.9         0.2      51%        105 MB            336 MB
objects, later -j8, -A32m    0.9         0.0      20%        325 MB            202 MB

Two ways to run the repl:

1. Loading from source at every start, 2.4 s each time (5.6 s as configured):
     cabal repl --repl-options=-j8 --repl-options="+RTS -A32m -RTS"
   To have it without the options, put this in a file named .ghci where
   GHCi starts: the package's directory, or the project's for a multi-repl
   of several targets. It can't set the area, and without it took 3.2 s:
     :set -j8
   Or keep one such file beside the project and name it at each start:
     cabal repl --repl-options=-ghci-script=/path/to/project/.ghci

2. Keeping object code, 4.7 s the first time (12.5 s as configured) and 0.9 s after that:
     cabal repl --repl-options=-fobject-code --repl-options=-j8 --repl-options="+RTS -A32m -RTS"
   To have it without the options, put this in a file named .ghci where
   GHCi starts: the package's directory, or the project's for a multi-repl
   of several targets. It can't set the area, and without it took 5.6 s:
     :set -fobject-code
     :set -j8
   Or keep one such file beside the project and name it at each start:
     cabal repl --repl-options=-ghci-script=/path/to/project/.ghci

The same threads and area suit both.
```

It starts `cabal repl` on the targets, tells it to quit as soon as it is
ready, and times that. Everything the targets depend on is built by a first
start that isn't timed. Each search tries eight threads for GHCi with a 64 MB
area, then the areas either side, then four threads. Before a first start
with object code, and before any start from source, the tool removes the
object code the repl has written. Without `--search` it times the three
cases as configured.

`:reload` after an edit to one module took under 0.1 s by hand from source,
with nothing to tune, and isn't timed.

The memory held at once is sampled five times a second, so for a start of
under a second it can read low.

A project file has no setting for the repl alone, so the tool gives command
lines and `--write` writes nothing for it. But options for GHC in a project
file reach the repl as well as the build. If the settings from a search of
the build are in `ghc-options` there, the repl already has those, and they
are usually close to what a search of the repl finds.

A `.ghci` file can hold two of the three settings, the threads and the
object code, but it has to be where cabal starts GHCi, and that moves. For
one target it is the package's own directory, and a `.ghci` at the root of a
project of several packages isn't read. For a multi-repl of several targets
it is the project's directory, and the packages' own aren't read. Giving
`--enable-multi-repl` with one target doesn't get the project's file read:
cabal then starts an ordinary repl, in the package's directory as before.

Neither file can hold the area: GHCi rejects `:set +RTS -A32m -RTS`. So for
each way the tool also times the threads without the area and gives the
lines for the file.

A single file beside the project can serve every package if it is named when
the repl is started, with `-ghci-script` and the file's full path, since
GHCi may start in another directory. That is an option to type again, but
one that doesn't change when the settings do. It can't be done where the
project's path has a space in it: cabal splits `--repl-options` at spaces
and has no way to quote one.

## Rebuilds

```
$ cabal-tune --rebuild -O0 -j8 all
```

builds the project, then times `cabal build` after an edit to one module and
says where the time goes:

```
A rebuild after an edit to Text.Pandoc.Writers.Powerpoint.Output took 10.9 s:
  5.4 s for cabal and GHC to find what is up to date
  3.7 s linking
  1.8 s compiling the module
```

Those are from three rebuilds that each have one more thing to do than the
last. The first two parts are the same after any edit.

No source file is touched to do this. cabal goes by its own record of the
last build of a component, so the tool removes that from its build directory
to have cabal run GHC, removes the module's object code to have GHC compile
it again, and removes the executables to have them linked again. That stands
for an edit that leaves the module's interface as it was. An edit that
changes the interface has the modules that import it compiled again too, and
takes longer. The module is the one with the most object code in the
component with the most modules, or the one named with `--edit MODULE`.

With `--search` it tries threads for GHC with a 64 MB area, and then each
other linker it finds on the `PATH` of mold, lld and gold. For pandoc:

```
settings                      time (s)    GC (s)   GC share   largest process   most at once
as configured *               10.8-11.0   1.5      13%        513 MB            1.3 GB
-j8, GHC -j8, -A64m *         10.1-10.4   0.5      5%         1018 MB           1.4 GB
-j8, GHC -j8, -A64m, mold *   6.6-6.8     0.5      7%         1009 MB           1.5 GB
-j8, GHC -j8, -A64m, gold     8.5         0.5      5%         1012 MB           1.9 GB
```

For one module the jobs and the area make little difference, and the linker
a good deal. Edits that have more modules compiled again gain from the
threads as a clean build does: with a quarter of pandoc's library to compile
again, 22.5 s as configured and 12.0 s with `-j8`, GHC `-j8`, `-A64m`.

A search of the clean build tries one other linker as its last step, the
first found of the same three. `--write` is for the clean build and haddock;
the settings of a rebuild search are printed.
