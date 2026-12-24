# Build Performance Guide

## Development and release builds

Use the [ghcup recommended toolchain on Linux](../../README.md#prerequisites).
The committed `cabal.project` builds without optimization (`-O0`) with four jobs
and leaves linker selection to the compiler. Libraries that depend on the GHC API
can make the first build slower than later builds using the Cabal store.

```bash
cabal build lib:hs-jupyter-kernel
cabal test unit --test-option="--match=/GHCSession/"
cabal build all --enable-tests
```

The release workflow builds the executable at `-O2`:

```bash
cabal build exe:hs-jupyter-kernel -O2
cabal list-bin exe:hs-jupyter-kernel -O2
```

## Opt into mold locally

Install `mold` (`sudo apt-get install mold` on Ubuntu/Debian) and add this stanza
to the ignored `cabal.project.local`. Merge it into the `package` stanza if one
already exists. Only this package's linker changes; dependencies keep their
normal configuration.

```cabal
package hs-jupyter-kernel
  ghc-options: -optl-fuse-ld=mold
```

Run `cabal build all --enable-tests`. Use `mold --version` to check installation.
Remove the override to restore compiler-default linking.

## Measure build time and memory

Use separate checkouts or unused build directories, the same dependency index
and toolchain, and no competing builds. In each checkout, warm the dependency
store with `cabal build all --enable-tests --only-dependencies`. Then measure a
fresh build of the library, executable, and test suites, excluding downloads:

```bash
/usr/bin/time -f 'wall_seconds=%e peak_rss_kib=%M' \
  cabal build all --enable-tests --offline -v2
```

For the baseline, set `optimization: 1` and `jobs: 4`, and use
`-optl-fuse-ld=bfd` instead of `-optl-fuse-ld=mold` in the local override.
For the development profile, keep the committed defaults and the `mold`
override. GNU `time` reports maximum resident set size, not the sum across
parallel compiler processes. This comparison measures the combined change in
optimization and linking; it does not isolate the linker's speedup.

### Initial measurements

One run per profile on Ubuntu 26.04.1 LTS (x86-64, Intel Core Ultra 7 155H,
14 GiB RAM), using GHC 9.10.3, cabal 3.16.1.0, and libzmq 4.3.5. Both
used the same cached dependencies from index state `2026-12-24T11:23:08Z`
and a fresh build directory. The baseline used `069e37e`; the development
run applied the Cabal manifest and project changes from
[#7](https://github.com/jjunho/HsJupyter/issues/7).

| Profile | Linker | Optimization | Jobs | Wall time | Peak RSS |
| --- | --- | --- | --- | --- | --- |
| Baseline | GNU `ld.bfd` 2.46 | `-O1` | 4 | 119.90 s | 1,382,488 KiB |
| Development | `mold` 2.40.4 | `-O0` | 4 | 65.60 s | 502,720 KiB |
