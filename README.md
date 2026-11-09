ghc-persistent-worker
=====================

Persistent worker (compiler server) implementation.
GHC persistent worker currently works with Buck2.

<img src="docs/config.png" width="400">

Build and test with

```
nix build .#ghc-worker
```

To reduce build times, you can download binaries from cachix. See the Cachix
section below.

If you need to use a locally built GHC, you can use

```
nix develop --command cabal test --with-compiler=path/to/your/ghc all
```

Line length
===========

Lines added to Haskell sources and Markdown files are at most 100 columns, but for a
Markdown line with a URL, which cannot be wrapped. `ops/check-line-length` checks the
lines a change adds. Install it as the pre-commit hook, from the repository's root:

```
ln -s "$PWD/ops/check-line-length" "$(git rev-parse --git-path hooks)/pre-commit"
```

It also checks a commit against its parent, `ops/check-line-length HEAD~1 HEAD`.

HLS
===

When the GHC used to build HLS includes patches that influence CPP pragmas in the worker, you need to enable those in
`cabal.project`.

An HLS version patched for the MWB GHC can be run with `nix run .#hls -- --lsp`.

Cachix
======

In order to avoid having to rebuild GHC when first using a new upstream change, you can add this Cachix instance to your
Nix config:

```nix
  nix = {
    settings.substituters = ["https://ghc-server.cachix.org"];
    settings.trusted-public-keys = ["ghc-server.cachix.org-1:VPQv6cKWK7QjnkgE/v2zMBAvqdSdyRsLt2xGh7APKWc="];
  };
```

It can be provided as CLI arguments as well:

```
$ nix --option extra-substituters https://ghc-server.cachix.org --option extra-trusted-public-keys ghc-server.cachix.org-1:VPQv6cKWK7QjnkgE/v2zMBAvqdSdyRsLt2xGh7APKWc= run .#buck-tests
```

## Implementation notes

Buck2 runs the worker as two kinds of processes.

* **buck-proxy** is what Buck2 starts as its persistent worker. It receives Buck2's
  requests over gRPC and forwards each to a **ghc-worker**, starting one for each
  `--worker-target-id` it sees.
* **ghc-worker** runs GHC's metadata and compile steps for the requests it receives,
  in one GHC session that it keeps for the whole build.

The worker's gRPC API, for Buck2 and for clients such as ghc-ui, is in
[docs/grpc-api.md](docs/grpc-api.md).

### What a worker shares

buck2-haskell derives `--worker-target-id` from the link style alone (plus `-prof` when
profiling), so one ghc-worker serves every compile of a build with that link style,
across all targets. Within a ghc-worker, every request runs with:

* the home units of every target the worker has seen, with their module graph
* one interpreter, and so one loader state, shared by all compiles

### Extra libraries

Units enter the worker's session without their `-l` options. The worker records these
libraries separately per unit. Before compilation loads a plugin, and before it evaluates
a splice or an annotation, the worker loads the recorded libraries of the
compiling unit and its home-unit dependencies. Each library is loaded only once per worker.
See `Internal.State.ExtraLibs`.

This is unlike GHC, which loads the `-l` libraries of every known home unit when its loader
starts.

Evaluation mode
===============

Besides compiling, a worker can evaluate an expression as bytecode in the context of a
module the build compiled, without linking. The intended use is running a test suite
straight from the build's bytecode. This mode is still being added.

Buck2 sends an ordinary worker request with `--worker-mode evaluate` and these arguments:

* `--unit`, `--module`: the module in whose context the expression is evaluated, with
  its non-exported names in scope and `Prelude` imported qualified
* `--expression`: the expression to evaluate
* `--eval-count-failures`: read an `IO (Int, Int)` result as `(total, failed)`, and fail
  the evaluation if `failed` is not 0
* `--eval-target-name`: the name under which the evaluation's log output appears
* `--executor NAME`: evaluate in the executor process `NAME` rather than in the worker

The type of the expression decides what is reported. An `IO String` result is reported as
is, and an `IO a` result for any other `a` with a `Show` instance is shown. Other
expressions, `IO ()` among them, are run and their result ignored. An evaluation fails if
the expression throws, or, with `--eval-count-failures`, if it reports failed tests. See
`Internal.Evaluation` and `Internal.Evaluation.Result`.

An executor runs the worker's own executable with the subcommand `executor`:

```
ghc-worker executor --socket PATH --settings FILE
```

The worker starts it itself, with these options followed by the RTS options of
`--executor-rts`:

* `--socket PATH`: the socket on which the executor serves its gRPC service
* `--settings FILE`: a JSON file with the worker's settings, which the executor uses too

The executor exits when its stdin is closed, so it ends with the worker that started it.
Without the subcommand, `ghc-worker` runs the worker itself, with the options of the
sections "Runtime features" and "Log levels" below.

Cabal Flags
===========

The project has a few optional features that depend on recent or experimental patches in GHC.
These can be toggled by specifying corresponding Cabal flags, which enable CPP defines during the build.
For example, running `cabal build -funit-index` enables the unit-index feature.

* Unit index `-funit-index`/`-DUNIT_INDEX`

  In projects with a large number of units, the performance of unit state initialization degrades substantially, because
  GHC wasn't designed for this use case.
  In particular, the package DB files of each unit's dependencies are read from disk unconditionally, even though they
  are often identical across units.
  Furthermore, the lookup table that associates module names with the packages that contain them is duplicated with
  heavy redundancies.
  In this GHC patch, these operations are abstracted away, allowing us to provide an efficient implementation locally
  that shares all of this data.

* Downsweep cache `-fdownsweep-cache`/`-DDOWNSWEEP_CACHE`

  This is a simple optimization that allows reusing old module graphs when recomputing a new graph, which we use to
  provide dependency graphs from our state.

* Abstract `Linkables` `-flinkables`/`-DLINKABLES`

  This allows the worker to hook into the bytecode loading procedure to lazily compile interface Core to bytecode when
  the module is requested for a splice or test execution.

Runtime features
================

Alongside the Cabal flags, which decide what is compiled into the worker, `ghc-worker` has
features that are turned on and off when it starts. The options may be repeated, and are
applied in order to the defaults:

```
ghc-worker --serve SOCKET --enable instrument --disable incr-mod-graph --max-bytecode 500M
```

The features are `Feature` in `Types.FeatureFlags`, and the settings that hold them are
`Settings` in `Types.Settings`.

* `fixed-nodes-cache`, on by default

  Restores a cached module as a fixed module graph node, instead of calling GHC's
  `summariseFile` for it.

* `flag-parser`, off by default

  Parses a cached unit's GHC options with the worker's own parser, built on flatparse,
  instead of GHC's `parseDynamicFlags`.

* `concurrent-init-units`, on by default

  Restores the units of a build from the cache concurrently: decoding each unit's build
  plan, parsing its options and initializing its unit state.

* `instrument`, off by default

  Streams the worker's events to clients of its `Events` gRPC method, such as `ghc-ui`.
  Without it, the stream ends at once. In a build with `GHC_DEBUG`, it also opens a ghc-debug
  socket around each request.

* `lazy-byte-code`, on by default when built with `-flinkables`

  Keeps a restored module's Core in its interface, and compiles it to bytecode only when a
  splice or a test needs it. Turning it on in a build without `-flinkables` is an error.

* `incr-mod-graph`, on by default

  Updates the worker's module graph incrementally when units are added, instead of
  rebuilding it from all of its nodes.

Two settings are not features:

* `--max-bytecode NUM[k|M|G]`, no limit by default

  Limits the number of bytecode objects in the loader state. At the end of each compile job,
  the least recently used of those loaded lazily are unloaded while there are more. It only
  has an effect with `lazy-byte-code`.

* `--executor-rts OPTS`, `-N2 -A16M` by default

  The RTS options, separated by spaces, that each executor of the evaluation mode starts
  with. An executor runs the worker's own executable, so `--executor-rts ''` gives it the
  options the worker is compiled with.

Log levels
----------

The worker's log messages have one of three levels, `debug`, `info` and `fatal`, in order of
severity. Four options choose, each with one of them, which messages go where. A message
less severe than the level is left out.

* `--log-level LEVEL`, `debug` by default: the messages the worker logs at all.
* `--log-level-file LEVEL`, `--log-level`'s by default: those written to the request's log
  file, under `/tmp/ghc-persistent-worker/log`.
* `--log-level-events LEVEL`, `--log-level`'s by default: those published on the `Events`
  stream, with `instrument` on.
* `--log-level-request LEVEL`, `info` by default: those returned to Buck2 with the request's
  result.

So `--log-level info` keeps debug messages out of all four, and `--log-level-events info`
keeps them off the event stream alone. The defaults log as the worker did before the options.

GHC server
==========

The package `ghc-server` provides two executables that allow testing the worker in server mode without a Buck build from
the CLI.
The executable `ghc-server` starts the worker's gRPC server, while `ghc-client` sends requests in a custom format:

```
$ nix run .#ghc-server -- path/to/project &
$ nix run .#ghc-client -- path/to/project unit1:metadata unit1:modules
$ nix run .#ghc-client -- path/to/project unit2 unit3:Module3
```

Units are configured with JSON files in their directory:

```
$ ls path/to/project/unit2
Module2.hs unit.json
$ cat path/to/project/unit2/unit.json
{
  "deps": ["unit1"],
  "args": ["-package", "base"]
}
```

You can run the flake app `.#test-server` to see an example build.
